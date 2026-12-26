module ExtendedRangeImportTests

open Expecto
open System
open System.IO
open System.Text
open Rocksmith2014.Common
open Rocksmith2014.Common.Manifest
open Rocksmith2014.DLCProject
open Rocksmith2014.DLCProject.PackageBuilder
open Rocksmith2014.PSARC
open Rocksmith2014.SNG
open ExtendedRangeBuildingTests

let private buildDir =
    Path.Combine(AppContext.BaseDirectory, "build_import")

/// The improvements can change a chart again when an imported package is built.
let private config = { ExtendedRangeBuildingTests.config with ApplyImprovements = false }

let private createDirectory name =
    let path = Path.Combine(buildDir, name)
    if Directory.Exists path then Directory.Delete(path, true)
    Directory.CreateDirectory(path).FullName

let private isExtended arr = Arrangement.getGroup arr = ExtendedRange

let private loadExtendedProject directory =
    let createAlternative sourceName fileName baseTone tuning =
        { createArrangement sourceName (Path.Combine(directory, fileName)) tuning with
            Priority = ArrangementPriority.Alternative
            BaseTone = baseTone }

    let createGuitar = createAlternative "arr_lead_RS2.xml"
    let createBassWithTuning = createAlternative "arr_bass_RS2.xml"

    loadProject
                [ createEightString directory
                  createGuitar "seven.xml" "guitar" [| -2s; 0s; 0s; 0s; 0s; 0s; 0s |]
                  // Has a tuning after the low tuning fix
                  createBass directory
                  createBassWithTuning "bass_aeadg.xml" "bass" [| -2s; 0s; 0s; 0s; 0s |]
                  { createBassWithTuning "bass_six.xml" "bass" [| -4s; -3s; -3s; -3s; -3s; -3s |] with
                      Priority = ArrangementPriority.Bonus
                      TuningPitch = 432. } ]

/// Reads everything that has to be the same when an imported package is built again, except for the build time.
/// An anchor is added to the generated levels at each phrase when they are built again, so the anchors can be left out.
let private readPackage includeAnchors path =
    task {
        use psarc = PSARC.OpenFile path
        let charts = ResizeArray()

        for jsonPath in psarc.Manifest |> List.filter (String.endsWith ".json") do
            let! (attributes: Attributes) = getManifestAttributes psarc jsonPath
            let name = Path.GetFileNameWithoutExtension jsonPath
            let chartPath =
                psarc.Manifest
                |> List.find (fun file ->
                    String.contains "songs/bin" file && Path.GetFileNameWithoutExtension file = name)

            use! stream = psarc.GetEntryStream chartPath
            let! instrument, sng = ExtendedSNG.fromStream stream (Platform.fromPackageFileName path)
            attributes.LastConversionDateTime <- ""
            let sng =
                { sng with
                    MetaData = { sng.MetaData with LastConversionDateTime = "" }
                    Levels =
                        if includeAnchors then
                            sng.Levels
                        else
                            sng.Levels |> Array.map (fun level -> { level with Anchors = [||] }) }

            charts.Add(chartPath, instrument, sng, Manifest.toJsonString (Manifest.create attributes))

        let! (header: byte array) =
            psarc.Manifest |> List.find (String.endsWith ".hsan") |> getEntry psarc

        return List.sort psarc.Manifest, List.ofSeq charts, Encoding.UTF8.GetString header
    }

let private import path directory =
    (PsarcImporter.import ignore path directory) |> Async.AwaitTask

let private compareInstrumentals (expected: DLCProject) (actual: DLCProject) =
    let getInstrumentals project = project.Arrangements |> List.choose Arrangement.pickInstrumental
    let isNotShowlights = Arrangement.pickShowlights >> Option.isNone

    // Show lights are generated when the package is built
    Expect.hasLength
        (List.filter isNotShowlights actual.Arrangements)
        (List.filter isNotShowlights expected.Arrangements).Length
        "All arrangements were imported"

    for inst in getInstrumentals expected do
        let imported =
            getInstrumentals actual |> List.find (fun x -> x.PersistentId = inst.PersistentId)

        // The values of unused strings do not matter
        let getTuning (x: Instrumental) = Array.truncate (Option.defaultValue 4 x.ExtendedStringCount) x.Tuning
        Expect.sequenceEqual (getTuning imported) (getTuning inst) "Tuning is correct"
        Expect.equal
            (Utils.tuningPitchToCents imported.TuningPitch)
            (Utils.tuningPitchToCents inst.TuningPitch)
            "Tuning pitch is correct"

        Expect.equal
            { imported with Id = inst.Id; XmlPath = ""; Tuning = [||]; TuningPitch = 0. }
            { inst with XmlPath = ""; Tuning = [||]; TuningPitch = 0. }
            "Imported arrangement is the same"

/// Changes a copy of the package and checks that it can't be imported.
let private expectBrokenPackage sourcePath expected change =
    task {
        let directory = createDirectory "broken"
        let path = Path.Combine(directory, Path.GetFileName(sourcePath: string))
        File.Copy(sourcePath, path)

        do!
            task {
                use psarc = PSARC.OpenFile path
                do! psarc.Edit(EditOptions.Default, change)
            }

        do! import path directory |> expectFailure expected
        Expect.isEmpty (Directory.GetFiles(directory, "*.rs2dlc")) "No project was created"
    }

let private remove ending = List.filter (fun (entry: NamedEntry) -> not (String.endsWith ending entry.Name))

let private replaceText ending (oldText: string) (newText: string) =
    List.map (fun (entry: NamedEntry) ->
        if String.endsWith ending entry.Name then
            use reader = new StreamReader(entry.Data)
            let text = reader.ReadToEnd()
            Expect.stringContains text oldText "Text to replace exists"
            { entry with Data = new MemoryStream(Encoding.UTF8.GetBytes(text.Replace(oldText, newText))) }
        else
            entry)

[<Tests>]
let tests =
    testSequenced <| testList "Extended Range Import Tests" [
        for name, standardCount, ending, generateDD in
            [ "extended", 6, "_rsxr_p.psarc", true
              "extended_1level", 6, "_rsxr_p.psarc", false
              "shared", 2, "_p.psarc", true
              "shared_1level", 2, "_p.psarc", false
              "extended_mac", 6, "_rsxr_m.psarc", true
              "shared_mac", 2, "_m.psarc", true ] do
            let config =
                { config with
                    GenerateDD = generateDD
                    Platforms = [ Platform.fromPackageFileName ending ] }

            let packagePath = Path.Combine(buildDir, name, $"test{ending}")

            testTask $"Imported {name} package is the same when it is built again" {
                let directory = createDirectory name
                let importDirectory = createDirectory $"{name}_imported"
                let! (project: DLCProject) = loadExtendedProject directory
                let project = addStandardArrangements standardCount project
                // The arrangements are in this order after the import
                let project = { project with Arrangements = List.sortBy Arrangement.sorter project.Arrangements }
                let! _ = buildProject (WithPlatformAndExtension packagePath) config project

                let! imported = import packagePath importDirectory
                compareInstrumentals project imported.GeneratedProject
                Expect.equal
                    (imported.GeneratedProject.Tones |> List.map _.Key |> List.sort)
                    (project.Tones |> List.map _.Key |> List.sort)
                    "All tones were imported"

                // The saved project file is used, like when the project is opened later
                let! (importedProject: DLCProject) = DLCProject.load imported.ProjectPath
                compareInstrumentals project importedProject

                let rebuiltPath = Path.Combine(importDirectory, $"rebuilt{ending}")
                let! _ = buildProject (WithPlatformAndExtension rebuiltPath) config importedProject

                let! originalFiles, originalCharts, originalHeader = readPackage (not generateDD) packagePath
                let! rebuiltFiles, rebuiltCharts, rebuiltHeader = readPackage (not generateDD) rebuiltPath
                Expect.equal rebuiltFiles originalFiles "Files are the same"
                Expect.equal rebuiltHeader originalHeader "Header is the same"

                for (path, instrument, sng, manifest), (_, rebuiltInstrument, rebuiltSng, rebuiltManifest) in
                    List.zip originalCharts rebuiltCharts do
                    Expect.equal rebuiltInstrument instrument $"Instrument of {path} is the same"
                    Expect.equal rebuiltSng sng $"Chart {path} is the same"
                    Expect.equal rebuiltManifest manifest $"Manifest of {path} is the same"
            }

            testTask $"Imported XML files of {name} package can be added to a project" {
                let! imported = import packagePath (createDirectory $"{name}_xml")
                let extended = imported.GeneratedProject.Arrangements |> List.filter isExtended
                Expect.hasLength extended 5 "All extended range arrangements were imported"

                for inst in extended |> List.choose Arrangement.pickInstrumental do
                    match Arrangement.fromFile (fun _ _ -> "") inst.XmlPath with
                    | Ok(Instrumental added, _) ->
                        Expect.sequenceEqual added.Tuning inst.Tuning "Tuning is the same"
                        Expect.equal added.ExtendedStringCount inst.ExtendedStringCount "String count is the same"
                        Expect.equal added.TuningPitch inst.TuningPitch "Tuning pitch is the same"
                        Expect.equal added.RouteMask inst.RouteMask "Path is the same"
                    | other ->
                        failwith $"Unexpected result: {other}"
            }

            testTask $"Broken {name} package is refused" {
                let expectBroken = expectBrokenPackage packagePath
                let! (project: DLCProject) = DLCProject.load (Directory.GetFiles(Path.Combine(buildDir, $"{name}_imported"), "*.rs2dlc")[0])

                let nameOf stringCount =
                    project.Arrangements
                    |> List.pick (function
                        | Instrumental inst as arr when inst.ExtendedStringCount = Some stringCount ->
                            Some $"_{Partitioner.create project arr |> snd}"
                        | _ -> None)

                let chart = nameOf 8 + (if String.startsWith "_rsxr" ending then ".sng" else ".tpx")
                let manifest = nameOf 8 + ".json"

                do! expectBroken "are missing" (remove chart)
                do! expectBroken "are missing" (remove chart >> remove manifest)
                do! expectBroken "is missing" (remove manifest)
                // The marker in the manifest of a normal arrangement
                do! expectBroken "are missing" (replaceText "_lead.json" "\"ArrangementName\"" "\"ExtendedRange\": { \"Version\": 1 }, \"ArrangementName\"")
                do! expectBroken "does not match" (replaceText manifest "\"string7\": -3" "\"string7\": -2")
                do! expectBroken "does not match" (replaceText manifest "\"ExtendedRange\"" "\"Unknown\"")
                do! expectBroken "does not match" (replaceText manifest "\"Version\": 1" "\"Version\": 2")
                do! expectBroken "does not match" (replaceText manifest "\"ArrangementName\": \"Lead\"" "\"ArrangementName\": \"Bass\"")
                do! expectBroken "does not match" (replaceText manifest "\"PersistentID\": \"" "\"PersistentID\": \"0")
                do! expectBroken "does not match" (replaceText ".hsan" "\"ExtendedRange\"" "\"Unknown\"")
            }

        testTask "Header with hidden arrangements but no files for them is refused" {
            let removeHidden =
                List.filter (fun (entry: NamedEntry) -> not (String.endsWith ".tpx" entry.Name || String.startsWith "rsxr/" entry.Name))

            do! expectBrokenPackage (Path.Combine(buildDir, "shared", "test_p.psarc")) "are missing" removeHidden
        }

        for name, standardCount, extendedCount, infix, chartFlags in
            [ "standard", 2, 0, "", 3
              "shared", 2, 5, "", 3
              "extended", 6, 5, "_rsxr", 1 ] do
            testTask $"Converted {name} package is the same as a Mac package" {
                let directory = createDirectory $"{name}_convert"
                let! (project: DLCProject) = loadExtendedProject directory
                let normal, extended = List.partition (isExtended >> not) project.Arrangements

                let project =
                    { project with Arrangements = normal @ List.truncate extendedCount extended }
                    |> addStandardArrangements standardCount

                let targetPath = WithoutPlatformOrExtension(Path.Combine(directory, "test"))
                let! (paths: string array, _) = buildProject targetPath { config with Platforms = [ PC; Mac ] } project
                let macPath = Path.Combine(directory, $"test{infix}_m.psarc")
                Expect.equal paths[1] macPath "Name of the Mac package is correct"

                let convertedPath = Path.Combine(directory, $"converted{infix}_m.psarc")
                File.Copy(paths[0], convertedPath)

                do!
                    task {
                        use psarc = PSARC.OpenFile convertedPath
                        do! PlatformConverter.pcToMac psarc
                    }

                // The magic and the encryption flag
                let readHeader path =
                    let header = File.ReadAllBytes path
                    Array.append header[..3] header[28..31]

                Expect.equal (readHeader convertedPath) (readHeader macPath) "Header of the file is the same"

                let! converted = readPackage true convertedPath
                let! expected = readPackage true macPath
                Expect.equal converted expected "Files, charts and manifests are the same"

                use psarc = PSARC.OpenFile convertedPath
                do! expectPlatformPaths psarc Mac

                for path in psarc.Manifest |> List.filter (String.startsWith "songs/bin/") do
                    let! (data: byte array) = getEntry psarc path
                    Expect.equal (BitConverter.ToInt32(data, 4)) chartFlags $"Encryption of {path} is correct"
            }
    ]
