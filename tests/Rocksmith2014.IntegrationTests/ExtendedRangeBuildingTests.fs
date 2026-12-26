module ExtendedRangeBuildingTests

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
open Rocksmith2014.XML

let private buildDir =
    Path.Combine(AppContext.BaseDirectory, "build_extended")

let config = { PackageBuildingTests.buildConfig with Platforms = [ PC ] }

let getPackageEnding = function PC -> "_p.psarc" | Mac -> "_m.psarc"
let getChartDir = function PC -> "songs/bin/generic" | Mac -> "songs/bin/macos"

let private getPackagePath platform =
    Path.Combine(buildDir, $"test_v1_rsxr{getPackageEnding platform}")

let manifestDir = "manifests/songs_dlc_integrationtest"

let private eightStringTuning = [| -2s; 0s; 0s; 0s; 0s; 0s; 0s; 0s |]
let private editedEightStringTuning = [| -2s; 0s; 0s; 0s; 0s; 0s; 1s; -3s |]
// The tuning that Charter writes for A E A D G
let private charterBassTuning = [| -7s; -5s; -5s; -5s; -4s |]
// The bass tuning after the low tuning fix
let private editedBassTuning = [| 10s; 12s; 12s; 12s; 12s |]

/// Creates an extended range arrangement from an arrangement of the test project.
let createArrangement sourceName targetPath (tuning: int16 array) =
    let xml = InstrumentalArrangement.Load(Path.Combine(AppContext.BaseDirectory, "project", sourceName))
    xml.MetaData.Tuning.SetExtendedStringCount(tuning.Length)
    tuning.CopyTo(xml.MetaData.Tuning.Strings, 0)
    // Use the highest string at least once
    xml.Levels[xml.Levels.Count - 1].Notes[0].String <- sbyte (tuning.Length - 1)

    xml.Save(targetPath)

    match Arrangement.fromFile (fun _ _ -> "guitar") targetPath with
    | Ok(Instrumental inst, _) -> inst
    | _ -> failwith $"Loading {targetPath} failed."

let createEightString directory =
    let inst = createArrangement "arr_lead_RS2.xml" (Path.Combine(directory, "eight.xml")) eightStringTuning
    { inst with Priority = ArrangementPriority.Alternative; Tuning = editedEightStringTuning }

let createBass directory =
    let inst = createArrangement "arr_bass_RS2.xml" (Path.Combine(directory, "bass.xml")) charterBassTuning
    { inst with
        Priority = ArrangementPriority.Alternative
        BaseTone = "bass"
        TuningPitch = 220.
        Tuning = Array.map ((+) 12s) inst.Tuning }

let loadProject arrangements =
    task {
        let! project = DLCProject.load PackageBuildingTests.projectPath
        return { project with Arrangements = project.Arrangements @ List.map Instrumental arrangements }
    }

/// Adds alternative lead arrangements until the project has the given number of standard arrangements.
let addStandardArrangements count (project: DLCProject) =
    let lead =
        project.Arrangements
        |> List.pick (function Instrumental inst when inst.Name = ArrangementName.Lead -> Some inst | _ -> None)

    let added =
        List.init (count - DLCProject.countStandardRange project.Arrangements) (fun _ ->
            Instrumental
                { lead with
                    Priority = ArrangementPriority.Alternative
                    PersistentId = Guid.NewGuid()
                    MasterId = RandomGenerator.next () })

    { project with Arrangements = added @ project.Arrangements }

let buildProject targetPath config project =
    buildPackages targetPath config project |> Async.StartAsTask

let private openPackage platform = PSARC.OpenFile(getPackagePath platform)

let getEntry (psarc: PSARC) name =
    task {
        use memory = new MemoryStream()
        do! psarc.InflateFile(name, memory)
        return memory.ToArray()
    }

/// Checks that a chart is not encrypted and returns its unpacked data.
let private getChart psarc platform name =
    task {
        let! (data: byte array) = getEntry psarc $"{getChartDir platform}/integrationtest_{name}.sng"
        Expect.equal (BitConverter.ToInt32(data, 4)) 1 $"{name} is compressed and not encrypted"

        use packed = new MemoryStream(data[28..])
        use unpacked = new MemoryStream()
        Compression.unzip packed unpacked
        Expect.equal (BitConverter.ToInt32(data, 24)) (int unpacked.Length) $"{name} has the correct length"
        return unpacked.ToArray()
    }

let getManifestAttributes (psarc: PSARC) path =
    task {
        use! stream = psarc.GetEntryStream path
        let! manifest = (Manifest.fromJsonStream stream).AsTask()
        return Manifest.getSingletonAttributes manifest
    }

/// Checks that all files and the aggregate graph use the folders and tags of the platform.
let expectPlatformPaths (psarc: PSARC) platform =
    task {
        let audioDir, tag, otherTag =
            match platform with
            | PC -> "audio/windows", "dx9", "macos"
            | Mac -> "audio/mac", "macos", "dx9"

        for path in psarc.Manifest do
            if String.startsWith "songs/bin/" path then
                Expect.stringStarts path $"{getChartDir platform}/" "Chart is in the folder of the platform"
            elif String.startsWith "audio/" path then
                Expect.stringStarts path $"{audioDir}/" "Audio is in the folder of the platform"

        let! (data: byte array) = getEntry psarc "integrationtest_aggregategraph.nt"
        let graph = AggregateGraph.parse (Encoding.UTF8.GetString data)

        for item in graph.Items do
            Expect.contains psarc.Manifest (item.RelPath.TrimStart '/') "File exists in the package"
            Expect.stringStarts item.RelPath item.Canonical "Canonical is correct"
            Expect.isFalse (List.contains otherTag item.Tags) "Item has no tag of the other platform"

            if String.endsWith ".bnk" item.RelPath then
                Expect.contains item.Tags tag "Sound bank has the tag of the platform"
    }

let expectFailure expected (computation: Async<_>) =
    task {
        let! result = computation |> Async.Catch |> Async.StartAsTask

        match result with
        | Choice1Of2 _ -> failwith "Expected an error."
        | Choice2Of2 ex -> Expect.stringContains ex.Message expected "Correct error"
    }

let expectBuildError expected targetPath config project =
    buildPackages targetPath config project |> expectFailure expected

let private targetPath = WithoutPlatformOrExtension(Path.Combine(buildDir, "test_v1"))

[<Tests>]
let tests =
    testSequenced <| testList "Extended Range Package Building Tests" [
        testTask "One package for each platform is built with all the arrangements" {
            if Directory.Exists(buildDir) then Directory.Delete(buildDir, true)
            Directory.CreateDirectory(buildDir) |> ignore

            let! project = loadProject [ createEightString buildDir; createBass buildDir ]
            let project = addStandardArrangements 6 project
            let! (paths: string array, _) = buildProject targetPath { config with Platforms = [ PC; Mac ] } project

            Expect.equal paths [| getPackagePath PC; getPackagePath Mac |] "Names of the packages are correct"
            Expect.hasLength (Directory.GetFiles(buildDir, "*.psarc")) 2 "Only one package was built for each platform"

            for path in paths do
                let header = File.ReadAllBytes(path)[..31]
                Expect.equal (Encoding.ASCII.GetString header[..3]) "PSXR" "Magic is correct"
                Expect.sequenceEqual header[28..] [| 0uy; 0uy; 0uy; 0uy |] "Table of contents is not encrypted"
        }

        for platform in [ PC; Mac ] do
            testTask $"{platform} package contains correct files" {
                use psarc = openPackage platform

                for name in [ "lead"; "lead5"; "lead6"; "bass"; "bass2"; "vocals"; "jvocals" ] do
                    Expect.contains psarc.Manifest $"{getChartDir platform}/integrationtest_{name}.sng" "Chart exists"
                    Expect.contains psarc.Manifest $"{manifestDir}/integrationtest_{name}.json" "Manifest exists"

                Expect.contains psarc.Manifest "appid.appid" "App ID exists"
                Expect.contains psarc.Manifest "gamexblocks/nsongs/integrationtest.xblock" "X-block exists"
                Expect.hasLength (List.distinct psarc.Manifest) psarc.Manifest.Length "No duplicate names"
            }

            testTask $"{platform} package has the folders and tags of the platform" {
                use psarc = openPackage platform
                do! expectPlatformPaths psarc platform
            }

            for name, instrument, tuning in
                [ "lead6", ExtendedSNG.Instrument.Guitar, editedEightStringTuning
                  "bass2", ExtendedSNG.Instrument.Bass, editedBassTuning ] do
                testTask $"{tuning.Length} string {instrument} has the edited tuning in the chart and the manifests ({platform})" {
                    use psarc = openPackage platform

                    let! (chart: byte array) = getChart psarc platform name
                    let header = [| yield! "SNXR"B; 1uy; uint8 instrument; uint8 tuning.Length; 0uy |]
                    Expect.sequenceEqual chart[..7] header "Header of the chart is correct"

                    use stream = new MemoryStream(chart)
                    let _, sng = ExtendedSNG.read stream
                    Expect.sequenceEqual sng.MetaData.Tuning tuning "Tuning in the chart is correct"
                    Expect.isGreaterThan sng.Levels.Length 1 "Chart has DD levels"

                    let! (attributes: Attributes) = getManifestAttributes psarc $"{manifestDir}/integrationtest_{name}.json"
                    use! headerStream = psarc.GetEntryStream $"{manifestDir}/songs_dlc_integrationtest.hsan"
                    let! (headers: Manifest) = (Manifest.fromJsonStream headerStream).AsTask()
                    Expect.isNone headers.RsxrEntries "Header has no hidden entries"
                    let headerAttributes = headers.Entries[attributes.PersistentID].Attributes

                    for attr in [ attributes; headerAttributes ] do
                        Expect.equal attr.ExtendedRange (Some ExtendedRangeMarker.Current) "Manifest has the marker"
                        Expect.sequenceEqual (attr.Tuning.Value.ToArray()) tuning "Tuning in the manifest is correct"
                        let isBass = (instrument = ExtendedSNG.Instrument.Bass)
                        Expect.equal (attr.ArrangementName = "Bass") isBass "Arrangement name is correct"
                }

            testTask $"Standard arrangements in the {platform} package have standard charts and manifests" {
                use psarc = openPackage platform

                for name in [ "lead"; "bass" ] do
                    let! (chart: byte array) = getChart psarc platform name
                    use stream = new MemoryStream(chart)
                    let sng = SNG.Read(BinaryReaders.LittleEndianBinaryReader(stream))
                    let! (attributes: Attributes) = getManifestAttributes psarc $"{manifestDir}/integrationtest_{name}.json"

                    Expect.equal stream.Position stream.Length "The whole chart was read"
                    Expect.hasLength sng.MetaData.Tuning 6 "Chart has six strings"
                    Expect.isNone attributes.ExtendedRange "Manifest does not have the marker"
                    Expect.hasLength (attributes.Tuning.Value.ToArray()) 6 "Manifest has six strings"

                for name in [ "vocals"; "jvocals" ] do
                    let! (chart: byte array) = getChart psarc platform name
                    Expect.isNonEmpty chart "Vocals can be unpacked"
            }

        testTask "Show lights can be generated from an eight string arrangement" {
            let! project = loadProject []
            let vocals = project.Arrangements |> List.filter (Arrangement.pickVocals >> Option.isSome)
            let project = { project with Arrangements = Instrumental(createEightString buildDir) :: vocals }

            let! _ = buildProject (WithoutPlatformOrExtension(Path.Combine(buildDir, "only_extended"))) config project

            Expect.isTrue (File.Exists(Path.Combine(buildDir, "auto_showlights.xml"))) "Show lights were generated"
            Expect.isTrue (File.Exists(Path.Combine(buildDir, "only_extended_rsxr_p.psarc"))) "Package was built"
        }

        for platform in [ PC; Mac ] do
            let config = { config with Platforms = [ platform ] }
            let ending = getPackageEnding platform

            testTask $"Package name without the extended range ending is refused ({platform})" {
                let! project = loadProject [ createEightString buildDir ]
                let project = addStandardArrangements 6 project
                let path = Path.Combine(buildDir, $"other{ending}")
                do! expectBuildError $"_rsxr{ending}" (WithPlatformAndExtension path) config project
                Expect.isFalse (File.Exists path) "No file was created"
            }

            testTask $"Standard package can't have the extended range ending ({platform})" {
                let! project = loadProject []
                let targetPath = WithPlatformAndExtension(getPackagePath platform)
                do! expectBuildError $"can't end with _rsxr{ending}" targetPath config project
            }

        testTask "XML file with another number of strings is refused" {
            let eightString = createEightString buildDir

            for count in [ None; Some 7 ] do
                let! project = loadProject [ { eightString with ExtendedStringCount = count } ]
                do! expectBuildError "number of strings is not the same" targetPath config project
        }

        testTask "Tuning that is out of range is refused" {
            let! project = loadProject [ { createEightString buildDir with Tuning = Array.replicate 8 -25s } ]
            do! expectBuildError "from -24 to 24" targetPath config project
        }
    ]
