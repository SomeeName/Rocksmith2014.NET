module PsarcImportTests

open DLCBuilder
open Expecto
open Rocksmith2014.Common
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO

let private testDirectory = Path.Combine(AppContext.BaseDirectory, "psarc_import")

let private createDirectory name =
    let path = Path.Combine(testDirectory, name)
    if Directory.Exists path then Directory.Delete(path, true)
    Directory.CreateDirectory(path).FullName

let private config =
    { Configuration.Default with
        ConvertAudio = None
        RemoveDDOnImport = true
        CreateEOFProjectOnImport = true }

/// Creates a seven string arrangement that uses its highest string.
let private createSevenString sourcePath targetPath =
    let xml = InstrumentalArrangement.Load(sourcePath: string)
    xml.MetaData.Tuning.SetExtendedStringCount 7
    xml.Levels[xml.Levels.Count - 1].Notes[0].String <- 6y
    xml.Save(targetPath)

    match Arrangement.fromFile (fun _ _ -> "guitar") targetPath with
    | Ok(Instrumental inst, _) -> Instrumental { inst with Priority = ArrangementPriority.Alternative }
    | other -> failwith $"Unexpected result: {other}"

/// Loads the test project with an added seven string arrangement.
let private loadProject directory keepStandard =
    task {
        let projectDirectory = Path.Combine(AppContext.BaseDirectory, "project")
        let! (project: DLCProject) = DLCProject.load (Path.Combine(projectDirectory, "Integration_Test.rs2dlc"))

        let sevenString =
            createSevenString
                (Path.Combine(projectDirectory, "arr_lead_RS2.xml"))
                (Path.Combine(directory, "seven.xml"))

        let others =
            project.Arrangements
            |> List.filter (fun arr -> keepStandard || Arrangement.getGroup arr <> StandardRange)

        return { project with Arrangements = sevenString :: others }
    }

let private getExtended (project: DLCProject) =
    project.Arrangements
    |> List.filter (fun arr -> Arrangement.getGroup arr = ExtendedRange)
    |> List.choose Arrangement.pickInstrumental

let private replacePackage path project =
    let data = { PsarcPath = path; TempDirectory = testDirectory; AppId = None; BuildToolVersion = None }
    ReleasePackageBuilder.buildReplacePsarc data config project

[<Tests>]
let tests =
    testSequenced <| testList "PSARC Import Tests" [
        for name, keepStandard in
            [ "shared_p.psarc", true
              "shared_m.psarc", true
              "extended_rsxr_p.psarc", false
              "extended_rsxr_m.psarc", false ] do
            testTask $"Package {name} can be imported and replaced" {
                let directory = createDirectory name
                let packagePath = Path.Combine(directory, name)
                let! project = loadProject directory keepStandard
                let! _ = replacePackage packagePath project

                let importDirectory = Path.Combine(directory, "import")
                let! (imported: PsarcImportTypes.PsarcImportResult) = StateUtils.importPsarc config importDirectory packagePath

                let inst = getExtended imported.GeneratedProject |> List.exactlyOne
                let xml = InstrumentalArrangement.Load inst.XmlPath
                Expect.equal inst.ExtendedStringCount (Some 7) "String count is correct"
                Expect.hasLength xml.Levels 1 "DD levels were removed"
                Expect.exists xml.Levels[0].Notes (fun note -> note.String = 6y) "Note on the highest string exists"
                Expect.equal
                    (File.Exists(Path.Combine(importDirectory, "notes.eof")))
                    keepStandard
                    "EOF project is created only for the standard arrangements"

                let! _ = replacePackage packagePath imported.GeneratedProject
                let! (replaced: PsarcImportTypes.PsarcImportResult) = StateUtils.importPsarc config (Path.Combine(directory, "import2")) packagePath
                let replacedInst = getExtended replaced.GeneratedProject |> List.exactlyOne
                Expect.equal replacedInst.PersistentId inst.PersistentId "Arrangement is still in the package"
            }

        for keepStandard, infix in [ true, ""; false, "_rsxr" ] do
            for platforms in [ [ PC; Mac ]; [ Mac ] ] do
                testTask $"Release packages{infix} are built for {platforms}" {
                    let directory = createDirectory "release"
                    let! project = loadProject directory keepStandard
                    let config = { config with ReleasePlatforms = set platforms }
                    let projectPath = Path.Combine(directory, "test.rs2dlc")

                    let! completed, _ = ReleasePackageBuilder.build (Some projectPath) config project

                    match completed with
                    | BuildCompleteType.Release paths ->
                        let endings = platforms |> List.map (function PC -> $"{infix}_p.psarc" | Mac -> $"{infix}_m.psarc")
                        Expect.hasLength paths endings.Length "Correct number of packages"

                        for path, ending in Seq.zip paths endings do
                            Expect.stringEnds path $"v{project.Version.Replace('.', '_')}{ending}" "File name is correct"
                            Expect.isTrue (File.Exists path) "Package was built"
                    | other ->
                        failwith $"Unexpected result: {other}"
                }
    ]
