module PsarcImportTests

open DLCBuilder
open Expecto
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
        for name, keepStandard in [ "shared_p.psarc", true; "extended_rsxr_p.psarc", false ] do
            testTask $"Package {name} can be imported and replaced" {
                let directory = createDirectory name
                let packagePath = Path.Combine(directory, name)
                let projectDirectory = Path.Combine(AppContext.BaseDirectory, "project")
                let! (project: DLCProject) = DLCProject.load (Path.Combine(projectDirectory, "Integration_Test.rs2dlc"))

                let sevenString =
                    createSevenString
                        (Path.Combine(projectDirectory, "arr_lead_RS2.xml"))
                        (Path.Combine(directory, "seven.xml"))

                let others =
                    project.Arrangements
                    |> List.filter (fun arr -> keepStandard || Arrangement.getGroup arr <> StandardRange)

                let! _ = replacePackage packagePath { project with Arrangements = sevenString :: others }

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
    ]
