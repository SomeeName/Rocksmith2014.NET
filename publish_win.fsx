#r "nuget: Fake.Installer.InnoSetup"

#load "publish.fsx"

open Publish
open Fake.Core
open Fake.IO
open Fake.IO.FileSystemOperators
open Fake.Installer

/// The SDK can leave programs out of the build with only a warning.
let checkTools buildDir =
    for tool in [ "ww2ogg.exe"; "revorb.exe" ] do
        let path = buildDir </> "Tools" </> tool
        if not (File.exists path) then
            failwith $"%s{path} is missing."

    buildDir

let createInstaller buildDir =
    let scriptPath = buildDir </> "setup.iss"
    let installerDir = buildDir </> "installer"

    File.readAsString (dlcBuilderDir </> "setup.iss")
    |> String.replace "%VERSION%" version
    |> File.writeString false scriptPath

    InnoSetup.build (fun p ->
        { p with
            ToolPath = @"C:\Program Files (x86)\Inno Setup 6\ISCC.exe"
            OutputFolder = installerDir
            ScriptFile = scriptPath
        })

cleanPublishDirectory ()
publishBuilder Windows
|> checkTools
|> createInstaller
