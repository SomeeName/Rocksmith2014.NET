#r "nuget: Fake.DotNet.Cli"
#r "nuget: Fake.IO.FileSystem"
#r "nuget: Fake.IO.Zip"

open Fake.Core
open Fake.DotNet
open Fake.IO
open Fake.IO.FileSystemOperators
open Fake.IO.Globbing.Operators
open System
open System.IO
open System.Runtime.InteropServices
open System.Xml.Linq

type TargetPlatform =
    | Windows
    | MacOS
    | Linux
    override this.ToString() =
        match this with
        | Windows -> "win"
        | MacOS -> "mac"
        | Linux -> "linux"

let publishDir = __SOURCE_DIRECTORY__ </> "publish"
let samplesDir = __SOURCE_DIRECTORY__ </> "samples"
let dlcBuilderDir = samplesDir </> "DLCBuilder"

let msBuildParams trim =
    let properties =
        [ "PublishSingleFile", "true"
          if trim then
            "PublishTrimmed", "true"
            "TrimMode", "link" ]

    { MSBuild.CliArguments.Create() with
        Properties = properties
        // https://github.com/fsprojects/FAKE/issues/2744
        DisableInternalBinLog = true }

let version =
    let project = XDocument.Load(dlcBuilderDir </> "DLCBuilder.fsproj")
    (project.Descendants("Version") |> Seq.exactlyOne).Value

let cleanPublishDirectory () =
    if Directory.Exists(publishDir) then
        Directory.Delete(publishDir, recursive=true)

let createConfig (appName: string) (platform: TargetPlatform) (trim: bool) (arg: DotNet.PublishOptions) =
    let targetDir = publishDir </> $"%s{appName}-%O{platform}"
    let runtime =
        match platform with
        | Windows -> "win-x64"
        | MacOS -> "osx-x64"
        | Linux -> "linux-x64"

    { arg with OutputPath = Some targetDir
               Configuration = DotNet.BuildConfiguration.Release
               Runtime = Some runtime
               SelfContained = Some(runtime <> "win-x64")
               MSBuildParams = msBuildParams trim }

let chmod arg file =
    CreateProcess.fromRawCommand "chmod" [ arg; file ]
    |> CreateProcess.ensureExitCode
    |> Proc.run
    |> ignore

let zip workingDir targetFile dirToZip =
    Shell.cd workingDir
    CreateProcess.fromRawCommand "zip" [ "-r"; targetFile; dirToZip ]
    |> CreateProcess.ensureExitCode
    |> Proc.run
    |> ignore

let publishBuilder (platform: TargetPlatform) =
    dlcBuilderDir </> "DLCBuilder.fsproj"
    |> DotNet.publish (createConfig "dlcbuilder-extended" platform false)

    // Return the target directory
    publishDir </> $"dlcbuilder-extended-%O{platform}"

let createZipArchive (platform: TargetPlatform) =
    let targetFile = publishDir </> $"DLCBuilderExtended-%O{platform}-%s{version}.zip"
    let dirToZip =
        match platform with
        | Windows ->
            "dlcbuilder-extended-win"
        | MacOS ->
            "DLC Builder Extended.app"
        | Linux ->
            "dlcbuilder-extended-linux"

    if RuntimeInformation.IsOSPlatform(OSPlatform.Windows) then
        let dirToZip = publishDir </> dirToZip
        let workingDir = dirToZip
        !! $"%s{dirToZip}/**" |> Zip.zip workingDir targetFile
    else
        // Using FAKE's zip loses the executable permissions
        zip publishDir targetFile dirToZip

    targetFile
