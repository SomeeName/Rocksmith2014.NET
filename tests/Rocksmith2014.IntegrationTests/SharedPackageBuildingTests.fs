module SharedPackageBuildingTests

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
    Path.Combine(AppContext.BaseDirectory, "build_shared")

let private packagePath = Path.Combine(buildDir, "test_v1_p.psarc")
let private hiddenManifestDir = "rsxr/songs_dlc_integrationtest"
let private targetPath = WithoutPlatformOrExtension(Path.Combine(buildDir, "test_v1"))

let private loadSharedProject () =
    loadProject [ createEightString buildDir; createBass buildDir ]

let private isInstrumental = Arrangement.pickInstrumental >> Option.isSome

/// Checks that a chart is encrypted.
let private expectEncryptedChart psarc path =
    task {
        let! (data: byte array) = getEntry psarc path
        Expect.equal (BitConverter.ToInt32(data, 4)) 3 $"{path} is compressed and encrypted"
    }

let private getHeader (psarc: PSARC) =
    task {
        use! stream = psarc.GetEntryStream $"{manifestDir}/songs_dlc_integrationtest.hsan"
        return! Manifest.fromJsonStream stream
    }

[<Tests>]
let tests =
    testSequenced <| testList "Shared Package Building Tests" [
        testTask "One encrypted package is built" {
            if Directory.Exists(buildDir) then Directory.Delete(buildDir, true)
            Directory.CreateDirectory(buildDir) |> ignore

            let! project = loadSharedProject ()
            let! (paths: string array, _) = buildProject targetPath config project

            Expect.equal paths [| packagePath |] "Name of the package is correct"
            Expect.hasLength (Directory.GetFiles(buildDir, "*.psarc")) 1 "Only one package was built"

            let header = File.ReadAllBytes(packagePath)[..31]
            Expect.equal (Encoding.ASCII.GetString header[..3]) "PSAR" "Magic is correct"
            Expect.sequenceEqual header[28..] [| 0uy; 0uy; 0uy; 4uy |] "Table of contents is encrypted"
        }

        testTask "Files of the extended arrangements have their own folder and extension" {
            use psarc = PSARC.OpenFile packagePath

            let getNames (directory: string) =
                psarc.Manifest
                |> List.filter (String.startsWith $"{directory}/")
                |> List.map (fun path -> path.Substring(directory.Length + 1))
                |> List.sort

            Expect.equal
                (getNames manifestDir)
                [ "integrationtest_bass.json"
                  "integrationtest_jvocals.json"
                  "integrationtest_lead.json"
                  "integrationtest_vocals.json"
                  "songs_dlc_integrationtest.hsan" ]
                "Manifests are correct"

            Expect.equal
                (getNames hiddenManifestDir)
                [ "integrationtest_bass2.json"; "integrationtest_lead2.json" ]
                "Hidden manifests are correct"

            Expect.equal
                (getNames "songs/bin/generic")
                [ "integrationtest_bass.sng"
                  "integrationtest_bass2.tpx"
                  "integrationtest_jvocals.sng"
                  "integrationtest_lead.sng"
                  "integrationtest_lead2.tpx"
                  "integrationtest_vocals.sng" ]
                "Charts are correct"

            let fileNames = psarc.Manifest |> List.map (fun path -> Path.GetFileName(path).ToLowerInvariant())
            Expect.hasLength (List.distinct fileNames) fileNames.Length "File names are unique"
        }

        testTask "Header lists the extended arrangements in their own section" {
            use psarc = PSARC.OpenFile packagePath
            let! (project: DLCProject) = loadSharedProject ()
            let! (header: Manifest) = getHeader psarc

            let getIds group =
                project.Arrangements
                |> List.filter (fun arr -> Arrangement.getGroup arr = group)
                |> List.filter (Arrangement.pickShowlights >> Option.isNone)
                |> List.map (fun arr -> (Arrangement.getPersistentId arr).ToString("N").ToUpperInvariant())

            let entries = header.Entries |> Map.toList
            let hiddenEntries = header.RsxrEntries.Value |> Map.toList

            Expect.containsAll (List.map fst entries) (getIds StandardRange @ getIds Other) "Visible IDs are correct"
            Expect.hasLength entries 4 "Only normal arrangements and vocals are visible"
            Expect.hasLength hiddenEntries 2 "Two arrangements are hidden"
            Expect.equal (Manifest.getAllEntries header) (entries @ hiddenEntries) "All entries are returned"

            for _, entry in entries do
                Expect.isNone entry.Attributes.ExtendedRange "Visible entry has no marker"

            for _, entry in hiddenEntries do
                Expect.equal entry.Attributes.ExtendedRange (Some ExtendedRangeMarker.Current) "Hidden entry has the marker"
                Expect.equal entry.Attributes.SongKey project.DLCKey "Hidden entry belongs to the song"

            let! (data: byte array) = getEntry psarc $"{manifestDir}/songs_dlc_integrationtest.hsan"
            let json = Encoding.UTF8.GetString data
            Expect.hasLength (json.Split "\"RsxrEntries\"") 2 "Section is written once"
        }

        for name, tuningLength in [ "lead2", 8; "bass2", 5 ] do
            testTask $"Hidden manifest and chart of {name} are correct" {
                use psarc = PSARC.OpenFile packagePath

                let! (attributes: Attributes) = getManifestAttributes psarc $"{hiddenManifestDir}/integrationtest_{name}.json"
                Expect.equal attributes.SongAsset $"urn:application:physx-terrain:integrationtest_{name}" "Chart is correct"
                Expect.equal attributes.SongXml "urn:application:xml:integrationtest_showlights" "XML is correct"
                Expect.equal attributes.ShowlightsXML attributes.SongXml "Show lights are correct"
                Expect.equal attributes.ManifestUrn $"urn:database:json-db:integrationtest_{name}" "Manifest is correct"
                Expect.equal attributes.ExtendedRange (Some ExtendedRangeMarker.Current) "Manifest has the marker"

                let! (header: Manifest) = getHeader psarc
                let headerAttributes = header.RsxrEntries.Value[attributes.PersistentID].Attributes
                Expect.equal headerAttributes.Tuning attributes.Tuning "Tuning is the same in the header"

                let chartPath = $"songs/bin/generic/integrationtest_{name}.tpx"
                do! expectEncryptedChart psarc chartPath
                use! packed = psarc.GetEntryStream chartPath
                use unpacked = new MemoryStream()
                do! SNG.unpack packed unpacked PC
                unpacked.Position <- 0L
                let _, sng = ExtendedSNG.read unpacked
                Expect.hasLength sng.MetaData.Tuning tuningLength "Chart has the correct string count"
                Expect.sequenceEqual sng.MetaData.Tuning (attributes.Tuning.Value.ToArray()) "Tuning is the same in the chart"
            }

        testTask "Manifests and charts of the standard arrangements are normal" {
            use psarc = PSARC.OpenFile packagePath

            for name in [ "lead"; "bass" ] do
                let! (attributes: Attributes) = getManifestAttributes psarc $"{manifestDir}/integrationtest_{name}.json"
                Expect.equal attributes.SongAsset $"urn:application:musicgame-song:integrationtest_{name}" "Chart is correct"
                Expect.equal attributes.SongXml $"urn:application:xml:integrationtest_{name}" "XML is correct"
                Expect.isNone attributes.ExtendedRange "Manifest does not have the marker"

                use! stream = psarc.GetEntryStream $"songs/bin/generic/integrationtest_{name}.sng"
                let! (sng: SNG) = SNG.fromStream stream PC
                Expect.hasLength sng.MetaData.Tuning 6 "Chart has six strings"

            for name in [ "lead"; "bass"; "vocals"; "jvocals" ] do
                do! expectEncryptedChart psarc $"songs/bin/generic/integrationtest_{name}.sng"
        }

        testTask "Aggregate graph has the real paths of the files" {
            use psarc = PSARC.OpenFile packagePath
            let! (data: byte array) = getEntry psarc "integrationtest_aggregategraph.nt"
            let graph = AggregateGraph.parse (Encoding.UTF8.GetString data)

            for item in graph.Items do
                Expect.contains psarc.Manifest (item.RelPath.TrimStart '/') "File exists in the package"

            let isChartOrManifest (path: string) =
                List.exists (fun extension -> String.endsWith extension path) [ ".sng"; ".tpx"; ".json" ]

            Expect.hasLength
                (graph.Items |> List.filter (fun item -> isChartOrManifest item.RelPath))
                (psarc.Manifest |> List.filter isChartOrManifest |> List.length)
                "All charts and manifests are listed"

            let hiddenCharts = graph.Items |> List.filter (fun item -> String.endsWith ".tpx" item.RelPath)
            Expect.hasLength hiddenCharts 2 "Two hidden charts are listed"

            for item in hiddenCharts do
                Expect.equal item.Tags [ "application"; "physx-terrain" ] "Tags are correct"
                Expect.equal item.Canonical "/songs/bin/generic" "Canonical is correct"
                Expect.equal item.LogPath (Some $"/songs/bin/{item.Name}.tpx") "Logical path is correct"
        }

        testTask "X-block has only the visible arrangements" {
            use psarc = PSARC.OpenFile packagePath
            use! stream = psarc.GetEntryStream "gamexblocks/nsongs/integrationtest.xblock"

            let manifests =
                (XBlock.deserialize stream).EntitySet
                |> Array.map (fun entity ->
                    (entity.Properties |> Array.find (fun prop -> prop.Name = "Manifest")).Set.Value)
                |> Array.sort

            Expect.sequenceEqual
                manifests
                ([ "bass"; "jvocals"; "lead"; "vocals" ] |> List.map (sprintf "urn:database:json-db:integrationtest_%s"))
                "Entities are correct"
        }

        testTask "Package type depends on the arrangements" {
            let! (standard: DLCProject) = loadProject []
            let! (mixed: DLCProject) = loadSharedProject ()

            let withoutStandard =
                mixed.Arrangements |> List.filter (fun arr -> Arrangement.getGroup arr <> StandardRange)

            for project, expected in
                [ standard, StandardPackage
                  addStandardArrangements 6 standard, StandardPackage
                  mixed, SharedPackage
                  addStandardArrangements 5 mixed, SharedPackage
                  addStandardArrangements 6 mixed, ExtendedRangePackage
                  { mixed with Arrangements = withoutStandard }, ExtendedRangePackage
                  { mixed with Arrangements = List.filter isInstrumental withoutStandard }, ExtendedRangePackage ] do
                Expect.equal (DLCProject.getPackageType project) expected "Package type is correct"
        }

        testTask "Existing package can be replaced only if the name is correct" {
            let! project = loadSharedProject ()

            let! (paths: string array, _) = buildProject (WithPlatformAndExtension packagePath) config project
            Expect.equal paths [| packagePath |] "Package was replaced"

            let wrongPath = Path.Combine(buildDir, "test_v1_rsxr_p.psarc")
            do! expectBuildError "can't end with _rsxr_p.psarc" (WithPlatformAndExtension wrongPath) config project
            Expect.isFalse (File.Exists wrongPath) "No file was created"
        }

        testTask "Mac package is refused" {
            let! project = loadSharedProject ()
            do! expectBuildError "only be built for PC" targetPath { config with Platforms = [ Mac ] } project
        }

        testTask "Package can't be converted to Mac" {
            use psarc = PSARC.OpenFile packagePath

            Expect.throws (fun () -> (PlatformConverter.pcToMac psarc).GetAwaiter().GetResult()) "Conversion is refused"
        }

        testTask "Package can't be imported yet" {
            Expect.throws
                (fun () -> (PsarcImporter.import ignore packagePath buildDir).GetAwaiter().GetResult() |> ignore)
                "Import is refused"
        }
    ]
