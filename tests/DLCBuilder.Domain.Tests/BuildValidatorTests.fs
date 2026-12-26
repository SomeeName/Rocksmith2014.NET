module BuildValidatorTests

open DLCBuilder
open Expecto
open Rocksmith2014.Common
open Rocksmith2014.DLCProject
open System
open System.IO

let vocals =
    { Id = ArrangementId.New
      XmlPath = ""
      Japanese = false
      CustomFont = None
      MasterId = 1
      PersistentId = Guid.NewGuid() }

let toneKey1 = "Tone_1"

let instrumental =
    { Instrumental.Empty with
          XmlPath = "instrumental.xml"
          BaseTone = "Base_Tone"
          Tones = [ toneKey1; "Tone_2"; "Tone_3"; "Tone_4" ]
          MasterId = 12345 }

let existingFile = Directory.EnumerateFiles(Directory.GetCurrentDirectory(), "*.*") |> Seq.head

let validProject =
    { Version = "1"
      DLCKey = "Abcdefghijklmn"
      ArtistName = SortableString.Create "Artist"
      JapaneseArtistName = None
      JapaneseTitle = None
      Title = SortableString.Create "Title"
      AlbumName = SortableString.Create "Album"
      Year = DateTime.Now.Year
      AlbumArtFile = existingFile
      AudioFile = { AudioFile.Empty with Path = existingFile }
      AudioFileLength = None
      AudioPreviewFile = { AudioFile.Empty with Path = existingFile }
      AudioPreviewStartTime = None
      PitchShift = None
      IgnoredIssues = Set.empty
      Arrangements = [ Instrumental instrumental ]
      Tones = List.empty
      Author = None }

let guitar stringCount =
    { instrumental with
        ExtendedStringCount = Some stringCount
        Tuning = Array.zeroCreate (max 6 stringCount) }

let bass stringCount =
    { guitar stringCount with Name = ArrangementName.Bass; RouteMask = RouteMask.Bass }

let validateArrangement inst =
    BuildValidator.validate { validProject with Arrangements = [ Instrumental inst ] }

let expectError errorType result =
    match result with
    | Ok () ->
        failwith "Expected error."
    | Error error ->
        Expect.equal error errorType "Validation error is correct"

[<Tests>]
let tests =
    testList "Build Validator Tests" [
        testCase "Valid project passes" <| fun _ ->
            let result = BuildValidator.validate validProject

            Expect.isOk result "Validation passed"

        testCase "Detects project without any arrangements" <| fun _ ->
            let project = { validProject with Arrangements = List.empty }

            BuildValidator.validate project
            |> expectError NoArrangements

        testCase "Detects project without main audio file" <| fun _ ->
            let project = { validProject with AudioFile = AudioFile.Empty }

            BuildValidator.validate project
            |> expectError MainAudioFileNotSet

        testCase "Detects invalid DLC key" <| fun _ ->
            let project = { validProject with DLCKey = "a" }

            BuildValidator.validate project
            |> expectError InvalidDLCKey

        testCase "Detects empty artist name" <| fun _ ->
            let project = { validProject with ArtistName = { validProject.ArtistName with Value = "" } }

            BuildValidator.validate project
            |> expectError ArtistNameEmpty

        testCase "Detects missing album art file" <| fun _ ->
            let project = { validProject with AlbumArtFile = "na" }

            BuildValidator.validate project
            |> expectError AlbumArtNotFound

        testCase "Detects missing main audio file" <| fun _ ->
            let project = { validProject with AudioFile = { validProject.AudioFile with Path = "na" } }

            BuildValidator.validate project
            |> expectError MainAudioFileNotFound

        testCase "Detects missing base tone key" <| fun _ ->
            let invalidInstrumental = { instrumental with BaseTone = "" }
            let project = { validProject with Arrangements = [ Instrumental invalidInstrumental ] }

            BuildValidator.validate project
            |> expectError MissingBaseToneKey

        testCase "Detects same persistent ID" <| fun _ ->
            let project = { validProject with Arrangements = [ Instrumental instrumental; Instrumental instrumental ] }

            BuildValidator.validate project
            |> expectError SamePersistentID

        testCase "Detects same key on multiple tones" <| fun _ ->
            let project =
                let tone = { testTone with Key = toneKey1 }
                let instrumental2 = { instrumental with PersistentId = Guid.NewGuid(); MasterId = Random.Shared.Next() }
                { validProject with
                    Arrangements = [ Instrumental instrumental; Instrumental instrumental2 ]
                    Tones = [ tone; tone ] }

            BuildValidator.validate project
            |> expectError (MultipleTonesSameKey toneKey1)

        testCase "Detects conflicting vocals arrangements" <| fun _ ->
            let vocals2 = { vocals with PersistentId = Guid.NewGuid() }
            let project = { validProject with Arrangements = [ Vocals vocals; Vocals vocals2 ] }

            BuildValidator.validate project
            |> expectError ConflictingVocals

        testCase "Extended range arrangements with the lowest and highest tuning pass" <| fun _ ->
            for inst in [ guitar 7; guitar 8; bass 5; bass 6 ] do
                for offset in [ -24s; 24s ] do
                    let result = validateArrangement { inst with Tuning = Array.map (fun _ -> offset) inst.Tuning }

                    Expect.isOk result "Validation passed"

        testCase "Detects string count that does not fit the instrument" <| fun _ ->
            for inst in
                [ guitar 5
                  guitar 6
                  guitar 9
                  bass 7
                  bass 8
                  { guitar 7 with Name = ArrangementName.Bass }
                  { bass 5 with Name = ArrangementName.Lead }
                  { guitar 8 with Tuning = Array.zeroCreate 7 } ] do
                validateArrangement inst
                |> expectError InvalidExtendedRangeStringCount

        testCase "Detects extended range tuning that is out of range" <| fun _ ->
            for inst in [ guitar 7; guitar 8; bass 5; bass 6 ] do
                for offset in [ -25s; 25s ] do
                    let lastString = inst.ExtendedStringCount.Value - 1

                    validateArrangement { inst with Tuning = Array.updateAt lastString offset inst.Tuning }
                    |> expectError InvalidExtendedRangeTuning

        testCase "Unused tuning value of five string bass is not checked" <| fun _ ->
            let inst = bass 5
            let result = validateArrangement { inst with Tuning = Array.updateAt 5 30s inst.Tuning }

            Expect.isOk result "Validation passed"

        testCase "Detects extended range main arrangement on a path with a standard arrangement" <| fun _ ->
            let alternative = { instrumental with Priority = ArrangementPriority.Alternative; PersistentId = Guid.NewGuid() }
            let validateWith arrangements =
                BuildValidator.validate { validProject with Arrangements = List.map Instrumental arrangements }

            validateWith [ alternative; guitar 7 ]
            |> expectError ExtendedRangeMainArrangement

            Expect.isOk (validateWith [ alternative; bass 5 ]) "Other path"
            Expect.isOk (validateWith [ instrumental; { guitar 7 with Priority = ArrangementPriority.Alternative; PersistentId = Guid.NewGuid() } ]) "Standard main arrangement"

            // With more than five, the package needs the mod
            let sixStandard = List.init 6 (fun _ -> { alternative with PersistentId = Guid.NewGuid() })
            Expect.isOk (validateWith (guitar 7 :: sixStandard)) "Package that needs the mod"

        testCase "Mac package is left out for extended range arrangements" <| fun _ ->
            let extendedProject = { validProject with Arrangements = [ Instrumental(guitar 7) ] }
            let getPlatforms platforms project =
                ReleasePackageBuilder.getPlatforms { Configuration.Default with ReleasePlatforms = set platforms } project

            Expect.equal (getPlatforms [ PC; Mac ] extendedProject) [ PC ] "Only PC"
            Expect.equal (getPlatforms [ Mac ] extendedProject) [ Mac ] "Mac is kept, so that the build shows an error"
            Expect.hasLength (getPlatforms [ PC; Mac ] validProject) 2 "Both platforms for a standard project"
    ]
