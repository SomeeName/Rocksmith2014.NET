module DLCProjectTests

open Expecto
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System.IO
open System.Threading
open System

let private projectWithExistingFiles =
    let existingFile1, existingFile2 =
        let dir = AppDomain.CurrentDomain.BaseDirectory
        let path1, path2 = Path.Combine(dir, "dummy_audio.ogg"), Path.Combine(dir, "dummy_preview.ogg")
        if not <| File.Exists path1 then
            File.WriteAllText(path1, "dummy content")
        if not <| File.Exists path2 then
            File.WriteAllText(path2, "dummy content")
        path1, path2

    { testProject with
        AudioFile = { testProject.AudioFile with Path = existingFile1 }
        AudioPreviewFile = { testProject.AudioPreviewFile with Path = existingFile2 } }

/// Saves a project with the arrangement, edits the file and loads it again.
let private saveAndLoad (edit: string -> string) (inst: Instrumental) =
    task {
        let path = Path.GetTempFileName()

        try
            do! DLCProject.save path { testProject with Arrangements = [ Instrumental inst ] }
            let json = File.ReadAllText path |> edit
            File.WriteAllText(path, json)
            let! project = DLCProject.load path

            return json, project.Arrangements |> List.pick Arrangement.pickInstrumental
        finally
            File.Delete path
    }

let private defaultConversionTimeSpan = TimeSpan.FromSeconds(3.0)

[<Tests>]
let dlcProjectTests =
    testSequenced <| testList "DLC Project Tests" [
        test "Audio files that need converting can be discovered" {
            let files = DLCProject.getFilesThatNeedConverting defaultConversionTimeSpan projectWithExistingFiles

            Expect.hasLength files 2 "Two files need converting"
            Expect.sequenceEqual files [ projectWithExistingFiles.AudioFile.Path; projectWithExistingFiles.AudioPreviewFile.Path ] "Filenames are correct"
        }

        test "Audio file that is older than wem file does not need converting" {
            let audioPath = projectWithExistingFiles.AudioFile.Path
            let wemPath = Path.ChangeExtension(audioPath, "wem")
            File.WriteAllText(wemPath, "dummy content")

            let files = DLCProject.getFilesThatNeedConverting defaultConversionTimeSpan projectWithExistingFiles

            Expect.hasLength files 1 "One file needs converting"
            File.Delete wemPath
        }

        test "Custom audio files that need converting can be discovered" {
            let lead = { testLead with CustomAudio = Some projectWithExistingFiles.AudioFile }
            let project = { projectWithExistingFiles with Arrangements = [ Instrumental lead ] }

            let files = DLCProject.getFilesThatNeedConverting defaultConversionTimeSpan project

            Expect.hasLength files 3 "Three files need converting"
        }

        test "Audio file that is newer than converted wem file needs converting" {
            let audioPath = projectWithExistingFiles.AudioFile.Path
            let wemPath = Path.ChangeExtension(audioPath, "wem")
            File.WriteAllText(wemPath, "dummy content")
            // Ensure that the source audio file is newer
            let waitTime = TimeSpan.FromSeconds(0.5)
            Thread.Sleep(int waitTime.TotalMilliseconds + 200)
            File.WriteAllText(audioPath, "dummy content")

            let files = DLCProject.getFilesThatNeedConverting waitTime projectWithExistingFiles

            Expect.hasLength files 2 "Two files need converting"
            File.Delete audioPath
            File.Delete wemPath
        }

        testTask "String count of extended range arrangement is saved" {
            let bass = { testLead with RouteMask = RouteMask.Bass; ExtendedStringCount = Some 5 }

            let! (_, loaded: Instrumental) = saveAndLoad id bass

            Expect.equal loaded.ExtendedStringCount (Some 5) "String count is correct"
        }

        testTask "Edited bass tuning is not changed when the project is loaded" {
            let bass =
                { testLead with
                    RouteMask = RouteMask.Bass
                    ExtendedStringCount = Some 5
                    // Looks like a tuning written by Charter
                    Tuning = [| -3s; -3s; -3s; -3s; -2s; 0s |] }

            let! (_, loaded: Instrumental) = saveAndLoad id bass

            Expect.equal loaded.Tuning bass.Tuning "Tuning is the same"
        }

        testTask "String count of standard arrangement is not saved" {
            let! (json: string, loaded: Instrumental) = saveAndLoad id testLead

            Expect.isFalse (json.Contains "StringCount") "File does not contain string count"
            Expect.isNone loaded.ExtendedStringCount "Arrangement is not extended range"
        }

        testTask "Missing string count and tuning of extended range bass are read from the XML file" {
            let xmlPath = Path.GetTempFileName()

            try
                let arr = InstrumentalArrangement.Load("instrumental.xml")
                // The chords in the test file use six strings
                arr.ChordTemplates.Clear()
                arr.MetaData.ArrangementProperties.PathLead <- false
                arr.MetaData.ArrangementProperties.PathBass <- true
                arr.MetaData.Tuning.SetExtendedStringCount(5)
                // Charter's tuning for B E A D G
                [| -5s; -5s; -5s; -5s; -4s; 0s |].CopyTo(arr.MetaData.Tuning.Strings, 0)
                arr.Save(xmlPath)
                // The low tuning fix was used in the older version
                let bass =
                    { testLead with
                        RouteMask = RouteMask.Bass
                        XmlPath = xmlPath
                        Tuning = Array.replicate 6 7s
                        TuningPitch = 220. }

                let! (_, loaded: Instrumental) = saveAndLoad id bass

                Expect.equal loaded.ExtendedStringCount (Some 5) "String count is correct"
                Expect.equal loaded.Tuning (Array.zeroCreate 6) "Tuning is relative to standard bass tuning"
                Expect.equal loaded.TuningPitch 440. "Tuning pitch is correct"
            finally
                File.Delete xmlPath
        }

        testTask "Bass tuning written by Charter is converted when a project from an older version is loaded" {
            let xmlPath = Path.GetTempFileName()

            try
                let arr = InstrumentalArrangement.Load("instrumental.xml")
                // The chords in the test file use six strings
                arr.ChordTemplates.Clear()
                arr.MetaData.ArrangementProperties.PathLead <- false
                arr.MetaData.ArrangementProperties.PathBass <- true
                arr.MetaData.Tuning.SetExtendedStringCount(5)
                // Charter's tuning for A E A D G
                [| -7s; -5s; -5s; -5s; -4s; 0s |].CopyTo(arr.MetaData.Tuning.Strings, 0)
                arr.Save(xmlPath)
                let bass =
                    { testLead with
                        RouteMask = RouteMask.Bass
                        XmlPath = xmlPath
                        ExtendedStringCount = Some 5
                        Tuning = Array.copy arr.MetaData.Tuning.Strings }
                let editedBass = { bass with Tuning = [| -3s; -3s; -3s; -3s; -2s; 0s |] }

                let! (_, loaded: Instrumental) = saveAndLoad id bass
                let! (_, loadedAgain: Instrumental) = saveAndLoad id loaded
                let! (_, loadedEdited: Instrumental) = saveAndLoad id editedBass

                Expect.equal loaded.Tuning [| -2s; 0s; 0s; 0s; 0s; 0s |] "Tuning is relative to standard bass tuning"
                Expect.equal loadedAgain.Tuning loaded.Tuning "Tuning is only converted once"
                Expect.equal loadedEdited.Tuning editedBass.Tuning "Edited tuning is the same"
            finally
                File.Delete xmlPath
        }

        // Other programs may write a string count for standard arrangements, or one that does not match the tuning
        for routeMask, tuningLength, savedCount, expected in
            [ RouteMask.Lead, 6, 6, None
              RouteMask.Bass, 6, 4, None
              RouteMask.Bass, 6, 6, Some 6
              RouteMask.Bass, 6, 7, None
              RouteMask.Lead, 6, 7, None
              RouteMask.Lead, 7, 7, Some 7
              RouteMask.Lead, 8, 6, Some 8 ] do
            testTask $"{routeMask} with {tuningLength} tuning values and string count {savedCount} is loaded correctly" {
                let inst = { testLead with RouteMask = routeMask; Tuning = Array.zeroCreate tuningLength }
                let addStringCount (json: string) =
                    json.Replace("\"TuningPitch\"", $"\"StringCount\": {savedCount}, \"TuningPitch\"")

                let! (_, loaded: Instrumental) = saveAndLoad addStringCount inst

                Expect.equal loaded.ExtendedStringCount expected "String count is correct"
            }
    ]
