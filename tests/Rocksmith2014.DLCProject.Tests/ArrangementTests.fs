module ArrangementTests

open Expecto
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO

let private createBaseToneName _ _ = "base_tone"

[<Tests>]
let tests =
    testList "Arrangement Tests" [
        test "Instrumental arrangement can be loaded from file" {
            let result = Arrangement.fromFile createBaseToneName "instrumental.xml"

            let arr, metadata = Expect.wantOk result "Arrangement was loaded"

            Expect.isSome metadata "Metadata has a value"

            match arr with
            | Instrumental inst ->
                Expect.equal inst.Name ArrangementName.Lead "Arrangement name is correct"
                Expect.equal inst.Priority ArrangementPriority.Main "Priority is correct"
                Expect.equal inst.BaseTone "Tone_1" "Base tone key is correct"
                Expect.equal inst.TuningPitch 440. "Tuning pitch is correct"
                Expect.isNone inst.ExtendedStringCount "Arrangement is not extended range"
                Expect.equal inst.XmlPath "instrumental.xml" "XML path is correct"
                Expect.notEqual inst.PersistentId Guid.Empty "Persistent ID is not an empty GUID"
            | _ ->
                failwith "Wrong arrangement type"
        }

        test "Vocals arrangement can be loaded from file" {
            let result = Arrangement.fromFile createBaseToneName "jvocals.xml"

            let arr, metadata = Expect.wantOk result "Arrangement was loaded"

            Expect.isNone metadata "Metadata has no value"

            match arr with
            | Vocals v ->
                Expect.isTrue v.Japanese "Japanese vocals were detected from filename"
                Expect.equal v.XmlPath "jvocals.xml" "XML path is correct"
                Expect.notEqual v.PersistentId Guid.Empty "Persistent ID is not an empty GUID"
            | _ ->
                failwith "Wrong arrangement type"
        }

        test "Trying to load EXT vocals arrangements returns correct error" {
            let result = Arrangement.fromFile createBaseToneName "vocals_RS2_EXT.xml"

            let error = Expect.wantError result "Expected arrangement load to fail with error"

            match error with
            | EofExtVocalsFile path ->
                Expect.equal path "vocals_RS2_EXT.xml" "XML path is correct"
            | _ ->
                failwith "Wrong error type"
        }

        test "Showlights arrangement can be loaded from file" {
            let result = Arrangement.fromFile createBaseToneName "showlights.xml"

            let arr, metadata = Expect.wantOk result "Arrangement was loaded"

            Expect.isNone metadata "Metadata has no value"

            match arr with
            | Showlights sl ->
                Expect.equal sl.XmlPath "showlights.xml" "XML path is correct"
            | _ ->
                failwith "Wrong arrangement type"
        }

        for count, isBass in [ 7, false; 8, false; 5, true; 6, true ] do
            test $"Extended range arrangement with {count} strings can be loaded from file" {
                let path = Path.GetTempFileName()

                try
                    let arr = InstrumentalArrangement.Load("instrumental.xml")
                    arr.MetaData.ArrangementProperties.PathLead <- not isBass
                    arr.MetaData.ArrangementProperties.PathBass <- isBass
                    // The chords in the test file use six strings
                    arr.ChordTemplates.Clear()
                    arr.MetaData.Tuning.SetExtendedStringCount(count)
                    arr.MetaData.Tuning.Strings[count - 1] <- 2s
                    if not isBass then
                        // Looks like a bass tuning written by Charter
                        [| -4s; -4s; -4s; -4s; -3s |].CopyTo(arr.MetaData.Tuning.Strings, 0)
                    arr.Save(path)

                    let result = Arrangement.fromFile createBaseToneName path

                    match Expect.wantOk result "Arrangement was loaded" with
                    | Instrumental inst, _ ->
                        Expect.equal inst.ExtendedStringCount (Some count) "String count is correct"
                        Expect.equal (inst.Name = ArrangementName.Bass) isBass "Only a bass is named bass"
                        Expect.sequenceEqual inst.Tuning arr.MetaData.Tuning.Strings "Tuning is unchanged"
                    | _ ->
                        failwith "Wrong arrangement type"
                finally
                    File.Delete(path)
            }

        for count, charterTuning, expected in
            [ 5, [| -5s; -5s; -5s; -5s; -4s; 0s |], [| 0s; 0s; 0s; 0s; 0s; 0s |]
              6, [| -7s; -5s; -5s; -5s; -4s; -4s |], [| -2s; 0s; 0s; 0s; 0s; 0s |] ] do
            test $"Bass tuning written by Charter is converted for {count} strings" {
                let path = Path.GetTempFileName()

                try
                    let arr = InstrumentalArrangement.Load("instrumental.xml")
                    arr.MetaData.ArrangementProperties.PathLead <- false
                    arr.MetaData.ArrangementProperties.PathBass <- true
                    arr.ChordTemplates.Clear()
                    arr.MetaData.Tuning.SetExtendedStringCount(count)
                    charterTuning.CopyTo(arr.MetaData.Tuning.Strings, 0)
                    arr.Save(path)

                    match Arrangement.fromFile createBaseToneName path with
                    | Ok(Instrumental inst, _) ->
                        Expect.sequenceEqual inst.Tuning expected "Tuning is relative to standard bass tuning"
                    | _ ->
                        failwith "Loading failed"
                finally
                    File.Delete(path)
            }

        test "Invalid file returns an error" {
            let result = Arrangement.fromFile createBaseToneName "test.bnk"

            let error = Expect.wantError result "Loading arrangement failed"

            match error with
            | FailedWithException (fileName, ex) ->
                Expect.equal fileName "test.bnk" "Failed filename is correct"
                Expect.isNotEmpty ex.Message "Exception has a message"
            | _ ->
                failwith "Wrong error type"
        }
    ]
