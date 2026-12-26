module TuningTests

open System.IO
open Common
open Expecto
open Rocksmith2014.Charter
open Rocksmith2014.XML

let private saveAndLoad (arr: InstrumentalArrangement) =
    let path = Path.GetTempFileName()

    try
        arr.Save path
        InstrumentalArrangement.Load path
    finally
        File.Delete path

[<Tests>]
let tests =
    testList "Tuning Tests" [
        for name, extendedStringCount, tuning in
            [ "guitar6", 0, [ -2s; 0s; 0s; 0s; 0s; 0s ]
              "guitar7", 7, [ 0s; -2s; 0s; 0s; 0s; 0s; 0s ]
              "guitar8", 8, [ -4s; -2s; -2s; -2s; -2s; -2s; -2s; -2s ]
              // The value of the last string is repeated
              "bass4", 0, [ -2s; 0s; 0s; 1s; 1s; 1s ]
              // Same values as in the files that Charter exports
              "bass5", 5, [ -7s; -5s; -5s; -5s; -4s; -4s ] ] do
            testCase $"Tuning of {name} is the same after saving" <| fun _ ->
                let arr = (loadFixture name).Instrumentals.Head |> saveAndLoad

                Expect.equal arr.MetaData.Tuning.ExtendedStringCount extendedStringCount "String count is correct"
                Expect.sequenceEqual arr.MetaData.Tuning.Strings tuning "Tuning is correct"

        for tuningName, tuning in
            [ "D_FLAT_STANDARD", Array.create 6 -3s
              "C_SHARP_STANDARD", Array.create 6 -3s
              "D_DROP_C", [| -4s; -2s; -2s; -2s; -2s; -2s |]
              "DADGAD", [| -2s; 0s; 0s; 0s; -2s; -2s |] ] do
            testCase $"Named tuning {tuningName} is known" <| fun _ ->
                let arr = (loadEdited "guitar6" "E_DROP_D" tuningName).Instrumentals.Head

                Expect.sequenceEqual arr.MetaData.Tuning.Strings tuning "Tuning is correct"

        testCase "Notes and chords on the extra strings are read" <| fun _ ->
            let arr = (loadFixture "guitar7").Instrumentals.Head

            Expect.sequenceEqual (arr.Levels[0].Notes |> Seq.map (fun note -> note.String)) [ 0y; 6y ] "Strings are correct"
            Expect.sequenceEqual
                arr.ChordTemplates[0].Frets
                [ 1y; 3y; -1y; -1y; -1y; -1y; -1y ]
                "Chord template has seven strings"

        testCase "Bass techniques are read" <| fun _ ->
            let arr = (loadFixture "bass4").Instrumentals.Head
            let properties = arr.MetaData.ArrangementProperties

            Expect.isTrue properties.PathBass "Is on the bass path"
            Expect.isTrue properties.BassPick "Is played with a pick"
            Expect.isTrue properties.SlapPop "Has slap and pop"
            Expect.isTrue arr.Levels[0].Notes[0].IsSlap "First note is slapped"
            Expect.isTrue arr.Levels[0].Notes[1].IsPluck "Second note is popped"

        testCase "Too many strings give an error" <| fun _ ->
            Expect.throwsT<CharterProjectException>
                (fun () -> loadEdited "guitar7" "strings=\"7\"" "strings=\"9\"" |> ignore)
                "Nine string guitar is not supported"

            Expect.throwsT<CharterProjectException>
                (fun () -> loadEdited "bass5" "strings=\"5\"" "strings=\"7\"" |> ignore)
                "Seven string bass is not supported"

        testCase "Chord on a string that does not exist gives an error" <| fun _ ->
            Expect.throwsT<CharterProjectException>
                (fun () -> loadEdited "guitar7" "frets=\"0=1,1=3\"" "frets=\"0=1,7=3\"" |> ignore)
                "Eighth string is not there"
    ]
