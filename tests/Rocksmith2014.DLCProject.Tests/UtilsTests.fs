module UtilsTests

open Expecto
open Rocksmith2014.DLCProject

[<Tests>]
let utilsTests =
    testList "Utils Tests" [
        test "Correct tuning name is returned for standard tuning" {
            let eStandard = [| 0s; 0s; 0s;  0s; 0s; 0s |]

            let name = Utils.getTuningName eStandard
            let expected = Utils.TranslatableTuning("Standard", [| box "E" |])

            Expect.equal name expected "Incorrect tuning name"
        }

        test "Correct tuning name is returned for DADGAD" {
            let dadgad = [| -2s; 0s; 0s; 0s; -2s; -2s |]

            let name = Utils.getTuningName dadgad
            let expected = Utils.CustomTuning("DADGAD")

            Expect.equal name expected "Incorrect tuning name"
        }

        test "Correct tuning name is returned for custom tuning" {
            let custom = [| -1s; 1s; -12s; 0s; 2s; -13s |]

            let name = Utils.getTuningName custom
            let expected = Utils.CustomTuning("EbBbDGDbEb")

            Expect.equal name expected "Incorrect tuning name"
        }

        for tuning, expected in
            [ [| 0s; 0s; 0s; 0s; 0s; 0s; 0s |], Utils.TranslatableTuning("Standard", [| "B" |])
              [| -2s; 0s; 0s; 0s; 0s; 0s; 0s |], Utils.TranslatableTuning("Drop", [| ""; "A" |])
              [| -2s; 0s; 0s; 0s; 0s; -2s; 0s |], Utils.CustomTuning("AEADGAE")
              [| -2s; 0s; 0s; 0s; 0s; 0s; -2s |], Utils.CustomTuning("AEADGBD")
              [| 0s; 0s; 0s; 0s; 0s; 0s; 0s; 0s |], Utils.TranslatableTuning("Standard", [| "F#" |])
              [| -3s; -1s; -1s; -1s; -1s; -1s; -1s; -1s |], Utils.TranslatableTuning("Drop", [| "F "; "Eb" |]) ] do
            test $"Correct tuning name is returned for guitar tuning %A{tuning}" {
                Expect.equal (Utils.getExtendedGuitarTuningName tuning) expected "Incorrect tuning name"
            }

        // The tunings with values of -4 or lower are written by Charter
        for tuning, expected in
            [ [| 0s; 0s; 0s; 0s; 0s |], Utils.TranslatableTuning("Standard", [| "B" |])
              [| -5s; -5s; -5s; -5s; -4s |], Utils.TranslatableTuning("Standard", [| "B" |])
              [| 0s; 0s; 0s; 0s; 0s; 0s |], Utils.TranslatableTuning("Standard", [| "B" |])
              [| -5s; -5s; -5s; -5s; -4s; -4s |], Utils.TranslatableTuning("Standard", [| "B" |])
              [| -6s; -6s; -6s; -6s; -5s |], Utils.TranslatableTuning("Standard", [| "Bb" |])
              [| -7s; -5s; -5s; -5s; -4s; -4s |], Utils.TranslatableTuning("Drop", [| ""; "A" |])
              [| 0s; 0s; 0s; 0s; 1s |], Utils.CustomTuning("BEADAb") ] do
            test $"Correct tuning name is returned for bass tuning %A{tuning}" {
                Expect.equal (Utils.getExtendedBassTuningName tuning) expected "Incorrect tuning name"
            }
    ]
