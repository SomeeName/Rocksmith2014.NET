module UtilsTests

open Expecto
open DLCBuilder
open Rocksmith2014.DLCProject
open Rocksmith2014.XML.Processing

[<Tests>]
let tests =
    testList "Utility Function Tests" [
        testCase "Preview audio file path is created correctly" <| fun _ ->
            let previewPath = Utils.previewPathFromMainAudio "C:\Test\audio.wem"

            Expect.equal previewPath "C:\Test\audio_preview.wem" "Preview path is correct"

        testCase "Tone descriptors can be added to a tone" <| fun _ ->
            let originalTone = { testTone with Key = "tone_dist"; Name = "tone_dist" }

            let updatedTone = Utils.addDescriptors originalTone

            Expect.hasLength updatedTone.ToneDescriptors 1 "One descriptor was added"
            Expect.stringContains updatedTone.ToneDescriptors.[0] "DISTORTION" "Description contains correct word"

        testCase "removeAndShift returns correct array" <| fun _ ->
            let initial = [| Some 1; Some 2; Some 3 |]

            let updated = Utils.removeAndShift 0 initial

            Expect.equal updated [| Some 2; Some 3; None |] "Updated array is correct after one remove"

            let updated = Utils.removeAndShift 1 updated

            Expect.equal updated [| Some 2; None; None |] "Updated array is correct after two removes"

        testCase "removeSelected returns correct list and index" <| fun _ ->
            let initial = [ 1; 2; 3 ]

            let updated, index = Utils.removeSelected initial 0

            Expect.equal updated [ 2; 3 ] "Updated list is correct after one remove"
            Expect.equal index 0 "Updated index is correct after one remove"

            let updated, index = Utils.removeSelected updated 1

            Expect.equal updated [ 2 ] "Updated list is correct after two removes"
            Expect.equal index 0 "Updated index is correct after two remove"

            let updated, index = Utils.removeSelected updated 0

            Expect.equal updated [ ] "Updated list is correct after three removes"
            Expect.equal index -1 "Updated index is correct three two remove"

        testCase "Selected arrangement can only be moved inside its group" <| fun _ ->
            let lead = Instrumental testLead
            let bonus = Instrumental { testLead with Priority = ArrangementPriority.Bonus }
            let extended = Instrumental { testLead with ExtendedStringCount = Some 7 }
            let initial = [ lead; bonus; extended; Vocals testVocals ]

            Expect.equal (Utils.moveSelectedArrangement Down 0 initial) ([ bonus; lead; extended; Vocals testVocals ], 1) "Moved down"
            Expect.equal (Utils.moveSelectedArrangement Up 1 initial) ([ bonus; lead; extended; Vocals testVocals ], 0) "Moved up"

            for direction, index in [ Up, 0; Down, 1; Up, 2; Down, 2; Up, 3; Down, 3; Down, -1 ] do
                Expect.equal (Utils.moveSelectedArrangement direction index initial) (initial, index) $"%A{direction} from index %i{index} does nothing"

        testCase "Extended range arrangements are sorted after the standard ones" <| fun _ ->
            let bass = Instrumental { testLead with RouteMask = RouteMask.Bass }
            let extended = Instrumental { testLead with ExtendedStringCount = Some 7 }

            let sorted = [ Vocals testVocals; extended; bass ] |> List.sortBy Arrangement.sorter

            Expect.equal sorted [ bass; extended; Vocals testVocals ] "Correct order"

        testCase "Low tuning warning is only shown for four string bass" <| fun _ ->
            let warning = GeneralIssue LowBassTuningWithoutWorkaround
            let bass = { testLead with RouteMask = RouteMask.Bass; Tuning = Array.replicate 6 -5s }
            let fiveString = { bass with ExtendedStringCount = Some 5 }

            Expect.contains (Utils.checkArrangement (Instrumental bass)) warning "Four string bass has the warning"
            Expect.isFalse (Utils.checkArrangement (Instrumental fiveString) |> List.contains warning) "Five string bass does not"
    ]
