module DotCharterTests

open Common
open Expecto
open Rocksmith2014.Charter
open Rocksmith2014.XML

let private guitar = lazy (loadFixture "dotcharter").Instrumentals[0]
let private bass = lazy (loadFixture "dotcharter").Instrumentals[1]

let private getPhrases (arr: InstrumentalArrangement) =
    arr.PhraseIterations |> Seq.map (fun iteration -> iteration.Time, arr.Phrases[iteration.PhraseId].Name)

[<Tests>]
let tests =
    testList "DotCharter Tests" [
        testCase "Times are rounded" <| fun _ ->
            Expect.equal guitar.Value.Ebeats[3].Time 2501 "Time is correct"

        testCase "Chord names are shown as in DotCharter" <| fun _ ->
            let getNames (project: CharterProject) =
                project.Instrumentals[0].ChordTemplates |> Seq.map (fun template -> template.Name, template.DisplayName)

            Expect.sequenceEqual
                (getNames (loadFixture "dotcharter"))
                [ "Cmin", "Cmin-nop"; "", "" ]
                "Suffix is only in the display name and the name of two notes is removed"
            Expect.sequenceEqual
                (getNames (loadEdited "dotcharter" "\"C5\"" "\"C5-nop\""))
                [ "Cmin", "Cmin-nop"; "", "-nop" ]
                "Suffix of two notes is kept"

        testCase "Hand shapes without a chord are left out" <| fun _ ->
            Expect.hasLength guitar.Value.Levels[0].HandShapes 1 "One hand shape is left"

        testCase "Phrases, sections and other lists are sorted and completed" <| fun _ ->
            let arr = guitar.Value

            Expect.sequenceEqual (getPhrases arr) [ 1000, "COUNT"; 1500, "intro"; 3000, "verse"; 5000, "END" ] "Phrases are correct"
            Expect.sequenceEqual
                (arr.Sections |> Seq.map (fun section -> section.Time, section.Name))
                [ 1500, "intro"; 3000, "verse"; 5000, "noguitar" ]
                "Sections are correct"
            Expect.sequenceEqual (arr.Levels[0].Anchors |> Seq.map (fun anchor -> anchor.Time)) [ 1500; 2501 ] "Anchors are sorted"
            Expect.sequenceEqual (arr.Tones.Changes |> Seq.map (fun tone -> tone.Name)) [ "lead"; "clean" ] "Tones are sorted"
            Expect.equal arr.Tones.BaseToneName "clean" "Base tone is correct"

        testCase "Phrases can be in a list of their own" <| fun _ ->
            Expect.sequenceEqual
                (getPhrases bass.Value)
                [ 1000, "COUNT"; 1500, "riff"; 3500, "outro"; 4000, "END" ]
                "Phrases are correct"

        testCase "Phrases of the own list replace the ones at the same position" <| fun _ ->
            let project =
                loadEdited "dotcharter" "<eventPoints/>" "<eventPoints><eventPoint p=\"1 0/1\" phrase=\"other\"/></eventPoints>"

            Expect.sequenceEqual (getPhrases project.Instrumentals[1]) (getPhrases bass.Value) "Phrases are the same"

        testCase "Difficulty is set for phrases with more levels" <| fun _ ->
            let difficulties = bass.Value.Phrases |> Seq.map (fun phrase -> phrase.Name, phrase.MaxDifficulty) |> Map
            let heroLevels = bass.Value.PhraseIterations[1].HeroLevels

            Expect.equal difficulties["riff"] 1uy "Riff has two levels"
            Expect.equal difficulties["outro"] 0uy "Outro is the same in both levels"
            Expect.sequenceEqual [ heroLevels.Easy; heroLevels.Medium; heroLevels.Hard ] [ 1uy; 1uy; 1uy ] "Score attack levels are correct"

        testCase "Levels without notes don't raise the difficulty of a phrase" <| fun _ ->
            // Splits the second level of the bass, so that the third one has no notes in the riff
            let project =
                loadEdited "dotcharter"
                    "<soundNote p=\"2 0/1\" ep=\"2 0/1\" string=\"0\" fret=\"5\"/>"
                    "</sounds></level><level><sounds>"

            let riff = project.Instrumentals[1].Phrases.Find(fun phrase -> phrase.Name = "riff")
            Expect.equal riff.MaxDifficulty 0uy "Riff has one level"

        testCase "Score attack levels are parts of the highest level" <| fun _ ->
            for maxDifficulty, expected in [ 2, [ 0uy; 1uy; 2uy ]; 11, [ 2uy; 5uy; 11uy ] ] do
                let project =
                    loadEdited "dotcharter" "<phrase name=\"riff\"/>" $"<phrase name=\"riff\" maxDifficulty=\"{maxDifficulty}\"/>"

                let heroLevels = project.Instrumentals[1].PhraseIterations[1].HeroLevels
                Expect.sequenceEqual [ heroLevels.Easy; heroLevels.Medium; heroLevels.Hard ] expected "Levels are correct"

        testCase "Changed note value of the beats is a new time signature" <| fun _ ->
            let codes = guitar.Value.Events |> Seq.map (fun event -> event.Code)

            Expect.sequenceEqual codes [ "TS:4/4"; "TS:4/8" ] "Events are correct"

        testCase "Tuning of a bass with extra strings is compared to a bass" <| fun _ ->
            Expect.sequenceEqual (Seq.take 5 bass.Value.MetaData.Tuning.Strings) [ -2s; 0s; 0s; 0s; 0s ] "Tuning is correct"

            for tuning, expected in
                [ "type=\"B_STANDARD\" strings=\"5\"", [ 0s; 0s; 0s; 0s; -1s ]
                  "type=\"E_STANDARD\" strings=\"5\"", [ 5s; 5s; 5s; 5s; 4s ]
                  "type=\"CUSTOM\" strings=\"6\" tuningValues=\"-5,-5,-5,-5,-4,-4\"", [ 0s; 0s; 0s; 0s; 0s; 0s ] ] do
                let project = loadEdited "dotcharter" "type=\"CUSTOM\" strings=\"5\" tuningValues=\"-7,-5,-5,-5,-4\"" tuning

                Expect.sequenceEqual
                    (Seq.take expected.Length project.Instrumentals[1].MetaData.Tuning.Strings)
                    expected
                    $"Tuning is correct for {tuning}"

        testCase "Stored properties are used" <| fun _ ->
            let project =
                loadEdited "dotcharter"
                    "<dcPhraseIterations>"
                    "<dcArrangementProperties twoFingerPicking=\"1\" pathLead=\"1\"/><dcPhraseIterations>"

            let properties = project.Instrumentals[1].MetaData.ArrangementProperties

            Expect.isTrue properties.TwoFingerPicking "Bass is played with two fingers"
            Expect.isFalse properties.FingerPicking "Other property is not set"
            Expect.isTrue (properties.PathLead && not properties.PathBass) "Path is correct"

        testCase "First tone change is the base tone if no other is set" <| fun _ ->
            let project = loadEdited "dotcharter" "startingTone=\"clean\"" ""

            Expect.equal project.Instrumentals[0].Tones.BaseToneName "lead" "Base tone is correct"

        testCase "Vocals are converted" <| fun _ ->
            let vocals = (loadFixture "dotcharter").Vocals

            Expect.sequenceEqual
                (vocals[0].Vocals |> Seq.map (fun vocal -> vocal.Time, vocal.Length, vocal.Lyric))
                [ 1500, 250, "Two"; 1750, 125, "wor...-"; 2000, 63, "ds+"; 3000, 250, "end+" ]
                "Vocals are correct"

        testCase "Syllable without text is left out and the one before it ends the line" <| fun _ ->
            let project = loadEdited "dotcharter" "text=\"ds\"" "text=\" \""

            Expect.sequenceEqual
                (project.Vocals[0].Vocals |> Seq.map (fun vocal -> vocal.Lyric))
                [ "Two"; "wor...+"; "end+" ]
                "Vocals are correct"

        testCase "Syllable that continues a word can end the line" <| fun _ ->
            let project =
                loadEdited "dotcharter"
                    "text=\"あ\" flag=\"PHRASE_END\"/>"
                    "text=\"a\" flag=\"WORD_PART\" dcPhraseEnd=\"true\"/><vocal p=\"2 0/1\" ep=\"3 0/1\" text=\"b\"/>"

            Expect.sequenceEqual
                (project.Vocals[1].Vocals |> Seq.map (fun vocal -> vocal.Lyric))
                [ "a+"; "b+" ]
                "Vocals are correct"

        testCase "Charts that can't be converted give an error" <| fun _ ->
            expectError "unknown tuning" (fun () -> loadEdited "dotcharter" "tuningValues=\"-7,-5,-5,-5,-4\"" "tuningValues=\"\"")
            expectError "playing in DotCharter only" (fun () ->
                loadEdited "dotcharter" "<dcWriterVersion>" "<dcProvenance>library</dcProvenance><dcWriterVersion>")
            expectError "playing in DotCharter only" (fun () ->
                loadEdited "dotcharter" "<eventPoints/>" "<eventPoints/><dcArrangementProvenance>playOnly</dcArrangementProvenance>")
            expectError "newer version of DotCharter" (fun () ->
                loadEdited "dotcharter" "<chartFormatVersion>3" "<chartFormatVersion>4")
    ]
