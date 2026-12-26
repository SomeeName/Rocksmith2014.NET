module DcprojTests

open Common
open Expecto
open Rocksmith2014.ChartProject
open Rocksmith2014.XML

let private guitar = lazy (loadFixture "guitar-and-bass").Instrumentals[0]
let private bass = lazy (loadFixture "guitar-and-bass").Instrumentals[1]

let private findNote time =
    guitar.Value.Levels[0].Notes.Find(fun note -> note.Time = time)

let private findChord time =
    guitar.Value.Levels[0].Chords.Find(fun chord -> chord.Time = time)

/// Adds a sound between the beats 5 and 6 of the guitar.
let private loadWithSound sound =
    let project = loadEdited "guitar-and-bass" "<soundNote p=\"6 0/1\"" $"{sound}<soundNote p=\"6 0/1\""
    project.Instrumentals[0].Levels[0]

/// Creates a chord with the first chord template, the attributes are added to each of its notes.
let private createChord position chordAttributes noteAttributes =
    let notes =
        [ 1..3 ]
        |> List.map (fun string -> $"<chordNote string=\"{string}\" ep=\"{position}\" {noteAttributes}/>")
        |> String.concat ""

    $"<soundChord p=\"{position}\" templateId=\"0\" {chordAttributes}>{notes}</soundChord>"

let private getPhrases (arr: InstrumentalArrangement) =
    arr.PhraseIterations |> Seq.map (fun iteration -> iteration.Time, arr.Phrases[iteration.PhraseId].Name)

[<Tests>]
let tests =
    testList "Dcproj Tests" [
        testCase "Times are rounded" <| fun _ ->
            Expect.equal guitar.Value.Ebeats[3].Time 2501 "Time is correct"

        testCase "Marks that only .dcproj projects have are converted" <| fun _ ->
            Expect.isTrue (findNote 1500).IsAccent "Staccato is an accent"

            let leftHandTap = findNote 1750
            Expect.isTrue leftHandTap.IsHammerOn "Left hand tap is a hammer-on"
            Expect.equal leftHandTap.Vibrato 80uy "Vibrato strength is correct"
            Expect.equal leftHandTap.LeftHand 2y "Finger is correct"

            Expect.equal (findNote 2250).MaxBend 1.5f "Bend is not rounded"

        testCase "Pick scrape is converted into an ignored slide" <| fun _ ->
            let note = findNote 2000

            Expect.equal note.SlideUnpitchTo 2y "Slide goes down an octave"
            Expect.isTrue (note.IsTap && note.IsTremolo && note.IsIgnore) "Note has the correct techniques"
            Expect.isFalse note.IsPalmMute "Note has no mute"

        testCase "Bends of up to six semitones are kept" <| fun _ ->
            let project = loadEdited "guitar-and-bass" "2 1/2=1.5" "2 1/2=7"

            Expect.equal project.Instrumentals[0].Levels[0].Notes[3].MaxBend 6.0f "Bend is correct"

        testCase "Repeated chords have no chord notes" <| fun _ ->
            let hasChordNotes time = (findChord time).HasChordNotes

            Expect.isTrue (hasChordNotes 2501) "First chord has chord notes"
            Expect.isFalse (hasChordNotes 2750) "Repeated chord has none, even with a sustain"
            Expect.isTrue (hasChordNotes 3000) "Accent on one string is kept"
            Expect.isFalse (hasChordNotes 3500) "Repeated chord outside of a hand shape has none"
            Expect.equal (findChord 2501).ChordNotes[1].LeftHand 3y "Finger is from the chord template"

        testCase "Repeated chord after another note has chord notes" <| fun _ ->
            let project =
                loadEdited "guitar-and-bass"
                    "<soundChord p=\"5 0/1\""
                    "<soundNote p=\"4 1/2\" ep=\"4 1/2\" string=\"0\" fret=\"3\"/><soundChord p=\"5 0/1\""

            Expect.isTrue (Seq.last project.Instrumentals[0].Levels[0].Chords).HasChordNotes "Chord has chord notes"

        testCase "Repeated chord with a mark that a chord box can't show has chord notes" <| fun _ ->
            let chordNote = "<chordNote string=\"1\" ep=\"4 0/1\"/>"
            let chord = "<soundChord p=\"3 1/2\""

            let edits =
                [ for mark in [ "vibrato=\"T\""; "tremolo=\"T\""; "expSus=\"T\""; "mute=\"PALM\"" ] do
                      chordNote, chordNote.Replace("/>", $" {mark}/>")
                  chord, chord + " crazy=\"T\"" ]

            for oldText, newText in edits do
                let project = loadEdited "guitar-and-bass" oldText newText
                Expect.isTrue project.Instrumentals[0].Levels[0].Chords[1].HasChordNotes $"Chord has chord notes for {newText}"

        testCase "First chord of a hand shape and a chord with another shape have chord notes" <| fun _ ->
            let edits =
                [ "<handShape p=\"3 0/1\" ep=\"5 0/1\" templateId=\"0\"/>",
                  "<handShape p=\"3 0/1\" ep=\"3 1/2\" templateId=\"0\"/><handShape p=\"3 1/2\" ep=\"5 0/1\" templateId=\"0\"/>"
                  "<soundChord p=\"3 1/2\" templateId=\"0\"", "<soundChord p=\"3 1/2\" templateId=\"1\"" ]

            for oldText, newText in edits do
                let project = loadEdited "guitar-and-bass" oldText newText
                Expect.isTrue project.Instrumentals[0].Levels[0].Chords[1].HasChordNotes $"Chord has chord notes for {newText}"

        testCase "Hidden chord notes stay hidden" <| fun _ ->
            let project = loadEdited "guitar-and-bass" "<soundChord p=\"3 0/1\"" "<soundChord p=\"3 0/1\" forceNoNotes=\"T\""

            Expect.isFalse project.Instrumentals[0].Levels[0].Chords[0].HasChordNotes "Chord has no chord notes"

        testCase "Strong vibrato and pick direction are kept" <| fun _ ->
            let project =
                loadEdited "guitar-and-bass" "vibrato=\"T\"" "vibrato=\"T\" vibratoStrength=\"120\" pickDirection=\"UP\""

            let note = project.Instrumentals[0].Levels[0].Notes[1]
            Expect.equal note.Vibrato 120uy "Vibrato strength is correct"
            Expect.isTrue (note.Mask.HasFlag NoteMask.PickDirection) "Note is picked upwards"

        testCase "Repeated chord after a chord slide has chord notes" <| fun _ ->
            let project =
                loadEdited "guitar-and-bass"
                    "<chordNote string=\"1\" ep=\"3 0/1\"/>"
                    "<chordNote string=\"1\" ep=\"3 0/1\" slideTo=\"5\"/>"

            Expect.isTrue project.Instrumentals[0].Levels[0].Chords[1].HasChordNotes "Chord has chord notes"

        testCase "Repeated chord after a long pause has chord notes" <| fun _ ->
            // A beat has 500 ms
            for position, hasChordNotes in [ "40 0/1", false; "41 0/1", true ] do
                let level = loadWithSound (createChord "20 0/1" "" "" + createChord position "" "")
                Expect.equal (Seq.last level.Chords).HasChordNotes hasChordNotes $"Chord at {position} is correct"

        testCase "Muted chord with chord notes has the mute too" <| fun _ ->
            let getChord mute =
                (loadWithSound (createChord "5 1/2" "crazy=\"T\"" $"mute=\"{mute}\"")).Chords |> Seq.last

            Expect.isTrue (getChord "FULL").HasChordNotes "Chord has chord notes"
            Expect.isTrue (getChord "FULL").IsFretHandMute "Chord has a full mute"
            Expect.isTrue (getChord "PALM").IsPalmMute "Chord has a palm mute"

        testCase "Pick scrape of a chord is converted into ignored slides" <| fun _ ->
            let chord = (loadWithSound (createChord "5 1/2" "" "pickScrape=\"T\"")).Chords |> Seq.last

            Expect.isTrue chord.IsIgnore "Chord is ignored"
            Expect.sequenceEqual
                (chord.ChordNotes |> Seq.map (fun note -> note.SlideUnpitchTo))
                [ 15y; 17y; 17y ]
                "Slides go up an octave"

        testCase "Accent of a split chord is kept" <| fun _ ->
            let project = loadEdited "guitar-and-bass" "<soundChord p=\"7 0/1\"" "<soundChord p=\"7 0/1\" accent=\"T\""
            let notes = project.Instrumentals[0].Levels[0].Notes.FindAll(fun note -> note.Time = 4500)

            Expect.isTrue (notes.TrueForAll(fun note -> note.IsAccent)) "Notes have an accent"

        testCase "Chord after a linked note is split" <| fun _ ->
            Expect.isNull (findChord 4500) "There is no chord"
            Expect.hasLength (guitar.Value.Levels[0].Notes.FindAll(fun note -> note.Time = 4500)) 2 "There are two notes"

        testCase "Chord names are shown as in the chart editor" <| fun _ ->
            let getNames (project: ChartProject) =
                project.Instrumentals[0].ChordTemplates |> Seq.map (fun template -> template.Name, template.DisplayName)

            Expect.sequenceEqual
                (getNames (loadFixture "guitar-and-bass"))
                [ "Cmin", "Cmin-nop"; "", "" ]
                "Suffix is only in the display name and the name of two notes is removed"
            Expect.sequenceEqual
                (getNames (loadEdited "guitar-and-bass" "\"C5\"" "\"C5-nop\""))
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
                loadEdited "guitar-and-bass" "<eventPoints/>" "<eventPoints><eventPoint p=\"1 0/1\" phrase=\"other\"/></eventPoints>"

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
                loadEdited "guitar-and-bass"
                    "<soundNote p=\"2 0/1\" ep=\"2 0/1\" string=\"0\" fret=\"5\"/>"
                    "</sounds></level><level><sounds>"

            let riff = project.Instrumentals[1].Phrases.Find(fun phrase -> phrase.Name = "riff")
            Expect.equal riff.MaxDifficulty 0uy "Riff has one level"

        testCase "Score attack levels are parts of the highest level" <| fun _ ->
            for maxDifficulty, expected in [ 2, [ 0uy; 1uy; 2uy ]; 11, [ 2uy; 5uy; 11uy ] ] do
                let project =
                    loadEdited "guitar-and-bass" "<phrase name=\"riff\"/>" $"<phrase name=\"riff\" maxDifficulty=\"{maxDifficulty}\"/>"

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
                let project = loadEdited "guitar-and-bass" "type=\"CUSTOM\" strings=\"5\" tuningValues=\"-7,-5,-5,-5,-4\"" tuning

                Expect.sequenceEqual
                    (Seq.take expected.Length project.Instrumentals[1].MetaData.Tuning.Strings)
                    expected
                    $"Tuning is correct for {tuning}"

        testCase "Stored properties are used" <| fun _ ->
            let project =
                loadEdited "guitar-and-bass"
                    "<dcPhraseIterations>"
                    "<dcArrangementProperties twoFingerPicking=\"1\" pathLead=\"1\"/><dcPhraseIterations>"

            let properties = project.Instrumentals[1].MetaData.ArrangementProperties

            Expect.isTrue properties.TwoFingerPicking "Bass is played with two fingers"
            Expect.isFalse properties.FingerPicking "Other property is not set"
            Expect.isTrue (properties.PathLead && not properties.PathBass) "Path is correct"

        testCase "Tones are found by the name of the tone too" <| fun _ ->
            for tone in [ "tone=\"Clean Tone\""; "tone=\"CLEAN\""; "toneName=\"Clean Tone\"" ] do
                let project = loadEdited "guitar-and-bass" "tone=\"clean\"" tone

                Expect.equal project.Instrumentals[0].Tones.Changes[1].Name "clean" "Key of the tone is used"

        testCase "First tone change is the base tone if no other is set" <| fun _ ->
            let project = loadEdited "guitar-and-bass" "startingTone=\"clean\"" ""

            Expect.equal project.Instrumentals[0].Tones.BaseToneName "lead" "Base tone is correct"

        testCase "Vocals are converted" <| fun _ ->
            let vocals = (loadFixture "guitar-and-bass").Vocals

            Expect.sequenceEqual
                (vocals[0].Vocals |> Seq.map (fun vocal -> vocal.Time, vocal.Length, vocal.Lyric))
                [ 1500, 250, "Two"; 1750, 125, "wor...-"; 2000, 63, "ds+"; 3000, 250, "end+" ]
                "Vocals are correct"

        testCase "Syllable without text is left out and the one before it ends the line" <| fun _ ->
            let project = loadEdited "guitar-and-bass" "text=\"ds\"" "text=\" \""

            Expect.sequenceEqual
                (project.Vocals[0].Vocals |> Seq.map (fun vocal -> vocal.Lyric))
                [ "Two"; "wor...+"; "end+" ]
                "Vocals are correct"

        testCase "Syllable that continues a word can end the line" <| fun _ ->
            let project =
                loadEdited "guitar-and-bass"
                    "text=\"あ\" flag=\"PHRASE_END\"/>"
                    "text=\"a\" flag=\"WORD_PART\" dcPhraseEnd=\"true\"/><vocal p=\"2 0/1\" ep=\"3 0/1\" text=\"b\"/>"

            Expect.sequenceEqual
                (project.Vocals[1].Vocals |> Seq.map (fun vocal -> vocal.Lyric))
                [ "a+"; "b+" ]
                "Vocals are correct"

        testCase "Ignored arrangement that can't be converted does not stop the import" <| fun _ ->
            let project =
                loadEdited
                    "guitar-and-bass"
                    "<arrangement type=\"Bass\" subtype=\"MAIN\">
      <tuning type=\"CUSTOM\" strings=\"5\" tuningValues=\"-7,-5,-5,-5,-4\"/>"
                    "<arrangement type=\"Bass\" subtype=\"MAIN\" ignore=\"true\">
      <tuning type=\"CUSTOM\" strings=\"5\"/>"

            Expect.sequenceEqual
                (project.Instrumentals |> List.map (fun arr -> arr.MetaData.Arrangement))
                [ "Lead" ]
                "The other arrangement is read"

        testCase "Charts that can't be converted give an error" <| fun _ ->
            expectError "slide into a note at position 1 0/1" (fun () -> loadEdited "guitar-and-bass" "staccato=\"T\"" "slideIn=\"below\"")
            expectError "unknown tuning" (fun () -> loadEdited "guitar-and-bass" "tuningValues=\"-7,-5,-5,-5,-4\"" "tuningValues=\"\"")
            expectError "playing in the chart editor only" (fun () ->
                loadEdited "guitar-and-bass" "<dcWriterVersion>" "<dcProvenance>library</dcProvenance><dcWriterVersion>")
            expectError "playing in the chart editor only" (fun () ->
                loadEdited "guitar-and-bass" "<eventPoints/>" "<eventPoints/><dcArrangementProvenance>playOnly</dcArrangementProvenance>")
            expectError "newer version of the chart editor" (fun () ->
                loadEdited "guitar-and-bass" "<chartFormatVersion>3" "<chartFormatVersion>4")
    ]
