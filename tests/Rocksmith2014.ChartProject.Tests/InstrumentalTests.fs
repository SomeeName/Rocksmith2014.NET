module InstrumentalTests

open Common
open Expecto
open Rocksmith2014.XML

let private loadGuitar () = (loadFixture "guitar6").Instrumentals |> List.exactlyOne

let private getBendValues (note: Note) =
    note.BendValues |> Seq.map (fun bend -> bend.Time, bend.Step) |> List.ofSeq

let private chordNoteCounts (level: Level) =
    level.Chords |> Seq.map (fun chord -> if chord.HasChordNotes then chord.ChordNotes.Count else 0) |> List.ofSeq

[<Tests>]
let tests =
    testList "Instrumental Arrangement Tests" [
        testCase "Metadata is read" <| fun _ ->
            let metadata = loadGuitar().MetaData

            Expect.equal metadata.Title "Test Title" "Title is correct"
            Expect.equal metadata.ArtistName "Test Artist" "Artist name is correct"
            Expect.equal metadata.ArtistNameSort "Artist, Test" "Artist sort name is correct"
            Expect.equal metadata.AlbumName "Test Album" "Album name is correct"
            Expect.equal metadata.AlbumYear 2020 "Year is correct"
            Expect.equal metadata.Arrangement "Lead" "Arrangement type is correct"
            Expect.equal metadata.Capo 2y "Capo is correct"
            Expect.equal metadata.CentOffset -12.5f "Cent offset is correct"
            Expect.equal metadata.SongLength 6500 "Song length is the time of the last beat"
            Expect.equal metadata.AverageTempo 120f "Average tempo is correct"

        testCase "Arrangement properties are set" <| fun _ ->
            let properties = loadGuitar().MetaData.ArrangementProperties

            Expect.isTrue properties.Represent "Is a main arrangement"
            Expect.isTrue properties.PathLead "Is on the lead path"
            Expect.isFalse properties.StandardTuning "Is not in standard tuning"
            Expect.isFalse properties.PowerChords "Two frets apart is not a power chord in drop D"
            Expect.isTrue properties.OpenChords "Has a chord with an open string"
            Expect.isTrue properties.UnpitchedSlides "Has an unpitched slide"
            Expect.isTrue properties.FretHandMutes "Has fret hand mutes"
            Expect.isFalse properties.Tremolo "Has no tremolo"

        testCase "Beats get measure numbers" <| fun _ ->
            let beats = loadGuitar().Ebeats

            Expect.equal beats.Count 12 "All beats are there"
            Expect.equal beats[5].Time 3500 "Time is cut to whole milliseconds"
            Expect.sequenceEqual
                (beats |> Seq.map (fun beat -> beat.Measure))
                [ 1s; -1s; -1s; -1s; 2s; -1s; -1s; -1s; 3s; -1s; -1s; 4s ]
                "Measures are correct"

        testCase "Sections are numbered by name" <| fun _ ->
            let sections = loadGuitar().Sections |> Seq.map (fun s -> s.Name, s.Number, s.Time)

            Expect.sequenceEqual
                sections
                [ "verse", 1s, 3000; "chorus", 1s, 4000; "verse", 2s, 4500; "noguitar", 1s, 5000 ]
                "Sections are correct"

        testCase "Missing COUNT and END phrases are added" <| fun _ ->
            let arr = loadGuitar ()

            let iterations =
                arr.PhraseIterations
                |> Seq.map (fun iteration -> arr.Phrases[iteration.PhraseId].Name, iteration.Time)

            Expect.sequenceEqual
                iterations
                [ "COUNT", 1000; "verse", 3000; "chorus", 4000; "END", 6500 ]
                "END is one measure after the start of the last section, which has no guitar"

            let getPhrase name = arr.Phrases.Find(fun phrase -> phrase.Name = name)
            Expect.isTrue (getPhrase "chorus").IsSolo "Solo is read"
            Expect.equal (getPhrase "verse").MaxDifficulty 1uy "Maximum difficulty is read"

        testCase "END phrase is at the last beat if the song does not end without guitar" <| fun _ ->
            let arr = (loadFixture "guitar7").Instrumentals.Head

            Expect.equal (Seq.last arr.PhraseIterations).Time 6500 "Time is correct"

        testCase "Events are written with the time signatures" <| fun _ ->
            let events = loadGuitar().Events |> Seq.map (fun event -> event.Code, event.Time)

            Expect.sequenceEqual events [ "TS:4/4", 1000; "e1", 4000; "B0", 4000; "TS:3/4", 5000 ] "Events are correct"

        testCase "Game names of sections and events are accepted" <| fun _ ->
            let arr = (loadEdited "guitar6" "section=\"CHORUS\"" "section=\"chorus\"").Instrumentals.Head
            Expect.equal arr.Sections[1].Name "chorus" "Section is correct"

            let arr = (loadEdited "guitar6" "CROWD_HAPPY,HIGH_PITCH_TICK" "e1,TS:4/4").Instrumentals.Head
            Expect.sequenceEqual
                (arr.Events |> Seq.map (fun event -> event.Code))
                [ "TS:4/4"; "e1"; "TS:3/4" ]
                "Time signature is not there twice"

        testCase "Tones are read, the base tone is the first one" <| fun _ ->
            let tones = loadGuitar().Tones

            Expect.equal tones.BaseToneName "clean" "Base tone is correct"
            Expect.sequenceEqual tones.Names [ "clean"; "lead"; null; null ] "Names are correct"
            Expect.sequenceEqual
                (tones.Changes |> Seq.map (fun change -> change.Name, change.Time, change.Id))
                [ "lead", 3500, 1uy; "clean", 4500, 0uy ]
                "Changes are correct"

        testCase "Techniques of single notes are read" <| fun _ ->
            let notes = loadGuitar().Levels[1].Notes

            Expect.equal notes[0].Time 3000 "Time is correct"
            Expect.equal notes[0].Sustain 250 "Sustain is correct"
            Expect.equal notes[0].String 5y "String is correct"
            Expect.equal notes[0].Fret 7y "Fret is correct"
            Expect.equal notes[0].Mask (NoteMask.Accent ||| NoteMask.HammerOn) "Mask of first note is correct"
            Expect.equal notes[0].MaxBend 1f "Maximum bend is a whole number"
            Expect.sequenceEqual (getBendValues notes[0]) [ 3125, 1.5f; 3250, 0f ] "Bend values are correct"

            Expect.equal notes[1].Mask NoteMask.LinkNext "Mask of second note is correct"
            Expect.equal notes[1].Time 3750 "Time in a beat with a fraction is correct"
            Expect.equal notes[1].SlideTo 7y "Slide is correct"
            Expect.equal notes[1].SlideUnpitchTo -1y "There is no unpitched slide"

            Expect.equal notes[2].Time (notes[1].Time + notes[1].Sustain) "Linked note starts where the previous one ends"
            Expect.equal notes[2].SlideUnpitchTo 12y "Unpitched slide is correct"
            Expect.isTrue notes[2].IsVibrato "Has vibrato"

            Expect.equal
                notes[3].Mask
                (NoteMask.PalmMute ||| NoteMask.PinchHarmonic ||| NoteMask.Ignore)
                "A note above the 22nd fret is ignored"
            Expect.isTrue notes[3].IsTap "Is tapped"

        testCase "A bend that stays at zero is left out" <| fun _ ->
            let project = loadEdited "guitar6" "4 1/4=1.5" "4 1/4=0.00"
            let note = project.Instrumentals.Head.Levels[1].Notes[0]

            Expect.isFalse note.IsBend "There are no bend values"

        testCase "Bends are limited to three semitones" <| fun _ ->
            let project = loadEdited "guitar6" "4 1/4=1.5" "4 1/4=4"
            let note = project.Instrumentals.Head.Levels[1].Notes[0]

            Expect.equal note.MaxBend 3f "Maximum bend is correct"
            Expect.sequenceEqual (getBendValues note) [ 3125, 3f; 3250, 0f ] "Bend values are correct"

        testCase "Only the first chord in a hand shape and chords with techniques have chord notes" <| fun _ ->
            let level = loadGuitar().Levels[1]

            Expect.equal (chordNoteCounts level) [ 2; 0; 0; 2 ] "Chord notes are correct"
            Expect.equal level.Chords[1].Mask ChordMask.Accent "Accent is read"
            Expect.equal level.Chords[2].Mask ChordMask.FretHandMute "Muted chord has the mute"
            Expect.equal level.Chords[3].Mask ChordMask.LinkNext "Link next is set for the chord"
            Expect.sequenceEqual
                (level.Chords[3].ChordNotes |> Seq.map (fun note -> note.Fret, note.Sustain, note.IsLinkNext))
                [ 2y, 125, true; 4y, 62, false ]
                "Chord notes are correct"

        testCase "Showing chord notes can be forced" <| fun _ ->
            let repeatedChord = "p=\"6 1/2\" templateId=\"0\""
            let getCounts (project: Rocksmith2014.ChartProject.ChartProject) =
                chordNoteCounts project.Instrumentals.Head.Levels[1]

            Expect.equal
                (getCounts (loadEdited "guitar6" repeatedChord $"{repeatedChord} forceNotes=\"T\""))
                [ 2; 2; 0; 2 ]
                "Repeated chord has chord notes"

            Expect.equal
                (getCounts (loadEdited "guitar6" "p=\"7 0/1\" templateId" "p=\"7 0/1\" forceNoNotes=\"T\" templateId"))
                [ 2; 0; 0; 0 ]
                "Chord with sustain has no chord notes"

        testCase "Chord notes of repeated chords depend on the hand shape and on mutes" <| fun _ ->
            let getCounts oldText newText =
                chordNoteCounts (loadEdited "guitar6" oldText newText).Instrumentals.Head.Levels[1]

            Expect.equal
                (getCounts "handShape p=\"6 1/4\"" "handShape p=\"6 3/8\"")
                [ 2; 2; 0; 2 ]
                "The first chord in the hand shape is shown, even if the same chord was played before it"

            Expect.equal
                (getCounts "ep=\"6 1/2\"/>" "ep=\"6 1/2\" mute=\"PALM\"/>")
                [ 2; 0; 0; 2 ]
                "A repeated chord with only palm mutes has no chord notes"

            Expect.equal
                (getCounts "string=\"0\" ep=\"6 1/2\"/>" "string=\"0\" ep=\"6 1/2\" mute=\"PALM\"/>")
                [ 2; 2; 0; 2 ]
                "A repeated chord with one palm muted string has chord notes"

            Expect.equal
                (getCounts "ep=\"6 1/4\"/>" "ep=\"6 1/4\" mute=\"FULL\"/>")
                [ 0; 2; 0; 2 ]
                "A chord after the same chord fully muted is not a repeat"

        testCase "Split chord is converted into notes" <| fun _ ->
            let notes = loadGuitar().Levels[1].Notes |> Seq.filter (fun note -> note.Time = 4750)

            Expect.sequenceEqual
                (notes |> Seq.map (fun note -> note.String, note.Fret))
                [ 1y, 3y; 2y, 2y; 3y, 0y ]
                "Notes are correct"

        testCase "Chord after a linked note is converted into notes" <| fun _ ->
            let getAccents chordAttributes =
                let project =
                    loadEdited
                        "guitar6"
                        "<soundChord p=\"6 1/4\""
                        ("<soundNote p=\"6 1/8\" ep=\"6 1/4\" string=\"0\" fret=\"3\" linkNext=\"T\"/>"
                         + $"<soundChord p=\"6 1/4\" {chordAttributes}")

                let level = project.Instrumentals[0].Levels[1]
                let chordTime = 4125

                Expect.isFalse (level.Chords.Exists(fun chord -> chord.Time = chordTime)) "There is no chord"
                level.Notes.FindAll(fun note -> note.Time = chordTime) |> Seq.map _.IsAccent |> List.ofSeq

            Expect.equal (getAccents "") [ false; false ] "There are two notes"
            Expect.equal (getAccents "accent=\"T\" forceNoNotes=\"T\"") [ true; true ] "Accent is kept"
            Expect.equal (getAccents "splitIntoNotes=\"T\" forceNoNotes=\"T\"") [] "Chord that was already split is not changed"

        testCase "Chord templates are read" <| fun _ ->
            let templates = loadGuitar().ChordTemplates

            Expect.equal templates[0].Name "E5" "Name is correct"
            Expect.sequenceEqual templates[0].Frets [ 2y; 4y; -1y; -1y; -1y; -1y ] "Frets are correct"
            Expect.sequenceEqual templates[0].Fingers [ 1y; 3y; -1y; -1y; -1y; -1y ] "Fingers are correct"
            Expect.equal templates[1].Name "CMaj7" "Name is changed to the notation Charter exports"
            Expect.equal templates[1].DisplayName "Cmaj7-arp" "Forced arpeggio is in the display name"

            let project = loadEdited "guitar6" "arpeggio=\"T\" forceRS=\"T\"" "arpeggio=\"T\""
            Expect.equal project.Instrumentals.Head.ChordTemplates[1].DisplayName "Cmaj7" "Other arpeggios are not"

        testCase "Anchors and hand shapes are read" <| fun _ ->
            let arr = loadGuitar ()
            let level = arr.Levels[1]

            Expect.equal arr.Levels.Count 2 "Both levels are read"
            Expect.equal arr.Levels[0].Notes.Count 0 "First level is empty"
            Expect.sequenceEqual level.Anchors [ Anchor(3y, 3000, 4y); Anchor(5y, 4250, 6y) ] "Anchors are correct"
            Expect.sequenceEqual
                (level.HandShapes |> Seq.map (fun shape -> shape.ChordId, shape.StartTime, shape.EndTime))
                [ 0s, 4125, 4625 ]
                "Hand shapes are correct"
    ]
