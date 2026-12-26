module Rocksmith2014.DD.Tests.GeneratorTests

open Expecto
open Rocksmith2014.DD
open Rocksmith2014.XML

let config =
    { PhraseSearchThreshold = Some 85
      LevelCountGeneration = LevelCountGeneration.Simple }

let arrangement (levels: Level seq) (chordTemplates: ChordTemplate seq) =
    let phrases = ResizeArray(seq {
        Phrase("COUNT", 0uy, PhraseMask.None)
        Phrase("riff", 0uy, PhraseMask.None)
        Phrase("END", 0uy, PhraseMask.None) })

    let iterations = ResizeArray(seq {
        PhraseIteration(0, 0)
        PhraseIteration(5000, 1)
        PhraseIteration(9000, 2) })

    let metadata = MetaData(SongLength = 10_000)

    InstrumentalArrangement(
        Levels = ResizeArray(levels),
        ChordTemplates = ResizeArray(chordTemplates),
        Phrases = phrases,
        PhraseIterations = iterations,
        MetaData = metadata
    )

[<Tests>]
let ddGeneratorTests =
    testList "DD Generator Tests" [
        testCase "Creates difficulty levels" <| fun _ ->
            let notes = ResizeArray(seq { Note(Time = 5000) })
            let level = Level(0y, Notes = notes)

            let arr =
                arrangement [ level ] []
                |> Generator.generateForArrangement config

            Expect.equal arr.Phrases[1].Name "p0" "Phrase was renamed"
            Expect.isGreaterThan arr.Levels.Count 1 "Levels were generated"

        testCase "Chord is replaced with note in low level" <| fun _ ->
            let cn = ResizeArray(seq {
                Note(String = 0y, Fret = 3y, Time = 5000, Sustain = 800)
                Note(String = 1y, Fret = 5y, Time = 5000, Sustain = 800)
                Note(String = 2y, Fret = 5y, Time = 5000, Sustain = 800)
            })
            let chords = ResizeArray(seq { Chord(Time = 5000, ChordNotes = cn) })
            let handshapes = ResizeArray(seq { HandShape(0s, 5000, 800) })
            let level = Level(0y, Chords = chords, HandShapes = handshapes)
            let template = ChordTemplate("G5", "G5", [| 1y; 3y; 4y; -1y; -1y; -1y; |], [| 3y; 5y; 5y; -1y; -1y; -1y |])

            let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }
            let arr =
                arrangement [ level ] [ template ]
                |> Generator.generateForArrangement conf

            let highestLevel = arr.Levels[9]
            Expect.hasLength arr.Levels[0].Notes 1 "Note exists in lowest level"

            // Note should have no sustain at difficulty < 20%
            Expect.equal arr.Levels[0].Notes[0].Sustain 0 "Note sustain is correct at level 1"
            // Note should have sustain at difficulty >= 20%
            Expect.equal arr.Levels[2].Notes[0].Sustain 800 "Note sustain is correct at level 3"

            Expect.hasLength highestLevel.Notes 0 "Notes do not exist in highest level"
            Expect.hasLength highestLevel.Chords 1 "Chord exists in highest level"

        testCase "Note on lowest level for double stop on high strings is the highest string" <| fun _ ->
            let cn = ResizeArray(seq {
                Note(String = 4y, Fret = 5y, Time = 5000, Sustain = 800)
                Note(String = 5y, Fret = 5y, Time = 5000, Sustain = 800)
            })
            let chords = ResizeArray(seq { Chord(Time = 5000, ChordNotes = cn) })
            let handshapes = ResizeArray(seq { HandShape(0s, 5000, 800) })
            let level = Level(0y, Chords = chords, HandShapes = handshapes)
            let template = ChordTemplate("", "", [| -1y; -1y; -1y; -1y; 1y; 1y; |], [| -1y; -1y; -1y; -1y; 5y; 5y |])

            let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }
            let arr =
                arrangement [ level ] [ template ]
                |> Generator.generateForArrangement conf

            Expect.hasLength arr.Levels[0].Notes 1 "Note exists in lowest level"
            Expect.equal arr.Levels[0].Notes[0].String 5y "String is correct"

        for stringCount in [ 5; 6; 7; 8 ] do
            testCase $"Levels are created for chords and notes on all %i{stringCount} strings" <| fun _ ->
                let strings = [| 0 .. stringCount - 1 |]
                let createNotes time =
                    strings |> Seq.map (fun s -> Note(String = sbyte s, Fret = 5y, Time = time, Sustain = 100, IsLinkNext = true))

                let notes = strings |> Seq.map (fun s -> Note(String = sbyte s, Fret = 5y, Time = 5000 + 100 * s, IsLinkNext = true))
                let chords =
                    [ Chord(Time = 6000, ChordNotes = ResizeArray(createNotes 6000), IsLinkNext = true)
                      // Its chord notes are created from the chord template
                      Chord(Time = 7000) ]
                let handShapes = [ HandShape(0s, 6000, 6500); HandShape(0s, 7000, 7500) ]
                let level =
                    Level(0y, Notes = ResizeArray(notes), Chords = ResizeArray(chords), HandShapes = ResizeArray(handShapes))
                let template = ChordTemplate("", "", Array.replicate stringCount 1y, Array.replicate stringCount 5y)

                let arr = arrangement [ level ] [ template ]
                arr.MetaData.Tuning.SetExtendedStringCount(stringCount)

                let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }
                let levels = (Generator.generateForArrangement conf arr).Levels

                let getStrings (notes: Note seq) = notes |> Seq.map (fun n -> int n.String) |> Seq.toArray
                let getLastChordStrings (level: Level) = getStrings (Seq.last level.Chords).ChordNotes

                Expect.equal (getStrings levels[9].Notes) strings "Highest level has the notes on all strings"
                Expect.equal (getStrings levels[9].Chords[0].ChordNotes) strings "Highest level has the chord notes on all strings"
                Expect.equal (getLastChordStrings levels[8]) strings "Chord notes were created for all strings"
                Expect.hasLength (getLastChordStrings levels[7]) (stringCount - 1) "Lower level has fewer chord notes"

                // Every chord has the same strings as its chord template
                for level in levels do
                    for chord in level.Chords do
                        if chord.HasChordNotes then
                            let frets = arr.ChordTemplates[int chord.ChordId].Frets
                            let templateStrings = strings |> Array.filter (fun s -> frets[s] <> -1y)
                            Expect.equal (getStrings chord.ChordNotes) templateStrings $"Level %i{level.Difficulty}"

        testCase "Lowest level uses the highest string of an eight string guitar for a double stop on the high strings" <| fun _ ->
            let chord = Chord(Time = 5000)
            let level = Level(0y, Chords = ResizeArray [ chord ], HandShapes = ResizeArray [ HandShape(0s, 5000, 5800) ])
            let frets = [| -1y; -1y; -1y; -1y; -1y; -1y; 5y; 5y |]
            let arr = arrangement [ level ] [ ChordTemplate("", "", Array.replicate 8 -1y, frets) ]
            arr.MetaData.Tuning.SetExtendedStringCount(8)

            let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }
            let arr = Generator.generateForArrangement conf arr

            Expect.equal arr.Levels[0].Notes[0].String 7y "String is correct"

        for stringCount in [ 6; 7; 8 ] do
            testCase $"Triple stop on the highest of %i{stringCount} strings has the same strings as its chord template" <| fun _ ->
                let strings = [ stringCount - 3 .. stringCount - 1 ]
                let notes = strings |> List.map (fun s -> Note(String = sbyte s, Fret = 5y, Time = 5000, Sustain = 800))
                let chord = Chord(Time = 5000, ChordNotes = ResizeArray notes)
                let level = Level(0y, Chords = ResizeArray [ chord ], HandShapes = ResizeArray [ HandShape(0s, 5000, 5800) ])
                let frets = Array.init stringCount (fun s -> if List.contains s strings then 5y else -1y)
                let arr = arrangement [ level ] [ ChordTemplate("", "", Array.replicate stringCount -1y, frets) ]
                if stringCount > 6 then arr.MetaData.Tuning.SetExtendedStringCount(stringCount)

                let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }
                let arr = Generator.generateForArrangement conf arr

                let doubleStops =
                    arr.Levels
                    |> Seq.collect _.Chords
                    |> Seq.filter (fun c -> c.ChordNotes.Count = 2)
                    |> Seq.toList

                Expect.isNonEmpty doubleStops "Some levels have two of the three notes"
                for chord in doubleStops do
                    let chordStrings = chord.ChordNotes |> Seq.map (fun n -> int n.String) |> Seq.toList
                    let frets = arr.ChordTemplates[int chord.ChordId].Frets
                    Expect.equal chordStrings strings.Tail "Chord notes are on the two highest strings"
                    Expect.equal (strings |> List.filter (fun s -> frets[s] <> -1y)) strings.Tail "Chord template has the same strings"

        testCase "Existing chord template is used when the name and display name are different" <| fun _ ->
            let createChord id time = Chord(Time = time, ChordId = id)
            let level =
                Level(0y,
                    Chords = ResizeArray [ createChord 0s 5000; createChord 1s 6000 ],
                    HandShapes = ResizeArray [ HandShape(0s, 5000, 5800); HandShape(1s, 6000, 6800) ])
            let createTemplate (frets: sbyte array) = ChordTemplate("Em", "Em-arp", Array.replicate 6 -1y, frets)
            let twoNotes = createTemplate [| 0y; 2y; -1y; -1y; -1y; -1y |]
            let threeNotes = createTemplate [| 0y; 2y; 2y; -1y; -1y; -1y |]
            let conf = { config with LevelCountGeneration = LevelCountGeneration.Constant 10 }

            let arr =
                arrangement [ level ] [ threeNotes; twoNotes ]
                |> Generator.generateForArrangement conf

            let sameTemplates = arr.ChordTemplates.FindAll(fun t -> t.Frets = twoNotes.Frets)
            Expect.hasLength sameTemplates 1 "Template was not added again"
    ]
