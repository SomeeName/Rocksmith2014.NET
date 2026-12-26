module Rocksmith2014.Conversion.Tests.ExtendedRangeConversionTests

open Expecto
open Rocksmith2014.Common
open Rocksmith2014.Conversion
open Rocksmith2014.SNG
open Rocksmith2014.XML
open System.IO

type private Instrument = ExtendedSNG.Instrument

/// Saves the arrangement, converts the file and reads the created chart.
let private convertFile (arr: InstrumentalArrangement) =
    async {
        let xmlFile = Path.GetTempFileName()
        let sngFile = Path.GetTempFileName()

        try
            arr.Save(xmlFile)
            do! ConvertInstrumental.xmlFileToSng xmlFile sngFile PC

            use packed = File.OpenRead(sngFile)
            use unpacked = new MemoryStream()
            do! SNG.unpack packed unpacked PC
            unpacked.Position <- 0L
            return ExtendedSNG.read unpacked
        finally
            File.Delete xmlFile
            File.Delete sngFile
    }

/// Creates an arrangement where every string is played as a single note and in a chord with bends and slides.
let private createArrangement (tuning: int16 list) =
    let stringCount = tuning.Length
    let arr = InstrumentalArrangement.Load("instrumental_1level_notesonly.xml")

    arr.MetaData.Tuning.SetExtendedStringCount(stringCount)
    tuning |> List.iteri (fun i offset -> arr.MetaData.Tuning.Strings[i] <- offset)
    arr.MetaData.ArrangementProperties.PathBass <- stringCount <= 6

    let frets = Array.init stringCount (fun i -> sbyte (i + 1))
    arr.ChordTemplates.Add(ChordTemplate("", "", Array.replicate stringCount 1y, frets))
    let chordId = int16 (arr.ChordTemplates.Count - 1)

    let createNote time string =
        Note(
            Time = time,
            String = sbyte string,
            Fret = sbyte (string + 1),
            Sustain = 100,
            SlideTo = 12y,
            BendValues = ResizeArray [ BendValue(time, 1.f) ]
        )

    let level = arr.Levels[0]
    let startTime = arr.PhraseIterations[1].Time
    level.Notes.Clear()
    level.Notes.AddRange(Seq.init stringCount (fun i -> createNote (startTime + i * 10) i))

    let chordTime = startTime + 200
    let chordNotes = ResizeArray(Seq.init stringCount (createNote chordTime))
    level.Chords.Clear()
    level.Chords.Add(Chord(Time = chordTime, ChordId = chordId, ChordNotes = chordNotes))

    arr

let private convertTemplate (arr: InstrumentalArrangement) frets fingers =
    XmlToSng.convertChord arr (ChordTemplate("", "", fingers, frets))

let private getOpenNotes (arr: InstrumentalArrangement) =
    let stringCount = arr.MetaData.Tuning.ExtendedStringCount
    let frets = Array.replicate stringCount 0y
    (convertTemplate arr frets (Array.replicate stringCount -1y)).Notes

let private standardTunings =
    [ Instrument.Guitar, [ 0s; 0s; 0s; 0s; 0s; 0s; 0s ], [| 35; 40; 45; 50; 55; 59; 64 |]
      Instrument.Guitar, [ 0s; 0s; 0s; 0s; 0s; 0s; 0s; 0s ], [| 30; 35; 40; 45; 50; 55; 59; 64 |]
      Instrument.Bass, [ 0s; 0s; 0s; 0s; 0s ], [| 23; 28; 33; 38; 43 |]
      Instrument.Bass, [ 0s; 0s; 0s; 0s; 0s; 0s ], [| 23; 28; 33; 38; 43; 48 |] ]

[<Tests>]
let extendedRangeConversionTests =
    testList "Extended Range Conversion Tests" [
        for instrument, tuning, openNotes in standardTunings do
            let name = $"{tuning.Length} string {instrument}"

            testCase $"{name}: every string is converted" <| fun _ ->
                let sng = createArrangement tuning |> ConvertInstrumental.xmlToSng
                let notes = sng.Levels[0].Notes
                let chordNotes = sng.ChordNotes[notes[tuning.Length].ChordNotesId]

                Expect.hasLength notes (tuning.Length + 1) "All notes and the chord were converted"
                notes
                |> Array.take tuning.Length
                |> Array.iteri (fun i note -> Expect.equal note.StringIndex (sbyte i) "Correct string")
                Expect.sequenceEqual chordNotes.SlideTo (Array.replicate tuning.Length 12y) "Slide on every string"
                Expect.all chordNotes.BendData (fun bend -> bend.UsedCount = 1) "Bend on every string"
                Expect.sequenceEqual sng.MetaData.Tuning tuning "Correct tuning"

            testCase $"{name}: open strings have the correct pitch" <| fun _ ->
                Expect.sequenceEqual (createArrangement tuning |> getOpenNotes) openNotes "Correct MIDI notes"

            testAsync $"{name}: XML file is saved as an extended range chart" {
                let! actualInstrument, sng = createArrangement tuning |> convertFile

                Expect.equal actualInstrument instrument "Correct instrument"
                Expect.hasLength sng.MetaData.Tuning tuning.Length "Correct number of strings"
            }

            testCase $"{name}: every string is converted back to XML" <| fun _ ->
                let tuning = tuning |> List.mapi (fun i _ -> int16 -i)
                let sng = createArrangement tuning |> ConvertInstrumental.xmlToSng

                let arr = ConvertInstrumental.chartToXml (Some instrument) None sng

                let level = arr.Levels[0]
                let strings = Array.init tuning.Length sbyte
                let chordNotes = level.Chords[0].ChordNotes
                let template = arr.ChordTemplates[int level.Chords[0].ChordId]
                Expect.equal arr.MetaData.Tuning.ExtendedStringCount tuning.Length "Correct string count"
                Expect.sequenceEqual (ExtendedTuning.getOffsets arr.MetaData.Tuning) tuning "Correct tuning"
                Expect.sequenceEqual (level.Notes |> Seq.map _.String) strings "Note on every string"
                Expect.sequenceEqual (chordNotes |> Seq.map _.String) strings "Chord note on every string"
                Expect.all chordNotes (fun note -> note.SlideTo = 12y) "Slide on every string"
                Expect.all chordNotes (fun note -> note.BendValues.Count = 1) "Bend on every string"
                Expect.sequenceEqual (Array.truncate tuning.Length template.Frets) (strings |> Array.map ((+) 1y)) "Fret on every string"
                Expect.sequenceEqual (Array.truncate tuning.Length template.Fingers) (Array.replicate tuning.Length 1y) "Finger on every string"

            testAsync $"{name}: chart file does not change when converted to XML and back" {
                let tuning = tuning |> List.mapi (fun i _ -> int16 -i)
                let sngFile = Path.GetTempFileName()
                let xmlFile = Path.GetTempFileName()

                try
                    let! _, sng = createArrangement tuning |> convertFile
                    do! async {
                        use file = File.Create sngFile
                        do! ExtendedSNG.savePackedUnencrypted file instrument sng
                    }

                    do! ConvertInstrumental.sngFileToXml sngFile xmlFile PC
                    let! convertedInstrument, converted = InstrumentalArrangement.Load(xmlFile) |> convertFile

                    Expect.equal convertedInstrument instrument "Same instrument"
                    Expect.equal converted.Chords sng.Chords "Same chords"
                    Expect.equal converted.ChordNotes sng.ChordNotes "Same techniques in chords"
                    Expect.equal converted.Levels sng.Levels "Same levels"
                    Expect.equal converted.MetaData.Tuning sng.MetaData.Tuning "Same tuning"
                finally
                    File.Delete sngFile
                    File.Delete xmlFile
            }

        testCase "Tuning and capo change the pitch of the added strings" <| fun _ ->
            let arr = createArrangement [ -2s; 0s; 0s; 0s; 0s; 0s; 0s ]
            arr.MetaData.Capo <- 3y

            let sng = convertTemplate arr [| 0y; 5y; -1y; -1y; -1y; -1y; -1y |] (Array.replicate 7 -1y)

            Expect.sequenceEqual sng.Notes [| 36; 45; -1; -1; -1; -1; -1 |] "Correct MIDI notes"

        for charterTuning, tuning, lowestNote in
            [ [ -5s; -5s; -5s; -5s; -4s ], [ 0s; 0s; 0s; 0s; 0s ], 23
              [ -7s; -5s; -5s; -5s; -4s; -4s ], [ -2s; 0s; 0s; 0s; 0s; 0s ], 21 ] do
            testAsync $"Charter's tuning for {tuning.Length} string bass is converted" {
                let! _, sng = createArrangement charterTuning |> convertFile

                Expect.sequenceEqual sng.MetaData.Tuning tuning "Correct tuning"
                Expect.equal (Array.last sng.Chords).Notes[0] (lowestNote + 1) "Correct pitch on the first fret"
            }

        testCase "Tuning that was edited to look like one written by Charter is not changed" <| fun _ ->
            let tuning = [ -5s; -5s; -5s; -5s; -4s ]

            let sng = createArrangement tuning |> ConvertInstrumental.xmlToSng

            Expect.sequenceEqual sng.MetaData.Tuning tuning "Same tuning"

        testCase "Six string tuning is not changed in a rhythm arrangement" <| fun _ ->
            // Bass charted as a bonus rhythm arrangement
            let tuning = [| -5s; -5s; -5s; -5s; -4s; -4s |]
            let arr = InstrumentalArrangement.Load("instrumental_1level_notesonly.xml")
            arr.MetaData.Tuning.SetTuning(-5s, -5s, -5s, -5s, -4s, -4s)

            Expect.sequenceEqual (ConvertInstrumental.xmlToSng arr).MetaData.Tuning tuning "Same tuning"

        testCase "Finger on a string that is not played is removed" <| fun _ ->
            let arr = createArrangement [ 0s; 0s; 0s; 0s; 0s; 0s; 0s ]

            let sng = convertTemplate arr [| -1y; 3y; 5y; -1y; -1y; -1y; -1y |] [| 1y; 1y; 3y; -1y; -1y; -1y; -1y |]

            Expect.sequenceEqual sng.Fingers [| -1y; 1y; 3y; -1y; -1y; -1y; -1y |] "Correct fingers"

        testCase "Only 32 bend values are used for a chord note" <| fun _ ->
            let arr = createArrangement [ 0s; 0s; 0s; 0s; 0s; 0s; 0s ]
            let chord = arr.Levels[0].Chords[0]
            chord.ChordNotes[0].BendValues <- ResizeArray(Seq.init 40 (fun i -> BendValue(chord.Time + i, 1.f)))

            let sng = ConvertInstrumental.xmlToSng arr

            Expect.equal sng.ChordNotes[0].BendData[0].UsedCount 32 "Correct number of bend values"
    ]
