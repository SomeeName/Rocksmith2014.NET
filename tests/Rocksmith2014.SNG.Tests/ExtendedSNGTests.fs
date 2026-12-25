module Rocksmith2014.SNG.Tests.ExtendedSNGTests

open Expecto
open Rocksmith2014.Common
open Rocksmith2014.SNG
open System
open System.IO

type Instrument = ExtendedSNG.Instrument

/// Charts from the test songs of the RS Extended Range mod
let private testCharts =
    [ "unpacked_7_string_guitar.sng", Instrument.Guitar, 7
      "unpacked_8_string_guitar.sng", Instrument.Guitar, 8
      "unpacked_5_string_bass.sng", Instrument.Bass, 5
      "unpacked_6_string_bass.sng", Instrument.Bass, 6 ]

let private readBytes (data: byte array) =
    use stream = new MemoryStream(data)
    ExtendedSNG.read stream

let private writeBytes instrument sng =
    use stream = new MemoryStream()
    ExtendedSNG.write stream instrument sng
    stream.ToArray()

let private bassFile = "unpacked_5_string_bass.sng"

let private guitarFile = "unpacked_8_string_guitar.sng"

let private expectWriteErrorFor file message change =
    let instrument, sng = File.ReadAllBytes(file) |> readBytes
    Expect.throwsT<ArgumentException> (fun () -> writeBytes instrument (change sng) |> ignore) message

let private expectWriteError = expectWriteErrorFor bassFile

let private expectReadError message index value =
    let data = File.ReadAllBytes(bassFile)
    data[index] <- value
    Expect.throwsT<InvalidDataException> (fun () -> readBytes data |> ignore) message

[<Tests>]
let extendedSngTests =
    testList "Extended Range SNG" [
        for file, instrument, stringCount in testCharts do
            testCase $"Can read {stringCount} string {instrument}" <| fun _ ->
                let actualInstrument, sng = File.ReadAllBytes(file) |> readBytes

                Expect.equal actualInstrument instrument "Correct instrument"
                Expect.hasLength sng.MetaData.Tuning stringCount "Correct number of strings"
                Expect.isNonEmpty sng.ChordNotes "Has techniques for chords"
                Expect.all sng.Chords (fun c -> c.Frets.Length = stringCount) "Chords have the correct number of strings"

            testCase $"{stringCount} string {instrument} does not change when written again" <| fun _ ->
                let data = File.ReadAllBytes(file)
                let actualInstrument, sng = readBytes data

                Expect.sequenceEqual (writeBytes actualInstrument sng) data "Same bytes written"

        testAsync "Can save packed" {
            let instrument, sng = File.ReadAllBytes(bassFile) |> readBytes
            use packed = new MemoryStream()
            use unpacked = new MemoryStream()

            do! ExtendedSNG.savePacked packed PC instrument sng
            packed.Position <- 0L
            do! SNG.unpack packed unpacked PC

            Expect.sequenceEqual (unpacked.ToArray()) (File.ReadAllBytes(bassFile)) "Same bytes after unpacking"
        }

        testCase "Refuses to write standard arrangements" <| fun _ ->
            let sng = SNG.readUnpackedFile "unpacked.sng"

            Expect.throwsT<ArgumentException> (fun () -> writeBytes Instrument.Guitar sng |> ignore) "Six string guitar"

        testCase "Refuses to write a chart with the wrong number of strings" <| fun _ ->
            expectWriteError "Tuning" (fun sng ->
                { sng with MetaData = { sng.MetaData with Tuning = Array.zeroCreate 6 } })

            expectWriteError "Chord template" (fun sng ->
                { sng with Chords = [| { sng.Chords[0] with Fingers = Array.zeroCreate 6 } |] })

            expectWriteError "Chord techniques" (fun sng ->
                { sng with ChordNotes = [| { sng.ChordNotes[0] with Vibrato = Array.zeroCreate 6 } |] })

            expectWriteError "Section" (fun sng ->
                { sng with Sections = [| { sng.Sections[0] with StringMask = Array.create 36 0b100000y } |] })

            expectWriteError "Note" (fun sng ->
                let changeLevel (level: Level) =
                    { level with Notes = level.Notes |> Array.map (fun n -> { n with StringIndex = 5y }) }

                { sng with Levels = sng.Levels |> Array.map changeLevel })

        testCase "Refuses to write values that the mod does not accept" <| fun _ ->
            let setFirst value array = Array.updateAt 0 value array
            let changeChord change (sng: SNG) = { sng with Chords = [| change sng.Chords[0] |] }
            let changeNotes change (sng: SNG) = { sng with ChordNotes = [| change sng.ChordNotes[0] |] }

            expectWriteErrorFor guitarFile "Fret" (changeChord (fun c ->
                { c with Frets = setFirst 25y c.Frets }))

            expectWriteErrorFor guitarFile "Finger on a string that is not played" (changeChord (fun c ->
                { c with Frets = setFirst -1y c.Frets; Fingers = setFirst 1y c.Fingers }))

            expectWriteErrorFor guitarFile "Slide" (changeNotes (fun cn ->
                { cn with SlideTo = setFirst 25y cn.SlideTo }))

            expectWriteError "Bend values" (changeNotes (fun cn ->
                { cn with BendData = setFirst { cn.BendData[0] with UsedCount = 33 } cn.BendData }))

        testCase "Refuses to read unknown files" <| fun _ ->
            expectReadError "Standard chart" 0 0uy
            expectReadError "Unknown version" 4 2uy
            expectReadError "Unknown instrument" 5 2uy
            expectReadError "Wrong number of strings" 6 9uy

        testCase "Chord notes with different numbers of strings are not equal" <| fun _ ->
            let _, sng = File.ReadAllBytes(bassFile) |> readBytes
            let notes = sng.ChordNotes[0]
            let withAddedString = { notes with Mask = Array.append notes.Mask [| NoteMask.None |] }

            Expect.notEqual notes withAddedString "Not equal"
            Expect.notEqual withAddedString notes "Not equal the other way around"
    ]
