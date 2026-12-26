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

/// Checks that writing the changed chart fails with an error that contains the expected text.
let private expectWriteErrorFor file (expected: string) change =
    let instrument, sng = File.ReadAllBytes(file) |> readBytes

    Expect.throwsC
        (fun () -> writeBytes instrument (change sng) |> ignore)
        (fun ex -> Expect.stringContains ex.Message expected "Correct error")

let private expectWriteError = expectWriteErrorFor bassFile

let private expectReadError message index value =
    let data = File.ReadAllBytes(bassFile)
    data[index] <- value
    Expect.throwsT<InvalidDataException> (fun () -> readBytes data |> ignore) message

let private setTuningOffset offset sng =
    let tuning = Array.updateAt 4 offset sng.MetaData.Tuning
    { sng with MetaData = { sng.MetaData with Tuning = tuning } }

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

        testAsync "Can save packed without encryption" {
            let data = File.ReadAllBytes(bassFile)
            let instrument, sng = readBytes data
            use packed = new MemoryStream()

            do! ExtendedSNG.savePackedUnencrypted packed instrument sng

            let header = [| 0x4Auy; 0uy; 0uy; 0uy; 1uy; 0uy; 0uy; 0uy; yield! Array.zeroCreate 16 |]
            let bytes = packed.ToArray()
            Expect.sequenceEqual bytes[..23] header "Header has the unencrypted flag and an empty IV"
            Expect.equal (BitConverter.ToInt32(bytes, 24)) data.Length "Unpacked length is correct"
            Expect.sequenceEqual bytes[bytes.Length - 56 ..] (Array.zeroCreate 56) "Signature is empty"

            use zipped = new MemoryStream(bytes[28 .. bytes.Length - 57])
            use unpacked = new MemoryStream()
            Compression.unzip zipped unpacked
            Expect.sequenceEqual (unpacked.ToArray()) data "Same bytes after unpacking"
        }

        for name, save in
            [ "encrypted", (fun stream -> ExtendedSNG.savePacked stream PC)
              "unencrypted", ExtendedSNG.savePackedUnencrypted ] do
            testAsync $"Can read packed {name} chart" {
                let instrument, sng = File.ReadAllBytes(bassFile) |> readBytes
                use packed = new MemoryStream()
                do! save packed instrument sng
                packed.Position <- 0L

                let! actualInstrument, actual = ExtendedSNG.fromStream packed PC

                Expect.equal actualInstrument (Some instrument) "Correct instrument"
                Expect.sequenceEqual (writeBytes instrument actual) (File.ReadAllBytes bassFile) "Same chart"
            }

        for name, save in
            [ "encrypted", (fun stream -> SNG.savePacked stream PC)
              "unencrypted", SNG.savePackedUnencrypted ] do
            testAsync $"Can read packed {name} standard chart" {
                let sng = SNG.readUnpackedFile "unpacked.sng"
                use packed = new MemoryStream()
                do! save packed sng
                packed.Position <- 0L

                let! instrument, actual = ExtendedSNG.fromStream packed PC

                Expect.isNone instrument "No instrument"
                Expect.equal actual sng "Same chart"
            }

        testCase "Refuses to read a chart that the mod does not accept" <| fun _ ->
            use stream = new MemoryStream()
            let instrument, sng = File.ReadAllBytes(bassFile) |> readBytes
            ExtendedSNG.write stream instrument sng
            let data = stream.ToArray()
            // The tuning is followed by the first note time (written twice) and the highest difficulty
            let paddingLength = 256 + 6 * sng.Chords.Length + 396 * sng.ChordNotes.Length + 2
            let lastTuningOffset = data.Length - paddingLength - 3 * 4 - 2
            BitConverter.TryWriteBytes(data.AsSpan(lastTuningOffset), 25s) |> ignore

            Expect.throwsC
                (fun () -> readBytes data |> ignore)
                (fun ex -> Expect.stringContains ex.Message "from -24 to 24" "Correct error")

        testCase "Refuses to write a tuning that the mod does not accept" <| fun _ ->
            for offset in [ -25s; 25s ] do
                expectWriteError "from -24 to 24" (setTuningOffset offset)

        testCase "Can write the lowest and highest tuning that the mod accepts" <| fun _ ->
            for offset in [ -24s; 24s ] do
                let instrument, sng = readBytes (File.ReadAllBytes bassFile)

                let _, written = setTuningOffset offset sng |> writeBytes instrument |> readBytes

                Expect.equal written.MetaData.Tuning[4] offset "Tuning is correct"

        testCase "Refuses to write standard arrangements" <| fun _ ->
            let sng = SNG.readUnpackedFile "unpacked.sng"

            Expect.throwsC
                (fun () -> writeBytes Instrument.Guitar sng |> ignore)
                (fun ex -> Expect.stringContains ex.Message "6 string Guitar" "Correct error")

        testCase "Refuses to write a chart with the wrong number of strings" <| fun _ ->
            expectWriteError "does not have values for 6 strings" (fun sng ->
                { sng with MetaData = { sng.MetaData with Tuning = Array.zeroCreate 6 } })

            expectWriteError "does not have values for 5 strings" (fun sng ->
                { sng with Chords = [| { sng.Chords[0] with Fingers = Array.zeroCreate 6 } |] })

            expectWriteError "does not have techniques for 5 strings" (fun sng ->
                { sng with ChordNotes = [| { sng.ChordNotes[0] with Vibrato = Array.zeroCreate 6 } |] })

            expectWriteError "uses more than 5 strings" (fun sng ->
                { sng with Sections = [| { sng.Sections[0] with StringMask = Array.create 36 0b100000y } |] })

            expectWriteError "is on string 6, but the chart has 5 strings" (fun sng ->
                let changeLevel (level: Level) =
                    { level with Notes = level.Notes |> Array.map (fun n -> { n with StringIndex = 5y }) }

                { sng with Levels = sng.Levels |> Array.map changeLevel })

        testCase "Refuses to write values that the mod does not accept" <| fun _ ->
            let setFirst value array = Array.updateAt 0 value array
            let changeChord change (sng: SNG) = { sng with Chords = [| change sng.Chords[0] |] }
            let changeNotes change (sng: SNG) = { sng with ChordNotes = [| change sng.ChordNotes[0] |] }

            expectWriteErrorFor guitarFile "has an invalid fret on an added string" (changeChord (fun c ->
                { c with Frets = setFirst 25y c.Frets }))

            expectWriteErrorFor guitarFile "a finger on an added string that is not played" (changeChord (fun c ->
                { c with Frets = setFirst -1y c.Frets; Fingers = setFirst 1y c.Fingers }))

            expectWriteErrorFor guitarFile "has an invalid slide on an added string" (changeNotes (fun cn ->
                { cn with SlideTo = setFirst 25y cn.SlideTo }))

            expectWriteError "has too many bend values" (changeNotes (fun cn ->
                { cn with BendData = setFirst { cn.BendData[0] with UsedCount = 33 } cn.BendData }))

        testCase "Refuses to read unknown files" <| fun _ ->
            expectReadError "Standard chart" 0 0uy
            expectReadError "Unknown version" 4 2uy
            expectReadError "Unknown instrument" 5 2uy
            expectReadError "Wrong number of strings" 6 9uy
            expectReadError "Tuning with a different number of strings" 6 6uy

        testCase "Chord notes with different numbers of strings are not equal" <| fun _ ->
            let _, sng = File.ReadAllBytes(bassFile) |> readBytes
            let notes = sng.ChordNotes[0]
            let withAddedString = { notes with Mask = Array.append notes.Mask [| NoteMask.None |] }

            Expect.notEqual notes withAddedString "Not equal"
            Expect.notEqual withAddedString notes "Not equal the other way around"
    ]
