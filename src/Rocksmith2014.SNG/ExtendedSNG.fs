/// Reads and writes charts for seven and eight string guitar and five and six string bass.
/// Format: https://github.com/SomeeName/rs-extended-range/blob/main/docs/release/NATIVE-FORMAT.md#charts
module Rocksmith2014.SNG.ExtendedSNG

open Rocksmith2014.Common
open Rocksmith2014.Common.BinaryReaders
open Rocksmith2014.Common.BinaryWriters
open System
open System.IO

type Instrument =
    | Guitar = 0uy
    | Bass = 1uy

let private magic = "SNXR"B

[<Literal>]
let private Version = 1uy

[<Literal>]
let private HeaderLength = 8

let private isExtended instrument stringCount =
    match instrument with
    | Instrument.Guitar -> stringCount = 7 || stringCount = 8
    | Instrument.Bass -> stringCount = 5 || stringCount = 6
    | _ -> false

/// Zero bytes that the mod needs after the chart for converting it.
let private getPaddingLength stringCount (sng: SNG) =
    let missingStrings = max 0 (6 - stringCount)
    // Bytes for each string: 6 in a chord template, 396 in chord notes and 2 in the tuning
    256 + missingStrings * (6 * sng.Chords.Length + 396 * sng.ChordNotes.Length + 2)

/// The mod does not load a chart that fails one of these checks.
let private validate instrument stringCount (sng: SNG) =
    // The mod only checks the frets and fingers of the added guitar strings
    let addedStrings = if instrument = Instrument.Guitar then stringCount - 6 else 0
    let isValidFret fret = fret >= -1y && fret <= 24y
    let areAddedFretsValid = Array.take addedStrings >> Array.forall isValidFret

    let isValidFinger fret finger =
        finger = -1y || (fret <> -1y && finger >= 0y && finger <= 4y)

    let hasCorrectLength (c: Chord) =
        c.Frets.Length = stringCount && c.Fingers.Length = stringCount && c.Notes.Length = stringCount

    let isValidChord (c: Chord) =
        areAddedFretsValid c.Frets
        && Array.forall2 isValidFinger (Array.take addedStrings c.Frets) (Array.take addedStrings c.Fingers)

    let haveCorrectLength (cn: ChordNotes) =
        cn.Mask.Length = stringCount
        && cn.BendData.Length = stringCount
        && cn.SlideTo.Length = stringCount
        && cn.SlideUnpitchTo.Length = stringCount
        && cn.Vibrato.Length = stringCount

    let areValidChordNotes (cn: ChordNotes) =
        areAddedFretsValid cn.SlideTo
        && areAddedFretsValid cn.SlideUnpitchTo
        && cn.BendData |> Array.forall (fun b -> b.UsedCount >= 0 && b.UsedCount <= b.BendValues.Length)

    // The string index is -1 for chords
    let isValidNote (n: Note) =
        n.StringIndex >= -1y && int n.StringIndex < stringCount

    let isValidSection (s: Section) =
        s.StringMask |> Array.forall (fun mask -> int (uint8 mask) < (1 <<< stringCount))

    if not (Array.forall hasCorrectLength sng.Chords) then
        invalidArg (nameof sng) $"A chord template does not have {stringCount} strings."
    if not (Array.forall isValidChord sng.Chords) then
        invalidArg (nameof sng) "A chord template has an invalid fret or finger."
    if not (Array.forall haveCorrectLength sng.ChordNotes) then
        invalidArg (nameof sng) $"The notes of a chord do not have {stringCount} strings."
    if not (Array.forall areValidChordNotes sng.ChordNotes) then
        invalidArg (nameof sng) "The notes of a chord have an invalid slide or too many bend values."
    if not (sng.Levels |> Array.forall (fun level -> Array.forall isValidNote level.Notes)) then
        invalidArg (nameof sng) $"A note is not on one of the {stringCount} strings."
    if not (Array.forall isValidSection sng.Sections) then
        invalidArg (nameof sng) $"A section uses more than {stringCount} strings."

/// Writes an unpacked chart into the stream. The number of strings is taken from the tuning.
let write (output: Stream) (instrument: Instrument) (sng: SNG) =
    let stringCount = sng.MetaData.Tuning.Length

    if not (isExtended instrument stringCount) then
        invalidArg (nameof sng) $"A {stringCount} string {instrument} is not an extended range instrument."

    validate instrument stringCount sng

    let writer = LittleEndianBinaryWriter(output) :> IBinaryWriter
    // The last byte of the header is not used
    writer.WriteBytes([| yield! magic; Version; uint8 instrument; uint8 stringCount; 0uy |])
    (sng :> IBinaryWritable).Write(writer)
    writer.WriteBytes(Array.zeroCreate<byte> (getPaddingLength stringCount sng))

/// Reads an unpacked chart from the stream.
let read (input: Stream) =
    let reader = LittleEndianBinaryReader(input) :> IBinaryReader
    let header = reader.ReadBytes(HeaderLength)

    if not (header.AsSpan().StartsWith(magic)) then
        raise (InvalidDataException "The file is not an extended range chart.")

    let version = header[4]
    if version <> Version then
        raise (InvalidDataException $"Unknown version of an extended range chart: {version}")

    let instrument: Instrument = LanguagePrimitives.EnumOfValue header[5]
    let stringCount = int header[6]

    if not (isExtended instrument stringCount) then
        raise (InvalidDataException $"Unsupported extended range chart: {instrument} with {stringCount} strings")

    instrument, SNG.Read(reader, stringCount)

/// Saves a packed and encrypted chart into the stream.
let savePacked (output: Stream) (platform: Platform) (instrument: Instrument) (sng: SNG) =
    async {
        use memory = MemoryStreamPool.Default.GetStream()
        write memory instrument sng
        memory.Position <- 0L

        do! SNG.pack memory output platform
    }
