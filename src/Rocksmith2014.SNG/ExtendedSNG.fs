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

/// The highest tuning offset the mod accepts, up or down.
[<Literal>]
let private MaxTuningOffset = 24s

/// Returns true if the mod accepts the tuning offset.
let isValidTuningOffset (offset: int16) =
    offset >= -MaxTuningOffset && offset <= MaxTuningOffset

/// Returns true if the instrument has more strings than normal and the mod supports it.
let isExtended instrument stringCount =
    match instrument with
    | Instrument.Guitar -> stringCount = 7 || stringCount = 8
    | Instrument.Bass -> stringCount = 5 || stringCount = 6
    | _ -> false

/// The format needs 256 zero bytes after the chart, and more for each string below six.
let private getPaddingLength stringCount (sng: SNG) =
    let missingStrings = max 0 (6 - stringCount)
    // Bytes for each string: 6 in a chord template, 396 in chord notes and 2 in the tuning
    256 + missingStrings * (6 * sng.Chords.Length + 396 * sng.ChordNotes.Length + 2)

let private describeChord (chord: Chord) =
    let frets = chord.Frets |> Array.map string |> String.concat " "
    $"The chord \"{chord.Name}\" (frets {frets})"

let private describeChordNotes index (sng: SNG) =
    sng.Levels
    |> Seq.collect (fun level -> level.Notes)
    |> Seq.tryFind (fun note -> note.ChordNotesId = index)
    |> function
        | Some note -> $"The chord at %.3f{note.Time} s"
        | None -> "A chord"

/// The mod does not load a chart that fails one of these checks.
let private validate instrument stringCount (sng: SNG) =
    // The mod only checks the frets, fingers and slides of the added guitar strings
    let addedStrings = if instrument = Instrument.Guitar then stringCount - 6 else 0
    let isValidFret fret = fret >= -1y && fret <= 24y
    let areAddedFretsValid = Array.take addedStrings >> Array.forall isValidFret

    let isValidFinger fret finger =
        finger = -1y || (fret <> -1y && finger >= 0y && finger <= 4y)

    let isValidBend (bend: BendData32) =
        bend.BendValues.Length = 32 && bend.UsedCount >= 0 && bend.UsedCount <= 32

    // The mod checks these in the manifest, which has the same tuning
    if not (Array.forall isValidTuningOffset sng.MetaData.Tuning) then
        failwith $"The tuning of each string must be from {-MaxTuningOffset} to {MaxTuningOffset}."

    for chord in sng.Chords do
        if [ chord.Frets.Length; chord.Fingers.Length; chord.Notes.Length ] |> List.exists ((<>) stringCount) then
            failwith $"{describeChord chord} does not have values for {stringCount} strings."

        if not (areAddedFretsValid chord.Frets) then
            failwith $"{describeChord chord} has an invalid fret on an added string. The highest possible fret is 24."

        if not (Array.forall2 isValidFinger (Array.take addedStrings chord.Frets) (Array.take addedStrings chord.Fingers)) then
            failwith $"{describeChord chord} has an invalid finger on an added string, or a finger on an added string that is not played."

    sng.ChordNotes
    |> Array.iteri (fun i notes ->
        let lengths =
            [ notes.Mask.Length; notes.BendData.Length; notes.SlideTo.Length; notes.SlideUnpitchTo.Length; notes.Vibrato.Length ]

        if lengths |> List.exists ((<>) stringCount) then
            failwith $"{describeChordNotes i sng} does not have techniques for {stringCount} strings."

        if not (areAddedFretsValid notes.SlideTo && areAddedFretsValid notes.SlideUnpitchTo) then
            failwith $"{describeChordNotes i sng} has an invalid slide on an added string. The highest possible fret is 24."

        if not (Array.forall isValidBend notes.BendData) then
            failwith $"{describeChordNotes i sng} has too many bend values on a string. The maximum is 32.")

    for level in sng.Levels do
        for note in level.Notes do
            // The string index is -1 for chords
            if note.StringIndex < -1y || int note.StringIndex >= stringCount then
                failwith $"The note at %.3f{note.Time} s is on string {int note.StringIndex + 1}, but the chart has {stringCount} strings."

    for section in sng.Sections do
        if section.StringMask |> Array.exists (fun mask -> int (uint8 mask) >= (1 <<< stringCount)) then
            failwith $"The section \"{section.Name}\" at %.3f{section.StartTime} s uses more than {stringCount} strings."

/// Writes an unpacked chart into the stream. The number of strings is taken from the tuning.
let write (output: Stream) (instrument: Instrument) (sng: SNG) =
    let stringCount = sng.MetaData.Tuning.Length

    if not (isExtended instrument stringCount) then
        failwith $"A {stringCount} string {instrument} is not an extended range instrument."

    validate instrument stringCount sng

    let writer = LittleEndianBinaryWriter(output) :> IBinaryWriter
    // The last byte of the header is reserved and must be zero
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

    let sng = SNG.Read(reader, stringCount)

    if sng.MetaData.Tuning.Length <> stringCount then
        raise (InvalidDataException $"The tuning of the chart does not have {stringCount} strings.")

    validate instrument stringCount sng

    instrument, sng

/// Reads a packed chart from the stream. The instrument is only returned for an extended range chart.
let fromStream (input: Stream) (platform: Platform) =
    async {
        use memory = MemoryStreamPool.Default.GetStream()
        do! SNG.unpack input memory platform

        let start = Array.zeroCreate<byte> magic.Length
        memory.Read(start, 0, start.Length) |> ignore
        memory.Position <- 0L

        if start = magic then
            let instrument, sng = read memory
            return Some instrument, sng
        else
            return None, SNG.Read(getReader memory platform)
    }

/// Reads a packed chart from a file. The instrument is only returned for an extended range chart.
let readPackedFile (path: string) (platform: Platform) =
    async {
        use file = File.OpenRead(path)
        return! fromStream file platform
    }

/// Saves a packed and encrypted chart into the stream.
let savePacked (output: Stream) (platform: Platform) (instrument: Instrument) (sng: SNG) =
    async {
        use memory = MemoryStreamPool.Default.GetStream()
        write memory instrument sng
        memory.Position <- 0L

        do! SNG.pack memory output platform
    }

/// Saves a packed chart into the stream without encrypting it.
let savePackedUnencrypted (output: Stream) (instrument: Instrument) (sng: SNG) =
    async {
        use memory = MemoryStreamPool.Default.GetStream()
        write memory instrument sng
        memory.Position <- 0L

        do! SNG.packUnencrypted memory output
    }
