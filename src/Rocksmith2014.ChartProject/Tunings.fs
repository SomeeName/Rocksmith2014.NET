/// Charter saves most tunings by name.
module internal Rocksmith2014.ChartProject.Tunings

open System.Xml.Linq
open ProjectXml

[<Literal>]
let private StandardStringCount = 6

let private standard offset = Array.create StandardStringCount offset
let private drop steps offset = Array.updateAt 0 (offset - steps) (standard offset)

// Charter compares basses with more than four strings to guitar tuning, where the B string is one semitone lower than on a bass
let private extendedBass offset = Array.mapi (fun i tuning -> if i > 3 then tuning + 1 else tuning) (standard offset)
let private extendedDropBass offset = Array.updateAt 0 (offset - 2) (extendedBass offset)

let private namedTunings =
    Map [
        "HIGH_F_SHARP_STANDARD", standard 2
        "HIGH_F_STANDARD", standard 1
        "E_STANDARD", standard 0
        "E_FLAT_STANDARD", standard -1
        "D_STANDARD", standard -2
        "D_FLAT_STANDARD", standard -3
        "C_STANDARD", standard -4
        "B_STANDARD", standard -5
        "B_FLAT_STANDARD", standard -6
        "A_STANDARD", standard -7
        "A_FLAT_STANDARD", standard -8
        "G_STANDARD", standard -9
        "G_FLAT_STANDARD", standard -10
        "LOW_F_STANDARD", standard -11

        "E_DROP_D", drop 2 0
        "E_DROP_C", drop 4 0
        "E_FLAT_DROP_D_FLAT", drop 2 -1
        "D_DROP_C", drop 2 -2
        "D_FLAT_DROP_B", drop 2 -3
        "C_DROP_B_FLAT", drop 2 -4
        "B_DROP_A", drop 2 -5
        "B_FLAT_DROP_A_FLAT", drop 2 -6
        "A_DROP_G", drop 2 -7

        "OPEN_D", [| -2; 0; 0; -1; -2; -2 |]
        "OPEN_E", [| 0; 2; 2; 1; 0; 0 |]
        "OPEN_G", [| -2; -2; 0; 0; 0; -2 |]
        "OPEN_A", [| 0; 0; 2; 2; 2; 0 |]
        "DADGAD", [| -2; 0; 0; 0; -2; -2 |]

        "B_STANDARD_BASS_ER", extendedBass -5
        "B_FLAT_STANDARD_BASS_ER", extendedBass -6
        "A_STANDARD_BASS_ER", extendedBass -7
        "A_FLAT_STANDARD_BASS_ER", extendedBass -8
        "G_STANDARD_BASS_ER", extendedBass -9
        "G_FLAT_STANDARD_BASS_ER", extendedBass -10
        "F_STANDARD_BASS_ER", extendedBass -11
        "B_DROP_A_BASS_ER", extendedDropBass -5
        "B_FLAT_DROP_A_FLAT_BASS_ER", extendedDropBass -6
        "A_DROP_G_BASS_ER", extendedDropBass -7
        "A_FLAT_DROP_G_FLAT_BASS_ER", extendedDropBass -8
        "G_DROP_F_BASS_ER", extendedDropBass -9
        "G_FLAT_DROP_E_BASS_ER", extendedDropBass -10

        // Names from older versions of Charter
        "F_STANDARD", standard -11
        "C_SHARP_STANDARD", standard -3
        "A_SHARP_STANDARD", standard -6
        "G_SHARP_STANDARD", standard -8
        "F_SHARP_STANDARD", standard -10
        "C_SHARP_DROP_B", drop 2 -3
        "B_FLAT_DROP_G", drop 2 -6
        "A_DROP_G_FLAT", drop 2 -7
    ]

type ChartTuning =
    { StringCount: int
      /// Has always at least six values.
      Offsets: int array
      IsStandard: bool }

let private readCustomOffsets stringCount element =
    let offsets =
        match tryAttribute "tuningValues" element with
        | Some values -> values.Split(',') |> Array.map (parseInt "tuningValues")
        | None -> Array.zeroCreate stringCount

    if offsets.Length < stringCount then
        fail $"The project file has a tuning with %i{offsets.Length} values for %i{stringCount} strings."

    Array.truncate stringCount offsets

let private getNamedOffsets stringCount name =
    match Map.tryFind name namedTunings with
    | Some offsets ->
        // The extra low strings are tuned down as much as the highest string
        let extraStrings = max 0 (stringCount - StandardStringCount)
        Array.append (Array.create extraStrings (Array.last offsets)) offsets
    | None ->
        fail $"The project file has an unknown tuning: \"%s{name}\"."

let read (element: XElement) =
    let name = attribute "type" element
    let stringCount = intAttribute "strings" element

    if stringCount < 1 then
        fail $"The project file has an arrangement with %i{stringCount} strings."

    let offsets =
        if name = "CUSTOM" then
            let custom = readCustomOffsets stringCount element
            let missingStrings = max 0 (StandardStringCount - stringCount)
            Array.append custom (Array.create missingStrings (Array.last custom))
        else
            getNamedOffsets stringCount name

    { StringCount = stringCount
      Offsets = offsets
      IsStandard = name.EndsWith("_STANDARD") }
