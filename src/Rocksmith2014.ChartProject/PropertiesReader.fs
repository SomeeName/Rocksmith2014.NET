/// Finds the techniques that are used in an arrangement.
module internal Rocksmith2014.ChartProject.PropertiesReader

open System.Xml.Linq
open Rocksmith2014.XML
open ProjectXml
open Tunings
open ChordTemplates

/// Semitones from one string to the next on a nine string guitar, starting from the lowest string.
let private stringIntervals = [| 5; 5; 5; 5; 5; 5; 4; 5 |]

let private getPitch (tuning: ChartTuning) { String = string; Value = fret } =
    let missingLowStrings = stringIntervals.Length + 1 - tuning.Offsets.Length
    Array.sum (Array.truncate (missingLowStrings + string) stringIntervals) + tuning.Offsets[string] + fret

/// Root and fifth on two neighboring strings, or root, fifth and octave on three.
let private isPowerChord tuning frets =
    let areNeighbors = frets |> Array.pairwise |> Array.forall (fun (a, b) -> b.String = a.String + 1)

    let intervals =
        frets
        |> Array.map (fun fret -> getPitch tuning fret - getPitch tuning frets[0])

    areNeighbors && (intervals = [| 0; 7 |] || intervals = [| 0; 7; 12 |])

let private hasPowerChordWithShape tuning shape chords =
    chords
    |> List.exists (fun frets ->
        isPowerChord tuning frets
        && Array.truncate frets.Length shape = Array.map (fun fret -> fret.Value - frets[0].Value) frets)

let private isBarre fingers =
    fingers |> Array.countBy (fun finger -> finger.Value) |> Array.exists (fun (_, count) -> count > 1)

let read (tuning: ChartTuning) (arrangement: XElement) =
    let arrangementType = tryAttribute "type" arrangement
    let subtype = tryAttribute "subtype" arrangement |> Option.defaultValue "MAIN"
    let isBass = arrangementType = Some "Bass" || tuning.StringCount < 6
    let isPicked = isSet "pickedBass" arrangement

    let templates = listItems "chordTemplates" arrangement
    let chords = List.map readFrets templates

    let sounds = listItems "levels" arrangement |> List.collect (listItems "sounds")
    let notes = sounds |> List.filter (not << SoundReader.isChord)
    let chordNotes = sounds |> List.collect (fun sound -> List.ofSeq (sound.Elements("chordNote")))
    let allNotes = notes @ chordNotes

    let has name = allNotes |> List.exists (fun note -> (tryAttribute name note).IsSome)
    let hasValue name value = allNotes |> List.exists (fun note -> tryAttribute name note = Some value)

    let hasSlide isUnpitched =
        allNotes
        |> List.exists (fun note -> (tryAttribute "slideTo" note).IsSome && isSet "unpitchedSlide" note = isUnpitched)

    let hasSustain (note: XElement) =
        let start = if note.Name.LocalName = "chordNote" then note.Parent else note
        attribute "ep" note <> attribute "p" start

    // Properties that the user can set in .dcproj projects
    let isStored name =
        match arrangement.Element "dcArrangementProperties" with
        | null -> false
        | properties -> tryAttribute name properties = Some "1"

    let hasStoredPath = List.exists isStored [ "pathLead"; "pathRhythm"; "pathBass" ]

    let isPath storedName typeName =
        if hasStoredPath then isStored storedName else arrangementType = Some typeName

    let isFingerPicked storedName =
        if isDcproj arrangement then isStored storedName else isBass && not isPicked

    ArrangementProperties(
        Represent = (subtype = "MAIN"),
        BonusArrangement = (subtype = "BONUS"),
        StandardTuning = tuning.IsStandard,
        BarreChords = List.exists (readFingers >> isBarre) templates,
        PowerChords = hasPowerChordWithShape tuning [| 0; 2; 2 |] chords,
        DropDPower = hasPowerChordWithShape tuning [| 0; 0; 0 |] chords,
        OpenChords = List.exists (Array.exists (fun fret -> fret.Value = 0)) chords,
        DoubleStops = List.exists (fun (frets: StringValue array) -> frets.Length = 2) chords,
        PalmMutes = hasValue "mute" "PALM",
        FretHandMutes = hasValue "mute" "FULL",
        Harmonics = hasValue "harmonic" "NORMAL",
        PinchHarmonics = hasValue "harmonic" "PINCH",
        Hopo = (hasValue "hopo" "HAMMER_ON" || hasValue "hopo" "PULL_OFF"),
        Tapping = hasValue "hopo" "TAP",
        Tremolo = has "tremolo",
        Slides = hasSlide false,
        UnpitchedSlides = hasSlide true,
        Bends = has "bendValues",
        Vibrato = has "vibrato",
        SlapPop = has "bassPicking",
        Sustain = List.exists hasSustain allNotes,
        FingerPicking = isFingerPicked "fingerPicking",
        TwoFingerPicking = isFingerPicked "twoFingerPicking",
        BassPick = (isBass && isPicked),
        PathLead = isPath "pathLead" "Lead",
        PathRhythm = isPath "pathRhythm" "Rhythm",
        PathBass = isPath "pathBass" "Bass"
    )
