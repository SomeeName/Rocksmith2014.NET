/// Reads the notes and chords of a difficulty level.
module internal Rocksmith2014.Charter.SoundReader

open System.Xml.Linq
open FlagBuilder
open Rocksmith2014.XML
open ProjectXml

[<Literal>]
let private HighestPlayableFret = 22

/// The game does not support bends of more than three semitones.
[<Literal>]
let private MaxBendStep = 3m

/// DotCharter also exports bends of up to six semitones.
[<Literal>]
let private MaxDotCharterBendStep = 6m

let isChord (sound: XElement) =
    sound.Name.LocalName = "soundChord" || isSet "chord" sound

let getChordNotes (chord: XElement) = List.ofSeq (chord.Elements("chordNote"))

let private readBendValues beats note =
    let maxStep = if isFromDotCharter note then MaxDotCharterBendStep else MaxBendStep

    match tryAttribute "bendValues" note with
    | None | Some "" ->
        Array.empty
    | Some values ->
        values.Split(';')
        |> Array.map (fun value ->
            match value.Split('=') with
            | [| position; step |] ->
                int (parsePosition beats position), min maxStep (parseDecimal "bendValues" step)
            | _ ->
                fail $"The project file has an invalid bend: \"%s{value}\".")

let private readNoteMask fret note =
    let has name value = tryAttribute name note = Some value

    flags {
        if isSet "linkNext" note then NoteMask.LinkNext
        if isSet "accent" note then NoteMask.Accent
        if isSet "tremolo" note then NoteMask.Tremolo
        if isSet "ignore" note || fret > HighestPlayableFret then NoteMask.Ignore
        if has "mute" "FULL" then NoteMask.FretHandMute
        if has "mute" "PALM" then NoteMask.PalmMute
        if has "pickDirection" "UP" then NoteMask.PickDirection
        if has "hopo" "HAMMER_ON" then NoteMask.HammerOn
        if has "hopo" "PULL_OFF" then NoteMask.PullOff
        if has "harmonic" "NORMAL" then NoteMask.Harmonic
        if has "harmonic" "PINCH" then NoteMask.PinchHarmonic
        if has "bassPicking" "SLAP" then NoteMask.Slap
        if has "bassPicking" "POP" then NoteMask.Pluck
    }

let private readNote beats time fret (element: XElement) =
    let note =
        Note(
            Time = time,
            Sustain = max 0 (int (endTime beats element) - time),
            String = sbyte (intAttribute "string" element),
            Fret = sbyte fret,
            Mask = readNoteMask fret element
        )

    if isSet "vibrato" element then
        note.Vibrato <- tryIntAttribute "vibratoStrength" element |> Option.defaultValue 1 |> byte

    if tryAttribute "hopo" element = Some "TAP" then note.Tap <- 1y

    tryIntAttribute "leftHand" element |> Option.iter (fun finger -> note.LeftHand <- sbyte finger)

    match tryIntAttribute "slideTo" element with
    | Some slideTo when isSet "unpitchedSlide" element -> note.SlideUnpitchTo <- sbyte slideTo
    | Some slideTo -> note.SlideTo <- sbyte slideTo
    | None -> ()

    let bendValues = readBendValues beats element

    // A bend that never leaves zero is not a bend
    if bendValues |> Array.exists (fun (_, step) -> step <> 0m) then
        let highestStep = bendValues |> Array.map snd |> Array.max
        let maxBend = if isFromDotCharter element then highestStep else highestStep |> truncate |> max 1m
        note.MaxBend <- float32 maxBend
        note.BendValues <- bendValues |> Array.map (fun (time, step) -> BendValue(time, float32 step)) |> ResizeArray

    note

/// Techniques that the game only shows when the chord has chord notes.
let private needsChordNotes beats chordTime chordNote =
    [ "linkNext"; "tremolo"; "vibrato"; "slideTo"; "bendValues" ]
    |> List.exists (fun name -> (tryAttribute name chordNote).IsSome)
    || endTime beats chordNote > chordTime

let private hasTechnique chordNote =
    [ "mute"; "hopo"; "harmonic" ]
    |> List.exists (fun name -> (tryAttribute name chordNote).IsSome)

let private allHaveMute mute chordNotes =
    chordNotes |> List.forall (fun chordNote -> tryAttribute "mute" chordNote = Some mute)

type private PreviousChord = { Time: float; TemplateId: int }

type LevelReader(beats: Beat array, templates: ChordTemplate array, handShapes: XElement list) =
    let handShapes =
        handShapes
        |> List.map (fun handShape ->
            { Time = startTime beats handShape
              TemplateId = intAttribute "templateId" handShape })

    let notes = ResizeArray<Note>()
    let chords = ResizeArray<Chord>()

    // Muted chords are left out
    let mutable previousChord: PreviousChord option = None

    /// The first chord in a hand shape is shown with its notes, repeats of it as a box.
    let isRepeated time templateId =
        match handShapes |> List.tryFindBack (fun handShape -> handShape.Time <= time), previousChord with
        | Some handShape, Some previous ->
            handShape.TemplateId = templateId
            && previous.TemplateId = templateId
            && previous.Time >= handShape.Time
        | _ ->
            false

    let shouldShowNotes time templateId chord chordNotes =
        if isSet "forceNoNotes" chord then
            false
        elif isSet "forceNotes" chord || isSet "splitIntoNotes" chord then
            true
        elif List.exists (needsChordNotes beats time) chordNotes then
            true
        elif allHaveMute "FULL" chordNotes then
            false
        else
            not (isRepeated time templateId)
            || (List.exists hasTechnique chordNotes && not (allHaveMute "PALM" chordNotes))

    let readChordNotes time (template: ChordTemplate) chord chordNotes =
        chordNotes
        |> List.sortBy (intAttribute "string")
        |> List.choose (fun chordNote ->
            match Array.tryItem (intAttribute "string" chordNote) template.Frets with
            | Some fret when fret >= 0y ->
                let note = readNote beats time (int fret) chordNote
                note.IsIgnore <- note.IsIgnore || isSet "ignore" chord
                Some note
            | _ ->
                None)
        |> ResizeArray

    let readChord (element: XElement) =
        let time = startTime beats element
        let templateId = intAttribute "templateId" element
        let chordNotes = getChordNotes element

        let template =
            match Array.tryItem templateId templates with
            | Some template -> template
            | None -> fail $"The project file has a chord with the unknown chord template %i{templateId}."

        let showNotes = shouldShowNotes time templateId element chordNotes
        let hasMute mute = (not showNotes || isFromDotCharter element) && not chordNotes.IsEmpty && allHaveMute mute chordNotes

        if not (allHaveMute "FULL" chordNotes) then
            previousChord <- Some { Time = time; TemplateId = templateId }

        if not (isSet "splitIntoNotes" element) then
            let mask =
                flags {
                    if isSet "accent" element then ChordMask.Accent
                    if List.exists (isSet "linkNext") chordNotes then ChordMask.LinkNext
                    if isSet "ignore" element || Array.exists (fun fret -> int fret > HighestPlayableFret) template.Frets then
                        ChordMask.Ignore
                    if hasMute "FULL" then ChordMask.FretHandMute
                    if hasMute "PALM" then ChordMask.PalmMute
                }

            let chord = Chord(Time = int time, ChordId = int16 templateId, Mask = mask)

            if showNotes then
                chord.ChordNotes <- readChordNotes (int time) template element chordNotes

            chords.Add chord
        elif showNotes then
            notes.AddRange(readChordNotes (int time) template element chordNotes)

    member _.ReadSounds(sounds: XElement list) =
        for sound in sounds do
            if isChord sound then
                readChord sound
            else
                notes.Add(readNote beats (int (startTime beats sound)) (intAttribute "fret" sound) sound)

        notes, chords

/// Makes the reader add the notes of the chord instead of the chord.
let splitChord chord =
    mark "splitIntoNotes" chord
    remove "forceNoNotes" chord
    if isSet "accent" chord then getChordNotes chord |> List.iter (mark "accent")

/// The game can't link a note to a chord, so chords after a linked note are split into notes.
let private splitLinkedChords beats sounds =
    let linkEnds =
        sounds
        |> List.collect (fun sound -> if isChord sound then getChordNotes sound else [ sound ])
        |> List.filter (isSet "linkNext")
        |> List.map (fun note -> attribute "string" note, int (endTime beats note))
        |> set

    // Chords that are already split can have other marks on purpose
    for chord in sounds |> List.filter (fun sound -> isChord sound && not (isSet "splitIntoNotes" sound)) do
        let time = int (startTime beats chord)

        if getChordNotes chord |> List.exists (fun note -> linkEnds.Contains(attribute "string" note, time)) then
            splitChord chord

let readLevel beats templates difficulty (level: XElement) =
    let handShapeElements = listItems "handShapes" level
    let sounds = listItems "sounds" level

    splitLinkedChords beats sounds

    let notes, chords = LevelReader(beats, templates, handShapeElements).ReadSounds(sounds)

    let anchors =
        listItems "anchors" level
        |> List.map (fun anchor ->
            let width = tryIntAttribute "width" anchor |> Option.defaultValue 4
            Anchor(sbyte (intAttribute "fret" anchor), int (startTime beats anchor), sbyte width))

    let handShapes =
        handShapeElements
        |> List.map (fun handShape ->
            HandShape(
                int16 (intAttribute "templateId" handShape),
                int (startTime beats handShape),
                int (endTime beats handShape)
            ))

    Level(sbyte difficulty, notes, chords, ResizeArray anchors, ResizeArray handShapes)
