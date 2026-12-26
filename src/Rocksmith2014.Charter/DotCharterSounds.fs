/// Rewrites the notes and chords of a DotCharter project, so that they can be read like the ones from Charter.
module internal Rocksmith2014.Charter.DotCharterSounds

open System.Xml.Linq
open ProjectXml
open SoundReader

[<Literal>]
let private MinVibratoStrength = 80

/// A chord is shown with its notes again after a pause this long, in milliseconds.
[<Literal>]
let private LongPause = 10_000.0

[<Literal>]
let private OctaveFrets = 12

let private mark name element = setValue name "T" element

/// The game has no pick scrapes. An ignored tapped slide with tremolo sounds like one and is not scored.
let private rewritePickScrape fret note =
    if not (hasAttribute "slideTo" note) || tryIntAttribute "slideTo" note = Some fret then
        setValue "slideTo" (if fret > OctaveFrets then fret - OctaveFrets else fret + OctaveFrets) note

    setValue "hopo" "TAP" note
    [ "tremolo"; "unpitchedSlide"; "ignore" ] |> List.iter (fun name -> mark name note)
    remove "mute" note

let private rewriteMarks fret (sound: XElement) =
    if hasAttribute "slideIn" sound then
        let position = sound.AncestorsAndSelf() |> Seq.pick (tryAttribute "p")
        fail $"The project has a slide into a note at position %s{position}. These can't be imported yet. Use the XML files that DotCharter exports instead."

    if isSet "staccato" sound then mark "accent" sound
    if isSet "leftHandTap" sound && not (hasAttribute "hopo" sound) then setValue "hopo" "HAMMER_ON" sound

    if isSet "vibrato" sound then
        let strength = tryIntAttribute "vibratoStrength" sound |> Option.defaultValue 0
        setValue "vibratoStrength" (max MinVibratoStrength strength) sound

    if isSet "pickScrape" sound then rewritePickScrape (fret sound) sound

let private rewriteSoundMarks (templates: XElement array) sound =
    if isChord sound then
        let chordNotes = getChordNotes sound
        let isScrape = not chordNotes.IsEmpty && List.forall (isSet "pickScrape") chordNotes
        let template = Array.tryItem (intAttribute "templateId" sound) templates

        let tryGetValue (read: XElement -> ChordTemplates.StringValue array) chordNote =
            template
            |> Option.bind (read >> Array.tryFind (fun x -> x.String = intAttribute "string" chordNote))
            |> Option.map (fun x -> x.Value)

        let getFret = tryGetValue ChordTemplates.readFrets >> Option.defaultValue 0

        let addFinger chordNote =
            tryGetValue ChordTemplates.readFingers chordNote
            |> Option.iter (fun finger -> setValue "leftHand" finger chordNote)

        chordNotes |> List.iter addFinger
        chordNotes |> List.iter (rewriteMarks getFret)
        if isScrape then mark "ignore" sound

    rewriteMarks (intAttribute "fret") sound

/// The game can't link a note to a chord, so chords after a linked note are split into notes.
let private splitLinkedChords beats sounds =
    let linkEnds =
        sounds
        |> List.collect (fun sound -> if isChord sound then getChordNotes sound else [ sound ])
        |> List.filter (isSet "linkNext")
        |> List.map (fun note -> attribute "string" note, int (endTime beats note))
        |> set

    for chord in List.filter isChord sounds do
        let time = int (startTime beats chord)

        if getChordNotes chord |> List.exists (fun note -> linkEnds.Contains(attribute "string" note, time)) then
            mark "splitIntoNotes" chord

/// The chord box of a repeated chord can't show techniques or marks on single strings.
let private isPlain chord =
    let chordNotes = getChordNotes chord
    let mutes = chordNotes |> List.map (fun note -> tryAttribute "mute" note)

    let needsNotes note =
        List.exists (fun name -> isSet name note) [ "linkNext"; "vibrato"; "tremolo"; "expSus" ]
        || List.exists (fun name -> hasAttribute name note) [ "slideTo"; "hopo"; "harmonic"; "bassPicking"; "bendValues" ]
        || List.exists (fun name -> isSet name note && not (isSet name chord)) [ "accent"; "ignore" ]

    chordNotes.Length > 1
    && (List.distinct mutes).Length = 1
    && not (List.exists needsNotes chordNotes)
    && not (isSet "crazy" chord)

let private isSlide sound = getChordNotes sound |> List.exists (hasAttribute "slideTo")

/// DotCharter has other rules than Charter for the chords that are shown without their notes.
let private markRepeatedChords beats handShapes sounds =
    let isRepeated chord previousChord previousSound =
        let time = startTime beats chord
        let handShape = handShapes |> List.tryFind (fun shape -> startTime beats shape <= time && time < endTime beats shape)

        let followsPreviousChord =
            match handShape with
            | Some shape ->
                startTime beats shape <= startTime beats previousChord
            | None ->
                let previousEnd = getChordNotes previousChord |> List.map (endTime beats) |> List.fold max 0.0
                obj.ReferenceEquals(previousChord, previousSound) && time <= previousEnd + LongPause

        followsPreviousChord
        && attribute "templateId" chord = attribute "templateId" previousChord
        && isPlain chord
        && not (isSlide previousSound)

    let mutable previousChord = None
    let mutable previousSound = None

    for sound in sounds do
        if isChord sound && not (isSet "splitIntoNotes" sound) then
            match previousChord, previousSound with
            | Some chord, Some previousSound when isRepeated sound chord previousSound -> mark "forceNoNotes" sound
            | _ -> mark "forceNotes" sound

            previousChord <- Some sound

        previousSound <- Some sound

let rewrite beats templates handShapes sounds =
    sounds |> List.iter (rewriteSoundMarks templates)
    markRepeatedChords beats handShapes sounds
    splitLinkedChords beats sounds

    for chord in sounds |> List.filter (isSet "splitIntoNotes") do
        remove "forceNoNotes" chord
        if isSet "accent" chord then getChordNotes chord |> List.iter (mark "accent")
