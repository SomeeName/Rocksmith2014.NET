/// Reads the sections, events and phrases of an arrangement.
module internal Rocksmith2014.Charter.StructureReader

open System
open System.Collections.Generic
open System.Xml.Linq
open Rocksmith2014.XML
open ProjectXml

let private sectionNames =
    Map [
        "NO_GUITAR", "noguitar"
        "INTRO", "intro"
        "PRE_VERSE", "preverse"
        "VERSE", "verse"
        "POST_VERSE", "postvs"
        "MODULATED_VERSE", "modverse"
        "PRE_CHORUS", "prechorus"
        "CHORUS", "chorus"
        "POST_CHORUS", "postchorus"
        "MODULATED_CHORUS", "modchorus"
        "HOOK", "hook"
        "PRE_BRIDGE", "prebrdg"
        "BRIDGE", "bridge"
        "POST_BRIDGE", "postbrdg"
        "SOLO", "solo"
        "OUTRO", "outro"
        "AMBIENT", "ambient"
        "BREAKDOWN", "breakdown"
        "INTERLUDE", "interlude"
        "TRANSITION", "transition"
        "RIFF", "riff"
        "FADE_IN", "fadein"
        "FADE_OUT", "fadeout"
        "BUILDUP", "buildup"
        "VARIATION", "variation"
        "HEAD", "head"
        "MODULATED_BRIDGE", "modbridge"
        "MELODY", "melody"
        "VAMP", "vamp"
        "SILENCE", "silence"
        "TAPPING", "tapping"
    ]

let private eventCodes =
    Map [
        "HIGH_PITCH_TICK", "B0"
        "LOW_PITCH_TICK", "B1"
        "CROWD_WAVING_HANDS", "e0"
        "CROWD_HAPPY", "e1"
        "CROWD_VERY_HAPPY", "e2"
        "CROWD_APPLAUSE", "E3"
        "CROWD_CRITIQUE_APPLAUSE", "D3"
        "END_CROWD_APPLAUSE", "E13"
    ]

/// Projects saved by other programs can have the names that are used in the game.
let private getGameName kind (names: Map<string, string>) name =
    match Map.tryFind name names with
    | Some gameName -> gameName
    | None when Map.exists (fun _ gameName -> gameName = name) names -> name
    | None -> fail $"The project file has an unknown %s{kind}: \"%s{name}\"."

let readSections beats eventPoints =
    let counts = Dictionary<string, int16>()

    eventPoints
    |> List.choose (fun point ->
        tryAttribute "section" point
        |> Option.map (fun section ->
            let name = getGameName "section" sectionNames section
            counts[name] <- counts.GetValueOrDefault(name) + 1s
            Section(name, int (startTime beats point), counts[name])))
    |> ResizeArray

let readEvents beats arrangement eventPoints =
    let events =
        eventPoints
        |> List.collect (fun point ->
            tryAttribute "events" point
            |> Option.map (fun events -> events.Split(',', StringSplitOptions.RemoveEmptyEntries))
            |> Option.defaultValue Array.empty
            // Time signatures are created from the beats
            |> Array.filter (fun event -> not (event.StartsWith "TS:"))
            |> Array.map (fun event -> Event(getGameName "event" eventCodes event, int (startTime beats point)))
            |> List.ofArray)

    let isChanged (previous: Beat) (beat: Beat) =
        previous.BeatsInMeasure <> beat.BeatsInMeasure
        || (isFromDotCharter arrangement && previous.NoteValue <> beat.NoteValue)

    let timeSignatures =
        beats
        |> Array.mapi (fun i beat ->
            if i = 0 || isChanged beats[i - 1] beat then
                Some(Event($"TS:%s{beat.BeatsInMeasure}/%s{beat.NoteValue}", int beat.Time))
            else
                None)
        |> Array.choose id
        |> List.ofArray

    events @ timeSignatures
    |> List.sortBy (fun event -> event.Time)
    |> ResizeArray

/// The song starts to scroll at the "COUNT" phrase, one measure before the first phrase.
let private getCountTime (beats: Beat array) firstPhraseTime =
    let rec findMeasureStart beat =
        if beat <= 0 || beats[beat].IsMeasureStart then max beat 0 else findMeasureStart (beat - 1)

    match firstPhraseTime with
    | None ->
        int beats[0].Time
    | Some time ->
        let firstPhraseBeat = beats |> Array.tryFindIndexBack (fun beat -> beat.Time <= time) |> Option.defaultValue 0
        int beats[findMeasureStart (findMeasureStart firstPhraseBeat - 1)].Time

/// The song ends one measure after the last "no guitar" section starts, or at the last beat.
let private getEndTime (beats: Beat array) (eventPoints: XElement list) =
    let last = beats.Length - 1

    let rec findMeasureStart beat =
        if beat >= last || beats[beat].IsMeasureStart then min beat last else findMeasureStart (beat + 1)

    match List.tryLast eventPoints with
    | Some point when tryAttribute "section" point |> Option.exists (fun s -> getGameName "section" sectionNames s = "noguitar") ->
        let time = startTime beats point
        let sectionBeat = beats |> Array.tryFindIndex (fun beat -> beat.Time >= time) |> Option.defaultValue last
        int beats[findMeasureStart (findMeasureStart sectionBeat + 1)].Time
    | _ ->
        int beats[last].Time

/// Returns the levels that are played in score attack.
let private getHeroLevels maxDifficulty =
    // The game can crash when these are different for a phrase with two levels
    if maxDifficulty = 1uy then
        HeroLevels(1uy, 1uy, 1uy)
    else
        HeroLevels(maxDifficulty / 4uy, maxDifficulty / 2uy, maxDifficulty)

let addPhrases beats (arrangement: XElement) eventPoints (converted: InstrumentalArrangement) =
    let phrases = converted.Phrases
    let iterations = converted.PhraseIterations

    for phrase in listItems "phrases" arrangement do
        let maxDifficulty = tryIntAttribute "maxDifficulty" phrase |> Option.defaultValue 0
        let mask = if isSet "solo" phrase then PhraseMask.Solo else PhraseMask.None
        phrases.Add(Phrase(attribute "name" phrase, byte maxDifficulty, mask))

    let getPhraseId name =
        match phrases.FindIndex(fun phrase -> phrase.Name = name) with
        | -1 ->
            phrases.Add(Phrase(name, 0uy, PhraseMask.None))
            phrases.Count - 1
        | index ->
            index

    let phrasePoints = eventPoints |> List.filter (fun point -> (tryAttribute "phrase" point).IsSome)

    for point in phrasePoints do
        iterations.Add(PhraseIteration(int (startTime beats point), getPhraseId (attribute "phrase" point)))

    // The game needs these phrases, but they are optional in a project
    let addIfMissing name time =
        if not (iterations.Exists(fun iteration -> phrases[iteration.PhraseId].Name = name)) then
            let index =
                match iterations.FindIndex(fun iteration -> iteration.Time >= time) with
                | -1 -> iterations.Count
                | index -> index

            iterations.Insert(index, PhraseIteration(time, getPhraseId name))

    addIfMissing "COUNT" (getCountTime beats (List.tryHead phrasePoints |> Option.map (startTime beats)))
    addIfMissing "END" (getEndTime beats eventPoints)

    if isFromDotCharter arrangement then
        for iteration in iterations do
            iteration.HeroLevels <- getHeroLevels phrases[iteration.PhraseId].MaxDifficulty
