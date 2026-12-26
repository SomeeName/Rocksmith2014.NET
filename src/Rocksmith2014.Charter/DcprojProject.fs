/// Projects with the extension .dcproj have the format of Charter with additions.
/// This rewrites the additions, so that the project can be read in the same way as one from Charter.
module internal Rocksmith2014.Charter.DcprojProject

open System
open System.Xml.Linq
open ProjectXml

/// Shorter syllables are extended to an eighth of a beat.
[<Literal>]
let private ShortestSyllable = 8L

let private addEventPoint position name value (arrangement: XElement) =
    let list =
        match arrangement.Element "eventPoints" with
        | null ->
            let list = XElement(XName.Get "eventPoints")
            arrangement.Add list
            list
        | list ->
            list

    let point = XElement(XName.Get "eventPoint")
    setValue "p" position point
    setValue name value point
    list.Add point

/// The phrases can also be saved in a list of their own, which is used first.
let private addPhraseIterations arrangement =
    let phrases = listItems "phrases" arrangement |> List.map (attribute "name") |> Array.ofList

    for iteration in listItems "dcPhraseIterations" arrangement do
        let position = attribute "p" iteration
        let id = intAttribute "id" iteration

        match Array.tryItem id phrases with
        | Some name ->
            listItems "eventPoints" arrangement
            |> List.filter (fun point -> attribute "p" point = position)
            |> List.iter (remove "phrase")

            addEventPoint position "phrase" name arrangement
        | None ->
            fail $"The project file has a phrase with an unknown number: %i{id}."

/// Returns the number of the first beat after the last note.
let private getFinalBeat (beats: Beat array) arrangement =
    let ends =
        listItems "levels" arrangement
        |> List.collect (listItems "sounds")
        |> List.collect (fun sound -> if SoundReader.isChord sound then SoundReader.getChordNotes sound else [ sound ])
        |> List.map (endTime beats)

    match ends with
    | [] -> beats.Length - 1
    | ends ->
        let lastEnd = List.max ends
        beats |> Array.tryFindIndex (fun beat -> beat.Time > lastEnd) |> Option.defaultValue (beats.Length - 1)

/// The start and end phrases and the last section can be missing in the project.
let private addStartAndEnd beats arrangement =
    let points = listItems "eventPoints" arrangement
    let finalBeat = getFinalBeat beats arrangement

    let add (beat: int) name value =
        addEventPoint $"%i{beat} 0/1" name value arrangement

    let isMissing phrase =
        points
        |> List.choose (tryAttribute "phrase")
        |> List.forall (fun name -> not (String.equalsIgnoreCase phrase name))

    if isMissing "COUNT" then add 0 "phrase" "COUNT"
    if isMissing "END" then add finalBeat "phrase" "END"

    let sections = points |> List.filter (hasAttribute "section")

    let isLastSectionMissing =
        not sections.IsEmpty
        && sections |> List.forall (fun point ->
            attribute "section" point <> "noguitar" && int (startTime beats point) <> int beats[finalBeat].Time)

    if isLastSectionMissing then add finalBeat "section" "noguitar"

/// The saved difficulty of a phrase can be lower than the number of its levels.
let private updateDifficulties beats arrangement =
    let levels = listItems "levels" arrangement

    let points =
        listItems "eventPoints" arrangement
        |> List.filter (hasAttribute "phrase")
        |> List.map (fun point -> attribute "phrase" point, startTime beats point)

    let ranges = List.zip points (List.tail (List.map snd points) @ [ Double.PositiveInfinity ])

    let getContent startTime' endTime' level =
        listItems "sounds" level
        |> List.filter (fun item -> startTime beats item >= startTime' && startTime beats item < endTime')
        |> List.map string

    for phrase in listItems "phrases" arrangement do
        let highestLevel =
            [ for (name, start), finish in ranges do
                  if name = attribute "name" phrase then
                      yield!
                          levels
                          |> List.map (getContent start finish)
                          |> List.pairwise
                          |> List.mapi (fun i (lower, higher) -> if higher.IsEmpty || lower = higher then 0 else i + 1) ]
            |> List.fold max 0

        let saved = tryIntAttribute "maxDifficulty" phrase |> Option.defaultValue 0
        setValue "maxDifficulty" (max saved highestLevel) phrase

/// Semitones between the strings of a guitar and of a bass with the same number, for basses with more than four strings.
let private extendedBassDifferences = [| 5; 5; 5; 5; 4; 4 |]

let private rewriteTuning arrangement =
    match (arrangement: XElement).Element "tuning" with
    | null -> ()
    | tuning ->
        let hasValues = tryAttribute "tuningValues" tuning |> Option.exists (not << String.IsNullOrEmpty)

        if attribute "type" tuning = "CUSTOM" && not hasValues then
            fail "The project file has an arrangement with an unknown tuning."

        let stringCount = intAttribute "strings" tuning

        if tryAttribute "type" arrangement = Some "Bass" && stringCount > 4 then
            let count = min stringCount extendedBassDifferences.Length
            let offsets = (Tunings.read tuning).Offsets |> Array.truncate count
            let converted = Array.map2 (+) offsets (Array.truncate count extendedBassDifferences)
            setValue "type" "CUSTOM" tuning
            setValue "tuningValues" (String.Join(",", converted)) tuning

let private rewriteLevel beats templates level =
    [ "sounds"; "handShapes"; "anchors" ] |> List.iter (fun name -> sortByTime beats name level)

    // Hand shapes without a chord are only used inside the chart editor
    for handShape in listItems "handShapes" level do
        if not (hasAttribute "templateId" handShape) then handShape.Remove()

    DcprojSounds.rewrite beats templates (listItems "handShapes" level) (listItems "sounds" level)

let private rewriteChordName template =
    let name = tryAttribute "chordName" template |> Option.defaultValue ""

    if name.EndsWith(ChordTemplates.NopSuffix, StringComparison.Ordinal) then
        setValue "chordName" (name.Remove(name.Length - ChordTemplates.NopSuffix.Length)) template
        setValue "nop" "T" template

    // Names of two notes would only be in the way in the game
    if (ChordTemplates.readFrets template).Length = 2 then remove "chordName" template

/// The arrangements can also use the name of a tone or another case, but the key is needed.
let private getToneKey (tones: (string * string) list) name =
    let isSame (other: string) = String.equalsIgnoreCase (other.Trim()) ((name: string).Trim())

    tones
    |> List.tryFind (fun (key, _) -> key = name)
    |> Option.orElse (tones |> List.tryFind (fun (key, _) -> isSame key))
    |> Option.orElse (tones |> List.tryFind (fun (_, toneName) -> isSame toneName))
    |> Option.map fst
    |> Option.defaultValue name

/// The attribute has two possible names.
let private tryChangedTone change =
    tryAttribute "tone" change |> Option.orElse (tryAttribute "toneName" change)

let private rewriteTones tones arrangement =
    let changes = listItems "toneChanges" arrangement

    for change in changes do
        tryChangedTone change
        |> Option.iter (fun name -> setValue "tone" (getToneKey tones name) change)

    let tryName name = tryAttribute name arrangement |> Option.bind Option.ofString

    tryName "toneBase"
    |> Option.orElse (tryName "startingTone")
    |> Option.map (getToneKey tones)
    |> Option.orElse (List.tryPick tryChangedTone changes)
    |> Option.iter (fun tone -> setValue "baseTone" tone arrangement)

let private rewriteArrangement beats tones arrangement =
    rewriteTuning arrangement

    listItems "chordTemplates" arrangement |> List.iter rewriteChordName

    let templates = listItems "chordTemplates" arrangement |> Array.ofList
    listItems "levels" arrangement |> List.iter (rewriteLevel beats templates)

    addPhraseIterations arrangement
    addStartAndEnd beats arrangement
    sortByTime beats "eventPoints" arrangement
    sortByTime beats "toneChanges" arrangement

    if (listItems "levels" arrangement).Length > 1 then
        updateDifficulties beats arrangement

    rewriteTones tones arrangement

/// Replaces characters that the font of the game does not have.
let private replaceCharacters (text: string) =
    text.Replace('‘', '\'').Replace('’', '\'').Replace('“', '"').Replace('”', '"').Replace("…", "...").TrimEnd()

let private extendShortSyllable beats vocal =
    if int (endTime beats vocal) <= int (startTime beats vocal) then
        match (attribute "p" vocal).Split(' ', '/') |> Array.map tryParseInt64 with
        | [| (true, beat); (true, numerator); (true, denominator) |] ->
            let position = $"%i{beat} %i{numerator * ShortestSyllable + denominator}/%i{denominator * ShortestSyllable}"
            setValue "ep" position vocal
        | _ ->
            ()

let private rewriteVocals beats (path: XElement) =
    let syllables = listItems "vocals" path

    // Counts how many syllables a line has
    let lineEnds =
        listItems "dcPhrases" path
        |> List.map (intAttribute "n")
        |> List.scan (+) 0
        |> List.tail

    let isLineEnd =
        if List.tryLast lineEnds = Some syllables.Length then
            fun i _ -> List.contains (i + 1) lineEnds
        else
            fun i syllable ->
                i = syllables.Length - 1
                || tryAttribute "flag" syllable = Some "PHRASE_END"
                || isSet "dcPhraseEnd" syllable

    // Syllables without text are left out, so the line ends with the last one that has text
    let mutable lastInLine = None

    for i, syllable in List.indexed syllables do
        let endsLine = isLineEnd i syllable

        match attribute "text" syllable |> replaceCharacters with
        | "" ->
            syllable.Remove()
        | text ->
            setValue "text" text syllable
            if tryAttribute "flag" syllable = Some "PHRASE_END" then remove "flag" syllable
            extendShortSyllable beats syllable
            lastInLine <- Some syllable

        if endsLine then
            Option.iter (setValue "flag" "PHRASE_END") lastInLine
            lastInLine <- None

let private checkCanBeExported (project: XElement) =
    let isSourceSet (element: XElement) = not (String.IsNullOrWhiteSpace element.Value)

    if Seq.exists isSourceSet (Seq.append (project.Elements "dcProvenance") (project.Descendants "dcArrangementProvenance")) then
        fail "The chart in this project was made for playing in the chart editor only and can't be used for a DLC."

/// Changes the project into the form that Charter would save.
let rewrite beats (project: XElement) =
    checkCanBeExported project

    // Vocal arrangements have no notes, the vocals are saved in a list of their own
    for arrangement in listItems "arrangements" project do
        if tryAttribute "type" arrangement = Some "Vocal" || isSet "ignore" arrangement then arrangement.Remove()

    let tones =
        listItems "dcToneDefinitions" project
        |> List.map (fun tone -> attribute "key" tone, tryAttribute "name" tone |> Option.defaultValue "")

    listItems "arrangements" project |> List.iter (rewriteArrangement beats tones)
    listItems "vocalPaths" project |> List.iter (rewriteVocals beats)
