/// Converts an arrangement of a project into the format that is used in Rocksmith XML files.
module internal Rocksmith2014.ChartProject.ArrangementReader

open System.Xml.Linq
open Rocksmith2014.XML
open ProjectXml

[<Literal>]
let private MaxTones = 4

let private convertBeats beats =
    let measures = beats |> Array.scan (fun measure beat -> if beat.IsMeasureStart then measure + 1s else measure) 0s

    beats
    |> Array.mapi (fun i beat -> Ebeat(int beat.Time, if beat.IsMeasureStart then measures[i + 1] else -1s))
    |> ResizeArray

let private addTones beats (arrangement: XElement) (tones: ToneInfo) =
    let changes =
        listItems "toneChanges" arrangement
        |> List.map (fun change ->
            let name = tryAttribute "tone" change |> Option.orElse (tryAttribute "toneName" change)
            Option.defaultValue "" name, int (startTime beats change))

    let baseTone =
        tryAttribute "baseTone" arrangement
        |> Option.orElse (tryAttribute "startingTone" arrangement)

    let names =
        changes
        |> List.map fst
        |> List.distinct
        |> List.sortBy (fun name -> Some name <> baseTone)
        |> List.truncate MaxTones

    tones.BaseToneName <- Option.toObj baseTone
    names |> List.iteri (fun i name -> tones.Names[i] <- name)

    for name, time in changes do
        let id = names |> List.tryFindIndex ((=) name) |> Option.defaultValue 0
        tones.Changes.Add(ToneChange(name, time, byte id))

let read beats (arrangement: XElement) =
    let tuning =
        match arrangement.Element("tuning") with
        | null -> fail "The project file has an arrangement without a tuning."
        | element -> Tunings.read element

    let eventPoints = listItems "eventPoints" arrangement
    let templates = listItems "chordTemplates" arrangement |> List.map (ChordTemplates.read tuning)

    let metadata = MetadataReader.read beats tuning arrangement
    metadata.ArrangementProperties <- PropertiesReader.read tuning arrangement

    let converted =
        InstrumentalArrangement(
            MetaData = metadata,
            Ebeats = convertBeats beats,
            Sections = StructureReader.readSections beats eventPoints,
            Events = StructureReader.readEvents beats arrangement eventPoints,
            ChordTemplates = ResizeArray templates,
            Levels = ResizeArray(listItems "levels" arrangement |> List.mapi (SoundReader.readLevel beats (Array.ofList templates)))
        )

    StructureReader.addPhrases beats arrangement eventPoints converted
    addTones beats arrangement converted.Tones
    converted
