namespace Rocksmith2014.Charter

open System
open System.IO
open System.Xml
open System.Xml.Linq
open Rocksmith2014.XML

type CharterVocals =
    { /// Can be empty.
      Name: string
      Vocals: ResizeArray<Vocal> }

/// The contents of a project file of the chart editor Charter (https://github.com/Lordszynencja/Charter) or DotCharter.
type CharterProject =
    { /// The name of the audio file in the folder of the project.
      AudioFile: string option
      SongInformation: SongInformation
      Instrumentals: InstrumentalArrangement list
      Vocals: CharterVocals list
      ShowLights: ResizeArray<ShowLight> }

module CharterProject =
    open ProjectXml

    [<Literal>]
    let private SupportedVersion = 3

    let private showLightNotes =
        Map [
            "FOG_GREEN", 24uy
            "FOG_PINK", 25uy
            "FOG_TEAL", 26uy
            "FOG_ORANGE", 27uy
            "FOG_BLUE", 28uy
            "FOG_LIME", 29uy
            "FOG_MAGENTA", 30uy
            "FOG_LIGHT_GREEN", 31uy
            "FOG_RED", 32uy
            "FOG_LIGHT_BLUE", 33uy
            "FOG_YELLOW", 34uy
            "FOG_PURPLE", 35uy
            "BEAMS_OFF", 42uy
            "BEAMS_GREEN", 48uy
            "BEAMS_PINK", 49uy
            "BEAMS_LIGHT_BLUE", 50uy
            "BEAMS_ORANGE", 51uy
            "BEAMS_BLUE", 52uy
            "BEAMS_YELLOW", 53uy
            "BEAMS_MAGENTA", 54uy
            "BEAMS_TEAL", 55uy
            "BEAMS_RED_PLUS", 56uy
            "BEAMS_BLUE_PLUS", 57uy
            "BEAMS_YELLOW_PLUS", 58uy
            "BEAMS_PURPLE_PLUS", 59uy
            "LASERS_OFF", 66uy
            "LASERS_ON", 67uy
        ]

    let private readShowLights beats project =
        listItems "showlights" project
        |> List.collect (fun element ->
            let time = int (startTime beats element)

            (attribute "t" element).Split(',', StringSplitOptions.RemoveEmptyEntries)
            |> Array.map (fun name ->
                match Map.tryFind name showLightNotes with
                | Some note -> ShowLight(time, note)
                | None -> fail $"The project file has an unknown show light: \"%s{name}\".")
            |> List.ofArray)
        |> ResizeArray

    /// The vocal note is not used in the game, Charter saves this value when none is set.
    [<Literal>]
    let private DefaultVocalNote = 255

    let private readVocal beats element =
        let time = int (startTime beats element)

        let suffix =
            match tryAttribute "flag" element with
            | Some "WORD_PART" -> "-"
            | Some "PHRASE_END" -> "+"
            | _ -> ""

        let note = tryIntAttribute "note" element |> Option.defaultValue DefaultVocalNote
        Vocal(time, int (endTime beats element) - time, attribute "text" element + suffix, byte note)

    let private readVocals beats (path: XElement) =
        { Name = childValue "name" path
          Vocals = listItems "vocals" path |> List.map (readVocal beats) |> ResizeArray }

    let private checkVersion (project: XElement) =
        match childValue "chartFormatVersion" project with
        // The oldest projects do not have a version
        | "" -> 1
        | version -> parseInt "chartFormatVersion" version
        |> fun version ->
            let editor = if isFromDotCharter project then "DotCharter" else "Charter"

            if version > SupportedVersion then
                fail $"The project was saved with a newer version of %s{editor} (format version %i{version}) that is not supported yet."
            elif version < SupportedVersion then
                fail $"The project was saved with an old version of %s{editor} (format version %i{version}). Open and save it in the current version first."

    let private readProject (project: XElement) =
        if project.Name.LocalName <> "project" then
            fail "The file is not a Charter or DotCharter project."

        checkVersion project

        let isFromDotCharter = isFromDotCharter project

        // DotCharter rounds the times that Charter cuts
        let roundingOffset = if isFromDotCharter then 0.5 else 0.0

        let beats =
            listItems "beats" project
            |> List.map (readBeat >> fun beat -> { beat with Time = beat.Time + roundingOffset })
            |> Array.ofList

        if beats.Length < 2 then
            fail "The project does not have any beats."

        if isFromDotCharter then
            DotCharterProject.rewrite beats project

        { AudioFile = childValue "musicFileName" project |> Option.ofString
          SongInformation = SongInformationReader.read project
          Instrumentals =
            listItems "arrangements" project
            |> List.filter (not << isSet "ignore")
            |> List.map (ArrangementReader.read beats)
          Vocals =
            listItems "vocalPaths" project
            |> List.map (readVocals beats)
            |> List.filter (fun path -> path.Vocals.Count > 0)
          ShowLights = readShowLights beats project }

    /// Reads a project file and converts its arrangements like the chart editor does when it exports them.
    /// Throws a CharterProjectException if the project can't be read.
    let load (path: string) =
        let document =
            try
                use file = File.OpenRead path
                XDocument.Load file
            with :? XmlException as ex ->
                raise (CharterProjectException $"The project file is not valid XML: %s{ex.Message}")

        readProject document.Root
