/// Converts project files of chart editors (.rscp and .dcproj) into arrangement XML files.
module DLCBuilder.ProjectImport

open Rocksmith2014.ChartProject
open Rocksmith2014.Common.Manifest
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO
open System.Text

/// The created files are kept in their own folder next to the project.
let folderName = "DLC Builder"

type ImportedProject =
    { ArrangementFiles: string array
      AudioFile: string option
      ArtistName: SortableString option
      AlbumArtFile: string option
      /// The font for the Japanese vocals.
      FontFile: string option
      Tones: Tone list
      /// Keys and errors of the tones that can't be used.
      ToneErrors: (string * string) list
      SongInformation: SongInformation }

let isProjectFile path =
    match path with
    | HasExtension (".rscp" | ".dcproj") -> true
    | _ -> false

/// Letters that the font of the game does not have are replaced with the ones without accents.
let private cleanText (text: string) =
    text
    |> String.collect (fun c ->
        match StringValidator.field (string c) with
        // Emojis and rare characters consist of two parts that are not valid on their own
        | "" when Char.IsSurrogate c -> ""
        | "" -> string c |> StringValidator.removeDiacritics |> StringValidator.field
        | valid -> valid)

/// Charter can use some audio formats that DLC Builder can't, for example MP3.
let private isUsableAudio path =
    match path with
    | HasExtension (".wav" | ".ogg" | ".flac") -> true
    | _ -> false

let private tryGetAudioLength path =
    // A broken audio file should not prevent adding the arrangements
    try Some(Rocksmith2014.Audio.Utils.getLength path) with _ -> None

let private updateMetadata (audioLength: TimeSpan option) (metadata: MetaData) =
    metadata.Title <- cleanText metadata.Title
    metadata.ArtistName <- cleanText metadata.ArtistName
    metadata.ArtistNameSort <- cleanText metadata.ArtistNameSort
    metadata.AlbumName <- cleanText metadata.AlbumName
    audioLength |> Option.iter (fun length -> metadata.SongLength <- int length.TotalMilliseconds)

let private readTone (definition: ToneDefinition) =
    try
        use stream = new MemoryStream(Encoding.UTF8.GetBytes definition.Json)
        let tone = (Tone.fromJsonStream stream).GetAwaiter().GetResult()
        let name = if String.IsNullOrEmpty tone.Name then definition.Key else tone.Name
        Ok { tone with Key = definition.Key; Name = name }
    with ex ->
        Error(definition.Key, ex.Message)

/// The file may be from an earlier import and changed by the user, so existing files are never replaced.
let private getUnusedPath directory name =
    Seq.initInfinite (fun i -> if i = 0 then name else $"%s{name}_%i{i + 1}")
    |> Seq.map (fun name -> Path.Combine(directory, $"%s{name}.xml"))
    |> Seq.find (not << File.Exists)

let private hasJapaneseLyrics (vocals: ProjectVocals) =
    let isKana c = c >= '\u3040' && c <= '\u30FF'

    vocals.Vocals.Exists(fun vocal -> String.exists isKana vocal.Lyric)

let private getVocalsName index isJapanese (vocals: ProjectVocals) =
    // DLC Builder recognizes Japanese vocals from the file name
    let prefix = if isJapanese then "dlcb_JVocals" else "dlcb_Vocals"

    match String.filter Char.IsLetterOrDigit vocals.Name with
    | "" -> $"%s{prefix}_%i{index + 1}"
    | name -> $"%s{prefix}_%i{index + 1}_%s{name}"

/// Windows tries to log in to another computer as soon as we check if a file exists there, so these paths are not used.
let private isNetworkPath (path: string) =
    let path = path.Replace('/', '\\')
    path.StartsWith(@"\\", StringComparison.Ordinal) || path.StartsWith(@"\??\", StringComparison.Ordinal)

/// Writes the arrangements of the project as XML files into a folder next to the project.
let import (projectPath: string) =
    let project = ChartProject.load projectPath
    let directory = Path.GetDirectoryName projectPath

    let tryGetFile fileName =
        fileName
        |> Option.filter (not << isNetworkPath)
        |> Option.map (fun fileName -> Path.Combine(directory, fileName))
        |> Option.filter File.Exists

    let audioFile = tryGetFile project.AudioFile |> Option.filter isUsableAudio

    let audioLength = Option.bind tryGetAudioLength audioFile

    let write name save =
        let targetDirectory = Directory.CreateDirectory(Path.Combine(directory, folderName)).FullName
        let path = getUnusedPath targetDirectory name
        save path
        path

    // The only lyrics of a song are its normal vocals, also when they are Japanese
    let hasOtherLyrics = project.Vocals |> List.exists (not << hasJapaneseLyrics)

    let arrangementFiles =
        [| for i, arr in List.indexed project.Instrumentals do
               updateMetadata audioLength arr.MetaData
               write $"dlcb_%s{arr.MetaData.Arrangement}_%i{i + 1}" arr.Save

           for i, vocals in List.indexed project.Vocals do
               let isJapanese = hasOtherLyrics && hasJapaneseLyrics vocals
               write (getVocalsName i isJapanese vocals) (fun path -> Vocals.Save(path, vocals.Vocals))

           if project.ShowLights.Count > 0 then
               write "dlcb_Showlights" (fun path -> ShowLights.Save(path, project.ShowLights)) |]

    let artistName =
        project.Instrumentals
        |> List.tryHead
        |> Option.map (fun arr ->
            match project.SongInformation.ArtistNameSort with
            | Some sort -> SortableString.Create(arr.MetaData.ArtistName, sort)
            | None -> SortableString.Create(arr.MetaData.ArtistName))

    let tones = project.SongInformation.Tones |> List.map readTone

    { ArrangementFiles = arrangementFiles
      AudioFile = audioFile
      ArtistName = artistName
      AlbumArtFile = tryGetFile project.SongInformation.CoverArtFile
      // The font can't be used without the file with its glyphs
      FontFile = tryGetFile (Some "lyrics.glyphs.xml") |> Option.bind (fun _ -> tryGetFile (Some "lyrics.dds"))
      Tones = tones |> List.choose (function Ok tone -> Some tone | Error _ -> None)
      ToneErrors = tones |> List.choose (function Error error -> Some error | Ok _ -> None)
      SongInformation = project.SongInformation }
