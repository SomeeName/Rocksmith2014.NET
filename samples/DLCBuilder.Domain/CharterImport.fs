/// Converts project files of the chart editors Charter and DotCharter into arrangement XML files.
module DLCBuilder.CharterImport

open Rocksmith2014.Charter
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO

type ImportedProject =
    { ArrangementFiles: string array
      AudioFile: string option }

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
    | HasExtension (".wav" | ".ogg" | ".flac") -> File.Exists path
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

/// The file may be from an earlier import and changed by the user, so existing files are never replaced.
let private getUnusedPath directory name =
    Seq.initInfinite (fun i -> if i = 0 then name else $"%s{name}_%i{i + 1}")
    |> Seq.map (fun name -> Path.Combine(directory, $"%s{name}.xml"))
    |> Seq.find (not << File.Exists)

let private getVocalsName index (vocals: CharterVocals) =
    // DLC Builder recognizes Japanese vocals from the file name
    match String.filter Char.IsLetterOrDigit vocals.Name with
    | "" -> $"dlcb_Vocals_%i{index + 1}"
    | name -> $"dlcb_Vocals_%i{index + 1}_%s{name}"

/// Writes the arrangements of the project as XML files into the folder of the project.
let import (projectPath: string) =
    let project = CharterProject.load projectPath
    let directory = Path.GetDirectoryName projectPath

    let audioFile =
        project.AudioFile
        |> Option.map (fun fileName -> Path.Combine(directory, fileName))
        |> Option.filter isUsableAudio

    let audioLength = Option.bind tryGetAudioLength audioFile

    let write name save =
        let path = getUnusedPath directory name
        save path
        path

    let arrangementFiles =
        [| for i, arr in List.indexed project.Instrumentals do
               updateMetadata audioLength arr.MetaData
               write $"dlcb_%s{arr.MetaData.Arrangement}_%i{i + 1}" arr.Save

           for i, vocals in List.indexed project.Vocals do
               write (getVocalsName i vocals) (fun path -> Vocals.Save(path, vocals.Vocals))

           if project.ShowLights.Count > 0 then
               write "dlcb_Showlights" (fun path -> ShowLights.Save(path, project.ShowLights)) |]

    { ArrangementFiles = arrangementFiles
      AudioFile = audioFile }
