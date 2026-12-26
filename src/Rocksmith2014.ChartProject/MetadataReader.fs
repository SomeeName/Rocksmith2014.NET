/// Reads the song information and the tuning of an arrangement.
module internal Rocksmith2014.ChartProject.MetadataReader

open System
open System.Xml.Linq
open Rocksmith2014.XML
open ProjectXml
open Tunings

let private readType arrangement =
    match tryAttribute "type" arrangement with
    | None -> "Lead"
    | Some("Lead" | "Rhythm" | "Bass" | "Combo" as name) -> name
    | Some name -> fail $"The project file has an unknown arrangement type: \"%s{name}\"."

let private setTuning (tuning: ChartTuning) (metadata: MetaData) =
    let isBass = (metadata.Arrangement = "Bass")
    let standardCount = if isBass then 4 else 6
    let maxCount = if isBass then 6 else Tuning.MaxLength

    if tuning.StringCount > maxCount then
        fail $"%s{metadata.Arrangement}: arrangements with %i{tuning.StringCount} strings are not supported. You can leave the arrangement out by setting it to be ignored in the chart editor."

    if tuning.StringCount > standardCount then
        metadata.Tuning.SetExtendedStringCount tuning.StringCount

    tuning.Offsets |> Array.iteri (fun i offset -> metadata.Tuning.Strings[i] <- int16 offset)

let private getAverageTempo (beats: Beat array) =
    let minutes = (beats[beats.Length - 1].Time - truncate beats[0].Time) / 60_000.
    float32 (Math.Round(float (beats.Length - 1) / minutes, 3))

let read beats (tuning: ChartTuning) (arrangement: XElement) =
    let project = arrangement.Document.Root

    let metadata =
        MetaData(
            Arrangement = readType arrangement,
            Part = 1s,
            Title = childValue "title" project,
            TitleSort = Option.toObj (childValue "dcTitleSort" project |> Option.ofString),
            ArtistName = childValue "artistName" project,
            ArtistNameSort = childValue "artistNameSort" project,
            AlbumName = childValue "albumName" project,
            AlbumNameSort = Option.toObj (childValue "dcAlbumSort" project |> Option.ofString),
            Capo = sbyte (tryIntAttribute "capo" arrangement |> Option.defaultValue 0),
            SongLength = int (Array.last beats).Time,
            AverageTempo = getAverageTempo beats
        )

    tryAttribute "centOffset" arrangement
    |> Option.iter (fun offset -> metadata.CentOffset <- float32 (parseDecimal "centOffset" offset))

    match childValue "albumYear" project with
    | "" -> ()
    | year -> metadata.AlbumYear <- parseInt "albumYear" year

    setTuning tuning metadata
    metadata
