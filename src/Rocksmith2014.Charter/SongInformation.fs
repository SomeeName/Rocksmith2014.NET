namespace Rocksmith2014.Charter

open System

type ToneDefinition =
    { Key: string
      /// The tone in the JSON format of the game.
      Json: string }

/// Information about the song that only DotCharter projects have.
type SongInformation =
    { ArtistNameSort: string option
      JapaneseTitle: string option
      JapaneseArtistName: string option
      DLCKey: string option
      /// The name of the image file in the folder of the project.
      CoverArtFile: string option
      AudioVolume: float option
      PreviewVolume: float option
      PreviewStartTime: TimeSpan option
      Tones: ToneDefinition list }

module internal SongInformationReader =
    open ProjectXml

    let readTones project =
        listItems "dcToneDefinitions" project
        |> List.map (fun tone -> { Key = attribute "key" tone; Json = tone.Value })

    let read project =
        let tryRead name =
            (childValue name project).Trim() |> Option.ofString

        let tryNumber name =
            tryRead name |> Option.map (parseDecimal name >> float)

        { ArtistNameSort = if isFromDotCharter project then tryRead "artistNameSort" else None
          JapaneseTitle = tryRead "dcJapaneseTitle"
          JapaneseArtistName = tryRead "dcJapaneseArtist"
          DLCKey = tryRead "dcDlcKey"
          CoverArtFile = tryRead "dcCoverArt"
          AudioVolume = tryNumber "dcAudioVolume"
          PreviewVolume = tryNumber "dcPreviewVolume"
          PreviewStartTime = tryNumber "dcPreviewStartMs" |> Option.map TimeSpan.FromMilliseconds
          Tones = readTones project }
