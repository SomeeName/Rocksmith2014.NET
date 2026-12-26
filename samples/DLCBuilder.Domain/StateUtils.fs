module DLCBuilder.StateUtils

open Elmish
open Rocksmith2014.Common
open Rocksmith2014.Common.Manifest
open Rocksmith2014.DLCProject
open Rocksmith2014.DLCProject.PsarcImportTypes
open Rocksmith2014.EOF
open System
open System.IO

let createErrorMessage (message: string) (ex: exn) : Msg =
    ErrorOccurred (exn(message, ex))

let getSelectedArrangement state =
    List.tryItem state.SelectedArrangementIndex state.Project.Arrangements

let getSelectedTone state =
    List.tryItem state.SelectedToneIndex state.Project.Tones

let updateToneKey (config: Configuration) (newKey: string) (tone: Tone) =
    // When the name field is hidden, keep the name in sync with the key
    if not config.ShowAdvanced then
        { tone with Key = newKey; Name = newKey }
    else
        { tone with Key = newKey }

/// Adds the given tones into the project.
let addTones (closeModal: bool) (state: State) (tones: Tone list) =
    let tones = List.map Utils.addDescriptors tones
    let keysOfAddedTones = tones |> List.map (fun t -> t.Key) |> Set.ofList
    // Prevent duplicate tone keys
    let updatedProjectTones =
        state.Project.Tones
        |> List.map (fun tone ->
            if keysOfAddedTones.Contains(tone.Key) then
                updateToneKey state.Config String.Empty tone
            else
                tone)

    { state with
        Project = { state.Project with Tones = tones @ updatedProjectTones }
        Modal = if closeModal then NoModal else state.Modal }

/// Returns true if a build or a wem conversion is not in progress.
let notBuilding state =
    state.RunningTasks
    |> Set.exists (function
        | BuildPackage
        | WemConversion _ ->
            true
        | _ ->
            false)
    |> not

/// Returns true if the the build can be started.
let canStartBuild state =
    notBuilding state
    && not (state.RunningTasks.Contains(PsarcImport) || state.RunningTasks.Contains(AutomaticPreviewCreation))

/// Returns true if the arrangement validation may be executed.
let canRunValidation state =
    state.Project.Arrangements.Length > 0
    && not (state.RunningTasks.Contains(ArrangementCheckAll))

/// Returns true for tasks that report progress.
let taskHasProgress = function
    | ArrangementCheckAll
    | BuildPackage
    | FileDownload _
    | PsarcImport
    | PsarcUnpack ->
        true
    | ArrangementCheckOne
    | AutomaticPreviewCreation
    | VolumeCalculation _
    | WemConversion _
    | WemToOggConversion ->
        false

/// Adds a new long running task to the state.
let addTask newTask state =
    let message =
        match taskHasProgress newTask with
        | true -> TaskWithProgress(newTask, 0.)
        | false -> TaskWithoutProgress(newTask)

    { state with
        RunningTasks = state.RunningTasks |> Set.add newTask
        StatusMessages = message :: state.StatusMessages }

/// Removes the completed task from the state.
let removeTask completedTask state =
    let messages =
        state.StatusMessages
        |> List.filter (function
            | TaskWithProgress (task, _)
            | TaskWithoutProgress task when task = completedTask ->
                false
            | _ ->
                true)

    { state with
        RunningTasks = state.RunningTasks |> Set.remove completedTask
        StatusMessages = messages }

/// Updates the configuration and the recent files with the project filename.
let updateRecentFilesAndConfig projectFile state =
    let recent = RecentFilesList.update projectFile state.RecentFiles
    let newConfig = { state.Config with PreviousOpenedProject = projectFile }

    let cmd =
        if state.Config.PreviousOpenedProject <> projectFile then
            Cmd.OfTask.attempt Configuration.save newConfig (createErrorMessage "Saving configuration failed.")
        else
            Cmd.none

    recent, newConfig, cmd

/// Returns a delayed message to remove the status message with the given ID.
let removeStatusMessage (id: Guid) =
    async {
        do! Async.Sleep 4000
        return id
    }

let createToneKeyFromTitleAndArrangmentName title arrangementName =
    title
    |> StringValidator.fileName
    |> fun t ->
        let titleLower = t.Replace("-", "").ToLowerInvariant()
        $"%s{titleLower}_%s{arrangementName}"

/// Sorts the arrangements and puts them into the project. The same arrangement stays selected.
let private setSortedArrangements arrangements (state: State) =
    let arrangements = List.sortBy Arrangement.sorter arrangements

    let selectedIndex =
        getSelectedArrangement state
        |> Option.bind (fun selected ->
            arrangements
            |> List.tryFindIndex (fun arr -> Arrangement.getId arr = Arrangement.getId selected))
        |> Option.defaultValue -1

    { state with
        Project = { state.Project with Arrangements = arrangements }
        SelectedArrangementIndex = selectedIndex }

/// Adds the arrangements from the given filenames into the project in the state.
let addArrangements fileNames (state: State) =
    let getBaseToneName (metadata: Rocksmith2014.XML.MetaData) (routeMask: RouteMask) =
        let arrName = routeMask.ToString().ToLowerInvariant()
        let getDefault () = $"%s{arrName}_base"

        match state.Config.BaseToneNamingScheme with
        | BaseToneNamingScheme.Default ->
            getDefault ()
        | BaseToneNamingScheme.TitleAndArrangement ->
            Option.ofString state.Project.Title.Value
            |> Option.orElseWith (fun () -> Option.ofString metadata.Title)
            |> Option.map (fun title -> createToneKeyFromTitleAndArrangmentName title arrName)
            |> Option.defaultWith getDefault

    let results = Array.map (Arrangement.fromFile getBaseToneName) fileNames
    let t = state.Localizer

    let shouldInclude arrangements arr =
        let count f = List.choose f arrangements |> List.length

        match arr with
        | Showlights _ when count Arrangement.pickShowlights = 1 ->
            Error MaxShowlights
        // The game does not see extended range arrangements without the mod, so they do not count towards the limit
        | Instrumental _ when
            Arrangement.getGroup arr = StandardRange
            && DLCProject.countStandardRange arrangements = DLCProject.MaxStandardRangeArrangements ->
            Error MaxInstrumentals
        | Vocals _ when count Arrangement.pickVocals = 2 ->
            Error MaxVocals
        | _ ->
            Ok arr

    let makeAlternative = function
        | Instrumental inst -> Instrumental { inst with Priority = ArrangementPriority.Alternative }
        | arr -> arr

    // Prevents multiple main arrangements of the same type
    let addInstrumental newInst arrangements =
        let newArr = Instrumental newInst

        let isSameMain = function
            | Instrumental oldInst ->
                newInst.RouteMask = oldInst.RouteMask
                && newInst.Priority = oldInst.Priority
                && oldInst.Priority = ArrangementPriority.Main
            | _ ->
                false

        match List.tryFind isSameMain arrangements with
        | None ->
            newArr :: arrangements
        // Without the mod, the game needs the standard arrangement as the main one
        | Some oldMain when Arrangement.getGroup oldMain = ExtendedRange && Arrangement.getGroup newArr = StandardRange ->
            newArr :: List.map (fun arr -> if isSameMain arr then makeAlternative arr else arr) arrangements
        | Some _ ->
            makeAlternative newArr :: arrangements

    let createErrorMsg (path: string) error =
        $"%s{Path.GetFileName path}:\n%s{error}"

    let arrangements, errors =
        ((state.Project.Arrangements, []), results)
        ||> Array.fold (fun (arrs, errors) result ->
            match result with
            | Ok (arr, _) ->
                match shouldInclude arrs arr with
                | Ok (Instrumental inst) ->
                    addInstrumental inst arrs, errors
                | Ok arr ->
                    arr :: arrs, errors
                | Error error ->
                    let errorMsg = createErrorMsg (Arrangement.getFile arr) (t.Translate(string error))
                    arrs, errorMsg :: errors
            | Error (UnknownArrangement path) ->
                let message = t.Translate "UnknownArrangementError"
                let error = createErrorMsg path message
                arrs, error :: errors
            | Error (EofExtVocalsFile path) ->
                let message =  t.Translate "EofExtVocalsFileError"
                let error = createErrorMsg path message
                arrs, error :: errors
            | Error (FailedWithException (path, ex)) ->
                let error = createErrorMsg path ex.Message
                arrs, error :: errors)

    let metadata =
        results
        |> Array.tryPick (function Ok (_, md) -> md | Error _ -> None)

    let newState =
        let project =
            (state.Project, metadata)
            ||> Option.fold (fun project md -> Utils.addMetadata md state.Config.CharterName project)

        { state with Project = project }
        |> setSortedArrangements arrangements

    if errors.IsEmpty then
        newState
    else
        let errorMessage = errors |> String.concat "\n\n"

        { newState with Modal = ErrorMessage(errorMessage, None) }

/// Adds the Japanese vocals to the project if it does not have them already.
let addJapaneseVocals (xmlPath: string) (state: State) =
    // Only add the Japanese vocals if they were saved to the project directory
    // And the project does not already include Japanese vocals
    let shouldInclude =
        let currentVocals =
            state.Project.Arrangements
            |> List.choose Arrangement.pickVocals

        state.OpenProjectFile
        |> Option.exists (fun x -> Path.GetDirectoryName(x) = Path.GetDirectoryName(xmlPath))
        && currentVocals.Length < 2
        && not <| List.exists (fun x -> x.Japanese) currentVocals

    if not shouldInclude then
        state, Cmd.none
    else
        let defaultId = Guid.NewGuid()
        let japaneseVocals =
            { Id = ArrangementId defaultId
              XmlPath = xmlPath
              Japanese = true
              CustomFont = None
              PersistentId = defaultId
              MasterId = RandomGenerator.next () }
            |> Vocals

        setSortedArrangements (japaneseVocals :: state.Project.Arrangements) state,
        Cmd.ofMsg (AddStatusMessage (state.Localizer.Translate "ArrangementWasAddedToProject"))

/// Applies the low tuning fix to the selected arrangement.
let applyLowTuningFix state =
    let arrangements =
        match getSelectedArrangement state with
        | Some (Instrumental inst) ->
            let updated =
                { inst with TuningPitch = inst.TuningPitch / 2.
                            Tuning = Array.map ((+) 12s) inst.Tuning }
                |> Instrumental

            state.Project.Arrangements
            |> List.updateAt state.SelectedArrangementIndex updated
        | _ ->
            state.Project.Arrangements

    { state with Project = { state.Project with Arrangements = arrangements } }

let showModal state modal =
    match state.Modal with
    | IdRegenerationConfirmation (_, reply) ->
        // Might end up here in rare cases
        reply.Reply(false)
    | ToneCollection cs ->
        match modal with
        | ToneCollection _ ->
            ()
        | _ ->
            ToneCollection.CollectionState.disposeCollection cs.ActiveCollection
    | _ ->
        ()

    // Combine new error with the currently displayed one
    let newModal =
        match state.Modal, modal with
        | ErrorMessage (initError, initMoreInfo), ErrorMessage (newError, newMoreInfo) ->
            MultipleErrors [ initError, initMoreInfo; newError, newMoreInfo ]
        | MultipleErrors data, ErrorMessage (newError, newMoreInfo) ->
            MultipleErrors ((newError, newMoreInfo) :: data)
        | _ ->
            modal

    { state with Modal = newModal }

let getOptionalWemConversionCmd state audioPath =
    if state.Config.AutoAudioConversion then
        let wemFileExists = Path.ChangeExtension(audioPath, ".wem") |> File.Exists
        let conversionAlreadyInProgress =
            state.RunningTasks
            |> Set.exists (function
                | WemConversion files ->
                    files |> Array.contains audioPath
                | _ ->
                    false)

        if not wemFileExists && not conversionAlreadyInProgress then
            Cmd.ofMsg (ConvertAudioToWem [| audioPath |] |> ToolsMsg)
        else
            Cmd.none
    else
        Cmd.none

/// Sets the audio file and the preview file that belongs to it.
let setAudioPath audioPath (project: DLCProject) =
    let previewPath =
        if String.IsNullOrEmpty project.AudioPreviewFile.Path then
            Utils.determinePreviewPath audioPath
        else
            project.AudioPreviewFile.Path

    { project with
        AudioFile = { project.AudioFile with Path = audioPath }
        AudioPreviewFile = { project.AudioPreviewFile with Path = previewPath } }

/// Adds the song information of imported projects that was not set before the import.
let private addSongInformation (before: DLCProject) (imported: CharterImport.ImportedProject list) (project: DLCProject) =
    let pick getValue = imported |> List.tryPick (fun imported -> getValue imported.SongInformation)
    let importedKey = pick (fun info -> info.DLCKey |> Option.map StringValidator.dlcKey |> Option.bind Option.ofString)

    let importedArtistName =
        imported
        |> List.filter (fun imported -> imported.SongInformation.ArtistNameSort.IsSome)
        |> List.choose (fun imported -> imported.ArtistName)
        |> List.tryFind (fun name -> name.Value = project.ArtistName.Value)

    { project with
        DLCKey =
            match importedKey with
            | Some key when String.IsNullOrWhiteSpace before.DLCKey -> key
            | _ -> project.DLCKey
        ArtistName =
            match importedArtistName with
            | Some name when before.ArtistName.IsEmpty -> name
            | _ -> project.ArtistName
        JapaneseTitle = project.JapaneseTitle |> Option.orElse (pick (fun info -> info.JapaneseTitle))
        JapaneseArtistName = project.JapaneseArtistName |> Option.orElse (pick (fun info -> info.JapaneseArtistName))
        AudioPreviewStartTime = project.AudioPreviewStartTime |> Option.orElse (pick (fun info -> info.PreviewStartTime)) }

/// Adds the tones of imported projects, except when the project already has a tone with the same key.
let private addImportedTones (imported: CharterImport.ImportedProject list) (state: State) =
    let existingKeys = state.Project.Tones |> List.map (fun tone -> tone.Key) |> Set.ofList

    imported
    |> List.collect (fun project -> project.Tones)
    |> List.distinctBy (fun tone -> tone.Key)
    |> List.filter (fun tone -> not (existingKeys.Contains tone.Key))
    |> addTones false state

let private addImportedFonts (imported: CharterImport.ImportedProject list) (project: DLCProject) =
    let setFont = function
        | Vocals ({ Japanese = true; CustomFont = None } as vocals) ->
            let font =
                imported
                |> List.tryFind (fun project -> project.ArrangementFiles |> Array.contains vocals.XmlPath)
                |> Option.bind (fun project -> project.FontFile)

            Vocals { vocals with CustomFont = font }
        | arr ->
            arr

    { project with Arrangements = List.map setFont project.Arrangements }

let private addImportedAudio (imported: CharterImport.ImportedProject list) (state: State) =
    let audioFiles =
        imported
        |> List.choose (fun project -> project.AudioFile |> Option.map (fun path -> path, project.SongInformation))

    let audio =
        audioFiles
        |> List.tryFind (fun (_, info) -> info.AudioVolume.IsSome)
        |> Option.orElse (List.tryHead audioFiles)

    match audio with
    | Some (path, info) when String.IsNullOrEmpty state.Project.AudioFile.Path ->
        match info.AudioVolume with
        | Some volume ->
            // SetAudioFile would replace the volumes of the project with calculated ones
            let project = setAudioPath path state.Project

            let previewVolume =
                match info.PreviewVolume with
                | Some volume when String.IsNullOrEmpty state.Project.AudioPreviewFile.Path -> volume
                | _ -> project.AudioPreviewFile.Volume

            let project =
                { project with
                    AudioFile = { project.AudioFile with Volume = volume }
                    AudioPreviewFile = { project.AudioPreviewFile with Volume = previewVolume } }

            { state with Project = project }, Cmd.batch [ getOptionalWemConversionCmd state path; Cmd.ofMsg ReadAudioLength ]
        | None ->
            state, Cmd.ofMsg (SetAudioFile path)
    | _ ->
        state, Cmd.none

/// Adds the arrangements from XML files and projects of Charter and DotCharter.
/// The song information, audio, album art and tones of the projects are used if they are not set already.
let addArrangementsAndCharterProjects fileNames (state: State) =
    let charterProjects, xmlFiles =
        fileNames |> Array.partition CharterImport.isProjectFile

    let results =
        charterProjects
        |> List.ofArray
        |> List.map (fun path ->
            try
                Ok(CharterImport.import path)
            with ex ->
                let message = state.Localizer.Translate "CharterImportError"
                Error $"%s{Path.GetFileName path}:\n%s{message}\n%s{ex.Message}")

    let imported = results |> List.choose (function Ok project -> Some project | Error _ -> None)
    let importErrors = results |> List.choose (function Error error -> Some error | Ok _ -> None)

    let toneErrors =
        imported
        |> List.collect (fun project -> project.ToneErrors)
        |> List.map (fun (key, error) ->
            let message = state.Localizer.TranslateFormat("ToneInProjectError", [| key |])
            $"%s{message}\n%s{error}")

    let errors = importErrors @ toneErrors
    let importedFiles = imported |> List.map (fun project -> project.ArrangementFiles) |> Array.concat
    let newState = addArrangements (Array.append xmlFiles importedFiles) state |> addImportedTones imported

    let newState =
        if errors.IsEmpty then
            newState
        else
            showModal newState (ErrorMessage(String.concat "\n\n" errors, None))

    let newState =
        { newState with Project = newState.Project |> addSongInformation state.Project imported |> addImportedFonts imported }

    let newState, audioCmd = addImportedAudio imported newState

    let albumArtCmd =
        match imported |> List.tryPick (fun project -> project.AlbumArtFile) with
        | Some (HasExtension (".png" | ".jpg" | ".jpeg" | ".dds") as path) when String.IsNullOrEmpty state.Project.AlbumArtFile ->
            Cmd.ofMsg (EditProject(SetAlbumArt path))
        | _ ->
            Cmd.none

    newState, Cmd.batch [ audioCmd; albumArtCmd ]

let handleFilesDrop config paths =
    let arrangements, other =
        paths
        |> Seq.toArray
        |> Array.partition (fun x ->
            CharterImport.isProjectFile x
            || String.endsWith "xml" x
               && not (String.endsWith "tone2014.xml" x || String.endsWith "dlc.xml" x))

    // The audio of a Charter project is only used if no audio file is set yet, so a dropped audio file has to be set first
    let audioFiles, other =
        other |> Array.partition (function HasExtension (".wav" | ".ogg" | ".wem" | ".flac") -> true | _ -> false)

    let otherCommands =
        other
        |> Array.choose (fun path ->
            match path with
            | HasExtension ".rs2dlc" ->
                Some(OpenProject path)
            | HasExtension ".psarc" ->
                if config.QuickEditOnPsarcDragAndDrop then
                    Some(ImportPsarcQuick path)
                else
                    Some(path |> FolderTarget.PsarcImportTarget |> Dialog.FolderTarget |> ShowDialog)
            | HasExtension (".png" | ".jpg" | ".dds") ->
                Some(path |> SetAlbumArt |> EditProject)
            | EndsWith ".tone2014.xml"
            | EndsWith ".tone2014.json" ->
                Some(ImportTonesFromFile path)
            | EndsWith ".dlc.xml" ->
                Some(ImportToolkitTemplate path)
            | _ ->
                None)
        |> Array.map Cmd.ofMsg

    seq {
        yield! audioFiles |> Array.map (SetAudioFile >> Cmd.ofMsg)
        if arrangements.Length > 0 then
            AddArrangements arrangements |> Cmd.ofMsg
        yield! otherCommands
    }

let private createPsarcImportProgressReporter config =
    let maxProgress =
        3.
        + match config.ConvertAudio with None -> 0. | _ -> 1.
        + Convert.ToDouble(config.RemoveDDOnImport)
        + Convert.ToDouble(config.CreateEOFProjectOnImport)

    let mutable currentProgress = 0.

    fun () ->
        currentProgress <- currentProgress + 1.
        currentProgress / maxProgress * 100.
        |> (ProgressReporters.PsarcImport :> IProgress<float>).Report

let private importTrackSorter (arr: Arrangement, _) =
    match arr with
    | Instrumental i ->
        // Sorts by lead, rhythm, bass
        // Main arrangements first, then alternative, last bonus arrangements
        LanguagePrimitives.EnumToValue(i.RouteMask) + 10 * LanguagePrimitives.EnumToValue(i.Priority)
    | _ ->
        // Order of vocals and showlights does not matter
        99

let private createEofTrackList (arrangements: (Arrangement * ImportedData) list) =
    let arrangements = arrangements |> List.sortBy importTrackSorter
    let getCustomName (xmlPath: string) =
        let fn = Path.GetFileNameWithoutExtension(xmlPath)
        if fn.EndsWith("_RS2") then
            fn.Remove(fn.Length - 4)
        else
            fn

    let vocals =
        arrangements
        |> List.tryPick (function
            | Vocals { XmlPath = xml; Japanese = false }, ImportedData.Vocals v ->
                Some { Vocals = v :> seq<_>; CustomName = getCustomName xml }
            | _ ->
                None)

    let getInstrumental filter input =
        match input with
        // EOF projects can't have extended range arrangements
        | arr, _ when Arrangement.getGroup arr = ExtendedRange ->
            None
        | Instrumental { XmlPath = xml; Name = name }, ImportedData.Instrumental data ->
            if filter name then
                Some { Data = data ; CustomName = getCustomName xml }
            else
                None
        | _ ->
            None

    let mainAndRest arr =
        if Array.length arr <= 2 then
            arr, Array.empty
        else
            arr |> Array.splitAt 2

    let guitar, extraGuitar =
        arrangements
        |> List.choose (getInstrumental (fun name -> name <> ArrangementName.Bass))
        |> List.toArray
        |> mainAndRest

    let bass, extraBass =
        arrangements
        |> List.choose (getInstrumental (fun name -> name = ArrangementName.Bass))
        |> List.toArray
        |> mainAndRest

    let guitar, bass, bonus =
        if extraGuitar.Length = 1 then
            guitar, bass, Some extraGuitar[0]
        elif extraGuitar.Length > 1 then
            // Append extra guitar arrangements to the bass arrangements
            let bonus, extra = extraGuitar |> Array.splitAt 1
            guitar, bass |> Array.append extra, Some bonus[0]
        elif extraBass.Length = 1 then
            guitar, bass, Some extraBass[0]
        elif extraBass.Length > 1 then
            // Append extra bass arrangements to the guitar arrangements
            let bonus, extra = extraBass |> Array.splitAt 1
            guitar |> Array.append extra, bass, Some bonus[0]
        else
            guitar, bass, None

    { PartGuitar = guitar |> Array.truncate 2
      PartBass = bass |> Array.truncate 2
      PartBonus = bonus
      PartVocals = vocals }

let importPsarc (config: Configuration) (targetFolder: string) (psarcPath: string)  =
    backgroundTask {
        let progress = createPsarcImportProgressReporter config

        Directory.CreateDirectory(targetFolder) |> ignore
        let! r = PsarcImporter.import progress psarcPath targetFolder
        let project = r.GeneratedProject

        match config.ConvertAudio with
        | None ->
            ()
        | Some conv ->
            Utils.convertProjectAudioFromWem conv project
            progress ()

        // Remove DD levels
        if config.RemoveDDOnImport then
            let instrumentalData =
                r.ArrangementData
                |> List.choose (fun (arr, data) ->
                    match data with
                    | ImportedData.Instrumental data ->
                        Some (Arrangement.getFile arr, data)
                    | _ ->
                        None)

            do! Utils.removeDD instrumentalData
            progress ()

        let oggFileName =
            match config.ConvertAudio with
            | Some ToOgg ->
                Path.ChangeExtension(Path.GetFileName(project.AudioFile.Path), "ogg")
            | _ ->
                String.Empty

        // Create EOF project
        if config.CreateEOFProjectOnImport then
            let eofProjectPath = Path.Combine(Path.GetDirectoryName(r.ProjectPath), "notes.eof")
            let eofTracks = createEofTrackList r.ArrangementData
            if not (Seq.isEmpty eofTracks.AllInstrumentals) then
                EOFProjectWriter.writeEofProject oggFileName eofProjectPath eofTracks
            progress ()

        return { r with GeneratedProject = project }
    }

let createDownloadTask locString =
    let id = { Id = Guid.NewGuid(); LocString = locString }
    id, FileDownload id

/// Gets the sort value from the sortable string if it is defined or can be created from the value.
let private sortValueFromSortableString f sStr =
    sStr.SortValue
    |> Option.ofString
    |> Option.orElse (Option.ofString sStr.Value |> Option.map (f >> StringValidator.convertToSortField))

/// Returns a filename for the project: "artist_title.rs2dlc"
/// Or "new_project.rs2dlc" if artist and title are not set.
let createProjectFilename project =
    let artist = sortValueFromSortableString StringValidator.FieldType.ArtistName project.ArtistName
    let title = sortValueFromSortableString StringValidator.FieldType.Title project.Title

    (artist, title)
    ||> Option.map2 (fun artist title -> StringValidator.fileName $"%s{artist}_%s{title}")
    |> Option.defaultValue "new_project"
    |> sprintf "%s.rs2dlc"

let deleteDirectoryRecursively path =
    try
        Directory.Delete(path, recursive = true)
    with _ -> ()

let deleteTemporaryFilesForQuickEdit state =
    state.QuickEditData
    |> Option.iter (fun d -> deleteDirectoryRecursively d.TempDirectory)

/// Returns path to wav or ogg audio file if one exists.
let tryGetNonWemAudioFile wemPath =
    match Path.ChangeExtension(wemPath, "wav") with
    | wavPath when File.Exists(wavPath) ->
        Some wavPath
    | _ ->
        match Path.ChangeExtension(wemPath, "ogg") with
        | oggPath when File.Exists(oggPath) ->
            Some oggPath
        | _ ->
            None

let checkAllArrangements state continuation =
    let task () =
        async {
            return Utils.checkArrangements state.Project ProgressReporters.ArrangementCheck
        }

    addTask ArrangementCheckAll state,
    Cmd.OfAsync.either task () continuation (fun ex -> TaskFailed(ex, ArrangementCheckAll))

/// Closes the program.
let exit state =
    try
        deleteTemporaryFilesForQuickEdit state
        state.FontGenerationWatcher |> Option.iter (fun f -> f.Dispose())
        (RecentFilesList.save state.RecentFiles).Wait()
        (Configuration.save state.Config).Wait()
    with _ ->
        ()

    state.ExitHandler.Exit()
    state, Cmd.none
