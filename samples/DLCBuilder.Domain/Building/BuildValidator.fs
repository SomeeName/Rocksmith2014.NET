module DLCBuilder.BuildValidator

open Rocksmith2014.Common
open Rocksmith2014.DLCProject
open Rocksmith2014.SNG
open System
open System.IO

let private toneIsUsedInArrangement project toneKey =
    project.Arrangements
    |> List.exists (function
        | Instrumental inst ->
            List.contains toneKey inst.AllTones
        | _ ->
            false)

let private hasValidStringCount (inst: Instrumental) =
    let isBass = inst.RouteMask = RouteMask.Bass
    let instrument = if isBass then ExtendedSNG.Instrument.Bass else ExtendedSNG.Instrument.Guitar

    match inst.ExtendedStringCount with
    | Some count ->
        ExtendedSNG.isExtended instrument count
        && inst.Tuning.Length >= count
        && (inst.Name = ArrangementName.Bass) = isBass
    | None ->
        true

let private hasValidExtendedTuning (inst: Instrumental) =
    match inst.ExtendedStringCount with
    | Some count ->
        inst.Tuning
        |> Array.truncate count
        |> Array.forall ExtendedSNG.isValidTuningOffset
    | None ->
        true

/// Without the mod, the game needs a standard arrangement as the main one of a path.
let private hasExtendedMainWithStandard project =
    let extended, standard =
        project.Arrangements
        |> List.choose Arrangement.pickInstrumental
        |> List.partition _.ExtendedStringCount.IsSome

    extended
    |> List.exists (fun ext ->
        ext.Priority = ArrangementPriority.Main
        && standard |> List.exists (fun inst -> inst.RouteMask = ext.RouteMask))

let private validators =
    [
        fun project ->
            if project.Arrangements.IsEmpty then Error NoArrangements else Ok()

        fun project ->
            if String.IsNullOrEmpty(project.AudioFile.Path) then Error MainAudioFileNotSet else Ok()

        fun project ->
            if File.Exists(project.AudioFile.Path) then Ok() else Error MainAudioFileNotFound

        fun project ->
            if project.DLCKey.Length < DLCKey.MinimumLength then Error InvalidDLCKey else Ok()

        fun project ->
            if String.IsNullOrEmpty(project.Title.Value) then Error TitleEmpty else Ok()

        fun project ->
            if String.IsNullOrEmpty(project.ArtistName.Value) then Error ArtistNameEmpty else Ok()

        fun project ->
            if File.Exists(project.AlbumArtFile) then Ok() else Error AlbumArtNotFound

        fun project ->
            let isError =
                project.Arrangements
                |> List.choose Arrangement.pickInstrumental
                |> List.exists (fun inst -> String.IsNullOrWhiteSpace(inst.BaseTone))

            if isError then Error MissingBaseToneKey else Ok()

        fun project ->
            let allIds =
                project.Arrangements
                |> List.choose (function
                    | Instrumental i -> Some i.PersistentId
                    | Vocals v -> Some v.PersistentId
                    | _ -> None)

            let distinctIds = List.distinct allIds
            if distinctIds.Length <> allIds.Length then Error SamePersistentID else Ok()

        fun project ->
            let conflictingKey =
                project.Tones
                |> List.groupBy (fun x -> x.Key)
                |> List.tryFind (fun (key, list) ->
                    list.Length > 1
                    && String.notEmpty key
                    && toneIsUsedInArrangement project key)
                |> Option.map fst

            match conflictingKey with
            | Some key -> Error (MultipleTonesSameKey key)
            | None -> Ok()

        fun project ->
            let isError =
                project.Arrangements
                |> List.choose Arrangement.pickVocals
                |> List.groupBy (fun x -> x.Japanese)
                |> List.exists (fun (_, list) -> list.Length > 1)

            if isError then Error ConflictingVocals else Ok()

        fun project ->
            let isValid =
                project.Arrangements
                |> List.choose Arrangement.pickInstrumental
                |> List.forall hasValidStringCount

            if isValid then Ok() else Error InvalidExtendedRangeStringCount

        fun project ->
            let isValid =
                project.Arrangements
                |> List.choose Arrangement.pickInstrumental
                |> List.forall hasValidExtendedTuning

            if isValid then Ok() else Error InvalidExtendedRangeTuning

        fun project ->
            let isError =
                DLCProject.getPackageType project = SharedPackage
                && hasExtendedMainWithStandard project

            if isError then Error ExtendedRangeMainArrangement else Ok()
    ]

/// Validates the project for missing files and other errors.
let validate (project: DLCProject) =
    (Ok(), validators)
    ||> List.fold (fun state validator -> Result.bind (fun () -> validator project) state)
