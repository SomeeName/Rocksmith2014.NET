module Rocksmith2014.Conversion.Midi

open Rocksmith2014.SNG
open Rocksmith2014.XML

/// The MIDI notes for each string in standard tuning.
let private standardTuningMidiNotes = [| 40; 45; 50; 55; 59; 64 |]

/// The MIDI notes for the strings of an eight string guitar and a six string bass in standard tuning.
let private eightStringGuitarMidiNotes = [| 30; 35; 40; 45; 50; 55; 59; 64 |]
let private sixStringBassMidiNotes = [| 23; 28; 33; 38; 43; 48 |]

let private addFret (openNote: int) (fret: sbyte) (capo: sbyte) =
    if capo > 0y && fret = 0y then
        openNote + int capo
    else
        openNote + int fret

/// Creates a MIDI note from the given properties.
let toMidiNote (string: int) (fret: sbyte) (tuning: int16 array) (capo: sbyte) (isBass: bool) =
    let offset = if isBass then -12 else 0

    addFret (standardTuningMidiNotes[string] + int tuning[string] + offset) fret capo

/// Returns the MIDI note of each open string of an extended range arrangement.
let private getExtendedOpenNotes (tuning: Tuning) =
    let offsets = ExtendedTuning.getOffsets tuning

    let standardNotes =
        match ExtendedTuning.getInstrument tuning with
        | ExtendedSNG.Instrument.Bass -> Array.truncate offsets.Length sixStringBassMidiNotes
        // Seven string guitar does not have the lowest string
        | _ -> Array.skip (eightStringGuitarMidiNotes.Length - offsets.Length) eightStringGuitarMidiNotes

    Array.map2 (fun note offset -> note + int offset) standardNotes offsets

/// Maps the array of frets into an array of MIDI notes.
let mapToMidiNotes (metaData: MetaData) (frets: sbyte array) =
    let toNote =
        if metaData.Tuning.IsExtendedRange then
            let openNotes = getExtendedOpenNotes metaData.Tuning
            fun string fret -> addFret openNotes[string] fret metaData.Capo
        else
            fun string fret ->
                toMidiNote string fret metaData.Tuning.Strings metaData.Capo metaData.ArrangementProperties.PathBass

    frets |> Array.mapi (fun string fret -> if fret = -1y then -1 else toNote string fret)
