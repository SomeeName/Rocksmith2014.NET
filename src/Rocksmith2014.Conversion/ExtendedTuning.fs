/// Tunings of seven and eight string guitar and five and six string bass.
module Rocksmith2014.Conversion.ExtendedTuning

open Rocksmith2014.SNG
open Rocksmith2014.XML

type private Instrument = ExtendedSNG.Instrument

/// Charter writes the tuning of a five or six string bass relative to E A D G B E instead of B E A D G C.
/// Its tunings with a low B string have the fifth value one higher than the fourth.
/// The limit of -3 is there so that small changes to a B E A D G C tuning are not matched.
let private isRelativeToGuitar (bassTuning: int16 array) =
    bassTuning[4] = bassTuning[3] + 1s && bassTuning[3] <= -3s

/// Converts the tuning of a five or six string bass to be relative to B E A D G C.
/// Must be done before the tuning is edited, since an edited tuning can look like one written by Charter.
let normalizeBassTuning (stringCount: int) (tuning: int16 array) =
    if tuning.Length >= stringCount && isRelativeToGuitar tuning then
        // The sixth value is not used when there are five strings
        tuning |> Array.mapi (fun i t -> if i < 4 then t + 5s elif i < stringCount then t + 4s else t)
    else
        tuning

/// Five and six strings are always a bass, seven and eight a guitar.
let getInstrument (stringCount: int) =
    match stringCount with
    | 5 | 6 -> Instrument.Bass
    | _ -> Instrument.Guitar

/// Returns the tuning offset for each string of the instrument.
let getOffsets (tuning: Tuning) =
    Array.truncate tuning.ExtendedStringCount tuning.Strings
