module internal Rocksmith2014.Charter.ChordTemplates

open System.Text.RegularExpressions
open System.Xml.Linq
open Rocksmith2014.XML
open ProjectXml
open Tunings

type StringValue = { String: int; Value: int }

/// Marks chords that get the Nop flag of the game, only used in the display name.
[<Literal>]
let NopSuffix = "-nop"

/// Reads a list of values for some of the strings, for example "0=1,1=3".
let private readStringValues name element =
    match tryAttribute name element with
    | None | Some "" ->
        Array.empty
    | Some values ->
        values.Split(',')
        |> Array.map (fun pair ->
            match pair.Split('=') with
            | [| string; value |] -> { String = parseInt name string; Value = parseInt name value }
            | _ -> fail $"The project file has an invalid chord template: \"%s{values}\".")
        |> Array.sortBy (fun x -> x.String)

let readFrets element = readStringValues "frets" element
let readFingers element = readStringValues "fingers" element

/// Charter exports the chord names in the same notation that it uses for the names it suggests.
let private convertName (name: string) =
    let name = Regex.Replace(name, "Maj|maj|M|Δ", "Maj")
    let name = Regex.Replace(name, "min|m|-", "m")
    name.Replace("dim", "°").Replace("+", "aug")

let read (tuning: ChartTuning) (element: XElement) =
    let toArray values =
        let result = Array.create tuning.Offsets.Length -1y

        for { String = string; Value = value } in values do
            if string < 0 || string >= result.Length then
                fail $"A chord uses string %i{string + 1}, but the arrangement has %i{tuning.StringCount} strings."

            result[string] <- sbyte value

        result

    let name = tryAttribute "chordName" element |> Option.defaultValue ""

    let displayName =
        if isSet "forceRS" element || (isFromDotCharter element && isSet "arpeggio" element) then name + "-arp"
        elif isSet "nop" element then name + NopSuffix
        else name

    let chordName = if isFromDotCharter element then name else convertName name

    ChordTemplate(chordName, displayName, toArray (readFingers element), toArray (readFrets element))
