namespace Rocksmith2014.Charter

/// The project file can't be used. The message says why.
exception CharterProjectException of message: string with
    override this.Message = this.message

/// Functions for reading the XML of a project file.
module internal ProjectXml =
    open System
    open System.Globalization
    open System.Xml.Linq

    type Beat =
        { Time: float
          BeatsInMeasure: string
          NoteValue: string
          IsMeasureStart: bool }

    let fail message = raise (CharterProjectException message)

    let private invalidValue name value =
        fail $"The project file has an invalid value for \"%s{name}\": \"%s{value}\"."

    let tryAttribute (name: string) (element: XElement) =
        element.Attribute(name) |> Option.ofObj |> Option.map (fun a -> a.Value)

    let attribute name element =
        match tryAttribute name element with
        | Some value -> value
        | None -> fail $"The attribute \"%s{name}\" is missing from an element \"%s{element.Name.LocalName}\" in the project file."

    let hasAttribute name element = Option.isSome (tryAttribute name element)

    /// Arrangements use "true", everything else uses "T".
    let isSet name element =
        match tryAttribute name element with
        | Some ("T" | "true") -> true
        | _ -> false

    let parseInt name (value: string) =
        match Int32.TryParse(value, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
        | true, number -> number
        | false, _ -> invalidValue name value

    let parseDecimal name (value: string) =
        match Decimal.TryParse(value, NumberStyles.Float, CultureInfo.InvariantCulture) with
        | true, number -> number
        | false, _ -> invalidValue name value

    let tryParseInt64 (value: string) =
        Int64.TryParse(value, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture)

    /// A value of null removes the attribute.
    let setValue (name: string) (value: obj) (element: XElement) =
        element.SetAttributeValue(name, value)

    let remove name element = setValue name null element

    let mark name element = setValue name "T" element

    let tryIntAttribute name element =
        tryAttribute name element |> Option.map (parseInt name)

    let intAttribute name element =
        attribute name element |> parseInt name

    /// Returns the elements in the list that has the given name.
    let listItems (name: string) (element: XElement) =
        match element.Element(name) with
        | null -> List.empty
        | list -> List.ofSeq (list.Elements())

    let childValue (name: string) (element: XElement) =
        match element.Element(name) with
        | null -> String.Empty
        | child -> child.Value

    /// The programs save the same format, but do some things differently when they export an arrangement.
    let isFromDotCharter (element: XElement) =
        not (isNull (element.Document.Root.Element "dcWriterVersion"))

    let readBeat (element: XElement) =
        let time = attribute "t" element
        let signature = attribute "sig" element

        match Double.TryParse(time, NumberStyles.Float, CultureInfo.InvariantCulture), signature.Split('/') with
        | (true, time), [| beatsInMeasure; noteValue |] ->
            { Time = time
              BeatsInMeasure = beatsInMeasure
              NoteValue = noteValue
              IsMeasureStart = isSet "bar" element }
        | (false, _), _ -> invalidValue "t" time
        | _ -> invalidValue "sig" signature

    let private getTime (beats: Beat array) beat fraction =
        let last = beats.Length - 1

        if beat < last then
            let start = beats[max beat 0].Time
            start + fraction * (beats[max (beat + 1) 0].Time - start)
        else
            // The last beat length is also used for positions after the last beat
            let previous = beats[last - 1].Time
            let beatLength = beats[last].Time - previous
            previous + beatLength * float (beat - last + 1) + fraction * beatLength

    /// Returns the time in milliseconds for a position: "12 1/4" is a quarter of the way from beat 12 to the next beat.
    let parsePosition (beats: Beat array) (position: string) =
        match position.Split(' ', '/') |> Array.map tryParseInt64 with
        | [| (true, beat); (true, numerator); (true, denominator) |] when denominator > 0L ->
            let wholeBeats = floor (float numerator / float denominator) |> int64
            let fraction = float (numerator - wholeBeats * denominator) / float denominator
            getTime beats (int (beat + wholeBeats)) fraction
        | _ ->
            invalidValue "position" position

    /// Returns the time of the element in milliseconds. It is cut to whole milliseconds with `int`, as Charter does.
    let startTime beats element =
        attribute "p" element |> parsePosition beats

    let endTime beats element =
        attribute "ep" element |> parsePosition beats

    let sortByTime beats name (parent: XElement) =
        match parent.Element(name: string) with
        | null -> ()
        | list -> list.ReplaceNodes(list.Elements() |> Seq.sortBy (startTime beats) |> Array.ofSeq)
