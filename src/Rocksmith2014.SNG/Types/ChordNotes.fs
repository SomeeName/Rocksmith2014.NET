namespace Rocksmith2014.SNG

open Rocksmith2014.Common
open System

[<CustomEquality; NoComparison>]
type ChordNotes =
    { Mask: NoteMask array
      BendData: BendData32 array
      SlideTo: int8 array
      SlideUnpitchTo: int8 array
      Vibrato: int16 array }

    interface IBinaryWritable with
        member this.Write(writer) =
            this.Mask |> Array.iter (LanguagePrimitives.EnumToValue >> writer.WriteUInt32)
            this.BendData |> Array.iter (fun b -> (b :> IBinaryWritable).Write writer)
            this.SlideTo |> Array.iter writer.WriteInt8
            this.SlideUnpitchTo |> Array.iter writer.WriteInt8
            this.Vibrato |> Array.iter writer.WriteInt16

    static member Read(reader: IBinaryReader, stringCount: int) =
        { Mask = Array.init stringCount (fun _ -> reader.ReadUInt32() |> LanguagePrimitives.EnumOfValue)
          BendData = Array.init stringCount (fun _ -> BendData32.Read reader)
          SlideTo = Array.init stringCount (fun _ -> reader.ReadInt8())
          SlideUnpitchTo = Array.init stringCount (fun _ -> reader.ReadInt8())
          Vibrato = Array.init stringCount (fun _ -> reader.ReadInt16()) }

    interface IEquatable<ChordNotes> with
        member this.Equals other =
            let rec test index =
                if index = this.Mask.Length then
                    true
                else
                    let isEqual =
                        this.Mask[index] = other.Mask[index] &&
                        this.SlideTo[index] = other.SlideTo[index] &&
                        this.SlideUnpitchTo[index] = other.SlideUnpitchTo[index] &&
                        this.Vibrato[index] = other.Vibrato[index] &&
                        this.BendData[index] = other.BendData[index]

                    if isEqual then
                        test (index + 1)
                    else
                        false

            this.Mask.Length = other.Mask.Length && test 0

    override this.Equals other =
        match other with
        | :? ChordNotes as cn ->
            (this :> IEquatable<_>).Equals cn
        | _ ->
            false

    override this.GetHashCode () =
        let mutable hash = 0
        for i = 0 to this.Mask.Length - 1 do
            hash <- hash + int this.Mask[i] * (i + 1)
        hash
