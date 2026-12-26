module ExtendedRangeAttributesTests

open Expecto
open Rocksmith2014.Common.Manifest
open Rocksmith2014.DLCProject
open Rocksmith2014.DLCProject.Manifest
open Rocksmith2014.DLCProject.Manifest.AttributesCreation
open Rocksmith2014.SNG
open System.IO

let private testSng =
    Rocksmith2014.XML.InstrumentalArrangement.Load("instrumental.xml")
    |> Rocksmith2014.Conversion.ConvertInstrumental.xmlToSng

let private guitar stringCount =
    { testLead with ExtendedStringCount = Some stringCount }

let private bass stringCount =
    { guitar stringCount with Name = ArrangementName.Bass; RouteMask = RouteMask.Bass }

/// Creates an SNG with one chord. Each fret is the index of the string, and each finger the index + 10.
let private createSng (tuning: int16 array) =
    let stringCount = tuning.Length
    let chord =
        { Mask = ChordMask.None
          Frets = Array.init stringCount sbyte
          Fingers = Array.init stringCount (fun i -> sbyte i + 10y)
          Notes = Array.replicate stringCount -1
          Name = "Test" }

    { testSng with Chords = [| chord |]; Levels = Array.empty; MetaData = { testSng.MetaData with Tuning = tuning } }

let private create createFunc inst sng =
    let project = { testProject with Arrangements = [ Instrumental inst ] }
    createFunc project (FromInstrumental(inst, sng))

let private createBoth inst sng =
    [ create createAttributes inst sng
      create createAttributesHeader inst sng ]

let private toJson = Manifest.create >> Manifest.toJsonString

[<Tests>]
let tests =
    testList "Extended Range Attributes Tests" [
        for inst in [ bass 5; bass 6; guitar 7; guitar 8 ] do
            let stringCount = inst.ExtendedStringCount.Value

            testCase $"Tuning and marker are written for %i{stringCount} strings" <| fun _ ->
                let tuning = Array.init stringCount (fun i -> int16 -i)

                for attr in createBoth inst (createSng tuning) do
                    let json = toJson attr
                    let read = Manifest.fromJsonString json |> Manifest.getSingletonAttributes

                    Expect.equal attr.ExtendedRange (Some { Version = 1 }) "Marker is set"
                    Expect.equal (attr.Tuning.Value.ToArray()) tuning "Tuning is the same as in the SNG"
                    Expect.stringContains json $"\"string%i{stringCount - 1}\"" "Last string is in the JSON"
                    Expect.isFalse (json.Contains $"\"string%i{stringCount}\"") "There are no other strings in the JSON"
                    Expect.equal read.Tuning attr.Tuning "Tuning can be read"
                    Expect.equal read.ExtendedRange attr.ExtendedRange "Marker can be read"

        testCase "Standard arrangement has six strings and no marker" <| fun _ ->
            for attr in createBoth testLead testSng do
                let json = toJson attr

                Expect.stringContains json "\"string5\"" "Sixth string is in the JSON"
                Expect.isFalse (json.Contains "\"string6\"") "There is no seventh string"
                Expect.isFalse (json.Contains "ExtendedRange") "There is no marker"

        testCase "Chord templates only have the standard strings" <| fun _ ->
            let getTemplate inst stringCount =
                let attr = create createAttributes inst (createSng (Array.zeroCreate stringCount))
                attr.ChordTemplates[0]

            Expect.equal (getTemplate (guitar 7) 7).Frets [| 1y; 2y; 3y; 4y; 5y; 6y |] "Seven string guitar"
            Expect.equal (getTemplate (guitar 8) 8).Frets [| 2y; 3y; 4y; 5y; 6y; 7y |] "Eight string guitar"
            Expect.equal (getTemplate (bass 5) 5).Frets [| 1y; 2y; 3y; 4y; -1y; -1y |] "Five string bass"
            Expect.equal (getTemplate (bass 6) 6).Frets [| 1y; 2y; 3y; 4y; -1y; -1y |] "Six string bass"
            Expect.equal (getTemplate (guitar 7) 7).Fingers [| 11y; 12y; 13y; 14y; 15y; 16y |] "Fingers"

        testCase "Standard tuning property is set from the tuning of all strings" <| fun _ ->
            let getStandardTuning tuning =
                let attr = create createAttributes (guitar 7) (createSng tuning)
                attr.ArrangementProperties.Value.standardTuning

            Expect.equal (getStandardTuning [| 0s; 0s; 0s; 0s; 0s; 0s; 0s |]) 1uy "Standard tuning"
            Expect.equal (getStandardTuning [| -2s; 0s; 0s; 0s; 0s; 0s; 0s |]) 0uy "Lowest string is tuned down"

        testCase "Power chord root can be on the D string or lower" <| fun _ ->
            let powerChordId = 35

            let hasPowerChord rootString =
                let sng = createSng (Array.zeroCreate 7)
                let frets = Array.init 7 (fun i -> if i = rootString then 5y elif i = rootString + 1 then 7y else -1y)
                let phraseIteration = testSng.PhraseIterations[0]
                let note =
                    { testSng.Levels[0].Notes[0] with
                        Mask = NoteMask.Chord ||| NoteMask.DoubleStop
                        ChordId = 0
                        Time = phraseIteration.EndTime }

                { sng with
                    Chords = [| { sng.Chords[0] with Frets = frets } |]
                    Levels = [| { testSng.Levels[0] with Notes = [| note |] } |] }
                |> create createAttributes (guitar 7)
                |> _.Techniques.Values
                |> Seq.collect _.Values
                |> Seq.exists (Array.contains powerChordId)

            Expect.isTrue (hasPowerChord 0) "Added string"
            Expect.isTrue (hasPowerChord 3) "D string"
            Expect.isFalse (hasPowerChord 4) "G string"

        testCase "Imported standard arrangement always has six tuning values" <| fun _ ->
            let getImportedTuning tuning =
                let attr = create createAttributes testLead testSng
                attr.Tuning <- Some(Tuning.FromArray tuning)
                let targetPath = Path.GetTempFileName()

                try
                    match PsarcImportUtils.importInstrumental Array.empty "test" targetPath attr None testSng with
                    | Instrumental inst, _ -> inst.Tuning
                    | _ -> failwith "Wrong arrangement type"
                finally
                    File.Delete targetPath

            Expect.equal (getImportedTuning [| 1s; 2s; 3s; 4s; 5s |]) [| 1s; 2s; 3s; 4s; 5s; 0s |] "Five strings"
            Expect.equal (getImportedTuning [| 1s; 2s; 3s; 4s; 5s; 6s; 7s |]) [| 1s; 2s; 3s; 4s; 5s; 6s |] "Seven strings"
    ]
