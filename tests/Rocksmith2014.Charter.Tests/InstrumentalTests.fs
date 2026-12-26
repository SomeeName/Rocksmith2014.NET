module InstrumentalTests

open Common
open Expecto

let private loadGuitar () = (loadFixture "guitar6").Instrumentals |> List.exactlyOne

[<Tests>]
let tests =
    testList "Instrumental Arrangement Tests" [
        testCase "Metadata is read" <| fun _ ->
            let metadata = loadGuitar().MetaData

            Expect.equal metadata.Title "Test Title" "Title is correct"
            Expect.equal metadata.ArtistName "Test Artist" "Artist name is correct"
            Expect.equal metadata.ArtistNameSort "Artist, Test" "Artist sort name is correct"
            Expect.equal metadata.AlbumName "Test Album" "Album name is correct"
            Expect.equal metadata.AlbumYear 2020 "Year is correct"
            Expect.equal metadata.Arrangement "Lead" "Arrangement type is correct"
            Expect.equal metadata.Capo 2y "Capo is correct"
            Expect.equal metadata.CentOffset -12.5f "Cent offset is correct"
            Expect.equal metadata.SongLength 6500 "Song length is the time of the last beat"
            Expect.equal metadata.AverageTempo 120f "Average tempo is correct"

        testCase "Beats get measure numbers" <| fun _ ->
            let beats = loadGuitar().Ebeats

            Expect.equal beats.Count 12 "All beats are there"
            Expect.equal beats[5].Time 3500 "Time is cut to whole milliseconds"
            Expect.sequenceEqual
                (beats |> Seq.map (fun beat -> beat.Measure))
                [ 1s; -1s; -1s; -1s; 2s; -1s; -1s; -1s; 3s; -1s; -1s; 4s ]
                "Measures are correct"

        testCase "Tones are read, the base tone is the first one" <| fun _ ->
            let tones = loadGuitar().Tones

            Expect.equal tones.BaseToneName "clean" "Base tone is correct"
            Expect.sequenceEqual tones.Names [ "clean"; "lead"; null; null ] "Names are correct"
            Expect.sequenceEqual
                (tones.Changes |> Seq.map (fun change -> change.Name, change.Time, change.Id))
                [ "lead", 3500, 1uy; "clean", 4500, 0uy ]
                "Changes are correct"
    ]
