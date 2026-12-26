module ProjectTests

open Common
open Expecto
open Rocksmith2014.Charter
open System.Globalization

let private expectError (messagePart: string) load =
    match (try load () |> ignore; None with CharterProjectException message -> Some message) with
    | Some message -> Expect.stringContains message messagePart "Message is correct"
    | None -> failtest "There was no error."

[<Tests>]
let tests =
    testList "Project Tests" [
        testCase "Audio file name is read" <| fun _ ->
            Expect.equal (loadFixture "guitar6").AudioFile (Some "audio.ogg") "Name is correct"

            let project = loadEdited "guitar6" "audio.ogg" ""
            Expect.isNone project.AudioFile "There is no audio file"

        testCase "Vocals are read" <| fun _ ->
            let vocals = (loadFixture "vocals").Vocals |> List.exactlyOne

            Expect.equal vocals.Name "Main" "Name is correct"
            Expect.sequenceEqual
                (vocals.Vocals |> Seq.map (fun v -> v.Time, v.Length, v.Lyric, v.Note))
                [ 3000, 250, "ta-", 60uy; 3250, 250, "ta+", 255uy; 3750, 250, "hey", 255uy ]
                "Vocals are correct"

        testCase "Show lights are read" <| fun _ ->
            let showLights = (loadFixture "vocals").ShowLights

            Expect.sequenceEqual
                (showLights |> Seq.map (fun light -> light.Time, light.Note))
                [ 3000, 28uy; 3000, 67uy; 4250, 56uy ]
                "Show lights are correct"

        testCase "Positions outside of the beats use the nearest beat length" <| fun _ ->
            let project = loadEdited "vocals" "p=\"6 1/2\"" "p=\"12 1/2\""

            Expect.equal (Seq.last project.ShowLights).Time 7250 "Time is after the last beat"

        testCase "Negative positions are read with any system language" <| fun _ ->
            let culture = CultureInfo.CurrentCulture
            CultureInfo.CurrentCulture <- CultureInfo "ar-SA"

            try
                let project = loadEdited "vocals" "p=\"6 1/2\"" "p=\"-1 1/2\""
                Expect.equal (Seq.last project.ShowLights).Time 1000 "Time is the first beat"
            finally
                CultureInfo.CurrentCulture <- culture

        testCase "Newer format version gives an error" <| fun _ ->
            expectError "newer version" (fun () -> loadEdited "guitar6" "<chartFormatVersion>3" "<chartFormatVersion>4")

        testCase "Older format version gives an error" <| fun _ ->
            expectError "old version" (fun () -> loadEdited "guitar6" "<chartFormatVersion>3" "<chartFormatVersion>2")

        testCase "Other files give an error" <| fun _ ->
            expectError "not a Charter project" (fun () -> loadEdited "vocals" "project>" "song>")
            expectError "not valid XML" (fun () -> loadEdited "vocals" "</project>" "")

        testCase "Invalid values give an error" <| fun _ ->
            expectError "4 1/0" (fun () -> loadEdited "guitar6" "4 1/4" "4 1/0")
            expectError "UNKNOWN" (fun () -> loadEdited "guitar6" "CHORUS" "UNKNOWN")
            expectError "UNKNOWN" (fun () -> loadEdited "guitar6" "E_DROP_D" "UNKNOWN")
            expectError "../Lead" (fun () -> loadEdited "guitar6" "type=\"Lead\"" "type=\"../Lead\"")
            expectError "chord template 5" (fun () -> loadEdited "guitar6" "p=\"7 1/2\" templateId=\"1\"" "p=\"7 1/2\" templateId=\"5\"")
    ]
