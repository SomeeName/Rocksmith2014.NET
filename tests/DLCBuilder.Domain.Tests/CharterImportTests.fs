module CharterImportTests

open DLCBuilder
open Elmish
open Expecto
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO

/// Copies a test project into a new directory after changing its text, and deletes the directory after the test.
let private withProject name (edit: string -> string) test =
    let directory = Directory.CreateTempSubdirectory().FullName

    try
        let extension = if name = "dotcharter" then "dcproj" else "rscp"
        let path = Path.Combine(directory, $"project.{extension}")
        File.WriteAllText(path, edit (File.ReadAllText $"{name}.{extension}"))
        test directory path
    finally
        Directory.Delete(directory, recursive = true)

/// Silent mono audio with 16 bits per sample.
let private writeWaveFile path seconds =
    let sampleRate = 8000
    let bytesPerSample = 2
    let dataLength = seconds * sampleRate * bytesPerSample

    use writer = new BinaryWriter(File.Create path)
    writer.Write("RIFF"B)
    writer.Write(36 + dataLength)
    writer.Write("WAVEfmt "B)
    writer.Write(16)
    writer.Write(1s)
    writer.Write(1s)
    writer.Write(sampleRate)
    writer.Write(sampleRate * bytesPerSample)
    writer.Write(int16 bytesPerSample)
    writer.Write(16s)
    writer.Write("data"B)
    writer.Write(dataLength)
    writer.Write(Array.zeroCreate<byte> dataLength)

let private getMessages (cmd: Cmd<Msg>) =
    let messages = ResizeArray()
    cmd |> List.iter (fun effect -> effect messages.Add)
    List.ofSeq messages

let private getFileNames (state: State) =
    state.Project.Arrangements |> List.map (Arrangement.getFile >> Path.GetFileName) |> List.sort

[<Tests>]
let tests =
    testList "Charter Import Tests" [
        testCase "Arrangement of a project is added" <| fun _ ->
            withProject "guitar6" id (fun directory path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                match state.Project.Arrangements with
                | [ Instrumental inst ] ->
                    Expect.equal inst.XmlPath (Path.Combine(directory, "dlcb_Lead_1.xml")) "XML file is next to the project"
                    Expect.equal inst.RouteMask RouteMask.Lead "Route mask is correct"
                    Expect.equal inst.BaseTone "clean" "Base tone is correct"
                    Expect.sequenceEqual inst.Tones [ "clean"; "lead" ] "Tones are correct"
                | _ ->
                    failtest "Expected one instrumental arrangement"

                Expect.equal state.Project.Title.Value "Test Title" "Title is set"
                Expect.equal state.Modal NoModal "There is no error")

        testCase "Arrangements with extra strings are added" <| fun _ ->
            for name, stringCount in [ "guitar7", Some 7; "guitar8", Some 8; "bass4", None; "bass5", Some 5 ] do
                withProject name id (fun _ path ->
                    let state, _ = Main.update (AddArrangements [| path |]) initialState
                    let inst = state.Project.Arrangements |> List.choose Arrangement.pickInstrumental |> List.exactlyOne

                    Expect.equal inst.ExtendedStringCount stringCount $"String count of {name} is correct")

        testCase "Vocals and show lights are added, XML files in the same import too" <| fun _ ->
            withProject "vocals" id (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path; "instrumental.xml" |]) initialState

                Expect.equal
                    (getFileNames state)
                    [ "dlcb_Showlights.xml"; "dlcb_Vocals_1_Main.xml"; "instrumental.xml" ]
                    "Files are correct")

        testCase "Vocals can be named so that they are recognized as Japanese" <| fun _ ->
            withProject "vocals" (fun text -> text.Replace("Main", "J-Vocals")) (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState
                let vocals = state.Project.Arrangements |> List.choose Arrangement.pickVocals |> List.exactlyOne

                Expect.isTrue vocals.Japanese "Vocals are Japanese")

        testCase "DotCharter project is added" <| fun _ ->
            withProject "dotcharter" id (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal
                    (getFileNames state)
                    [ "dlcb_Bass_2.xml"; "dlcb_Lead_1.xml"; "dlcb_Vocals_1_Main.xml"; "dlcb_Vocals_2_Track2.xml" ]
                    "Files are correct"
                Expect.equal state.Modal NoModal "There is no error")

        testCase "Existing files are not replaced" <| fun _ ->
            withProject "guitar6" id (fun directory path ->
                let existingFile = Path.Combine(directory, "dlcb_Lead_1.xml")
                File.WriteAllText(existingFile, "user file")

                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal (File.ReadAllText existingFile) "user file" "File was not changed"
                Expect.equal (getFileNames state) [ "dlcb_Lead_1_2.xml" ] "Another name was used")

        testCase "Audio file is set and its length is used as the song length" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                let audioPath = Path.Combine(directory, "audio.wav")
                writeWaveFile audioPath 9

                let state, cmd = Main.update (AddArrangements [| path |]) initialState
                let arr = InstrumentalArrangement.Load(Arrangement.getFile state.Project.Arrangements.Head)

                Expect.equal (getMessages cmd) [ SetAudioFile audioPath ] "Message is correct"
                Expect.equal arr.MetaData.SongLength 9000 "Song length is correct")

        testCase "Audio file that is already set is not replaced" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                writeWaveFile (Path.Combine(directory, "audio.wav")) 9
                let audioFile = { initialState.Project.AudioFile with Path = "other.wav" }
                let state = { initialState with Project = { initialState.Project with AudioFile = audioFile } }

                let _, cmd = Main.update (AddArrangements [| path |]) state

                Expect.isEmpty (getMessages cmd) "There is no message")

        testCase "Missing audio file is not set" <| fun _ ->
            withProject "guitar6" id (fun _ path ->
                let _, cmd = Main.update (AddArrangements [| path |]) initialState

                Expect.isEmpty (getMessages cmd) "There is no message")

        testCase "Audio file in a format that DLC Builder can't use is not set" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("audio.ogg", "audio.mp3")) (fun directory path ->
                File.WriteAllText(Path.Combine(directory, "audio.mp3"), "")

                let state, cmd = Main.update (AddArrangements [| path |]) initialState

                Expect.isEmpty (getMessages cmd) "There is no message"
                Expect.equal (getFileNames state) [ "dlcb_Lead_1.xml" ] "Arrangement is added")

        testCase "Characters that the game does not have are replaced" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("Test Title", "Tést Tőtle")) (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal state.Project.Title.Value "Tést Totle" "Only the missing letter was changed")

        testCase "Emojis are left out" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("Test Artist", "Test🎸 Artist")) (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal state.Project.ArtistName.Value "Test Artist" "Artist name is correct")

        testCase "Project that can't be read gives an error" <| fun _ ->
            withProject "guitar6" (fun text -> text.Replace("Version>3", "Version>99")) (fun directory path ->
                let state, _ = Main.update (AddArrangements [| path; "instrumental.xml" |]) initialState

                match state.Modal with
                | ErrorMessage (message, None) ->
                    Expect.stringContains message "project.rscp" "File is named"
                    Expect.stringContains message "newer version of Charter" "Reason is shown"
                | _ ->
                    failtest "Expected an error message"

                Expect.equal (getFileNames state) [ "instrumental.xml" ] "Other files are still added"
                Expect.hasLength (Directory.GetFiles directory) 1 "No files were written")

        testCase "Dropped project is added like an arrangement file" <| fun _ ->
            let messages =
                StateUtils.handleFilesDrop initialState.Config [ "project.rscp"; "project.dcproj"; "arr.xml"; "tone.tone2014.xml" ]
                |> Cmd.batch
                |> getMessages

            Expect.equal
                messages
                [ AddArrangements [| "project.rscp"; "project.dcproj"; "arr.xml" |]; ImportTonesFromFile "tone.tone2014.xml" ]
                "Messages are correct"

        testCase "Dropped audio file is set before the project is added" <| fun _ ->
            let messages =
                StateUtils.handleFilesDrop initialState.Config [ "project.rscp"; "audio.wav" ]
                |> Cmd.batch
                |> getMessages

            Expect.equal
                messages
                [ SetAudioFile "audio.wav"; AddArrangements [| "project.rscp" |] ]
                "The audio file of the project does not replace it"
    ]
