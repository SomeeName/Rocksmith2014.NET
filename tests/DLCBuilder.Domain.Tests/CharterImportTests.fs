module CharterImportTests

open DLCBuilder
open Elmish
open Expecto
open Rocksmith2014.Common
open Rocksmith2014.DLCProject
open Rocksmith2014.XML
open System
open System.IO

/// Copies a test project into a new directory after changing its text, and deletes the directory after the test.
let private withProject name (edit: string -> string) test =
    let directory = Directory.CreateTempSubdirectory().FullName

    try
        let extension = if name = "guitar-and-bass" then "dcproj" else "rscp"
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
                    Expect.equal inst.XmlPath (Path.Combine(directory, "DLC Builder", "dlcb_Lead_1.xml")) "XML file is in its own folder"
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

        testCase "The only lyrics of a song are its normal vocals" <| fun _ ->
            withProject "vocals" (fun text -> text.Replace("text=\"hey\"", "text=\"ヘイ\"")) (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState
                let vocals = state.Project.Arrangements |> List.choose Arrangement.pickVocals |> List.exactlyOne

                Expect.isFalse vocals.Japanese "Vocals are not Japanese")

        testCase "Font next to the project is used for the Japanese vocals" <| fun _ ->
            for files, hasFont in [ [ "lyrics.dds"; "lyrics.glyphs.xml" ], true; [ "lyrics.dds" ], false ] do
                withProject "guitar-and-bass" id (fun directory path ->
                    for file in files do File.WriteAllText(Path.Combine(directory, file), "")

                    let state, _ = Main.update (AddArrangements [| path |]) initialState
                    let font = if hasFont then Some(Path.Combine(directory, "lyrics.dds")) else None

                    Expect.sequenceEqual
                        (state.Project.Arrangements |> List.choose Arrangement.pickVocals |> List.map _.CustomFont)
                        [ None; font ]
                        "Only the Japanese vocals can have the font")

        testCase "Project with the extension .dcproj is added" <| fun _ ->
            withProject "guitar-and-bass" id (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal
                    (getFileNames state)
                    [ "dlcb_Bass_2.xml"; "dlcb_JVocals_2_Track2.xml"; "dlcb_Lead_1.xml"; "dlcb_Vocals_1_Main.xml" ]
                    "Files are correct"
                Expect.sequenceEqual
                    (state.Project.Arrangements |> List.choose Arrangement.pickVocals |> List.map _.Japanese)
                    [ false; true ]
                    "Only the vocals with Japanese lyrics are Japanese"
                Expect.equal state.Modal NoModal "There is no error")

        testCase "Song information of a .dcproj project is used" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                let audioPath = Path.Combine(directory, "audio.wav")
                let coverPath = Path.Combine(directory, "cover.png")
                writeWaveFile audioPath 9
                File.WriteAllText(coverPath, "")

                let { Project = project }, cmd = Main.update (AddArrangements [| path |]) initialState

                Expect.equal project.Title { Value = "Test Title"; SortValue = "Title Sort" } "Title is correct"
                Expect.equal project.ArtistName { Value = "Test Artist"; SortValue = "Artist, Test" } "Artist is correct"
                Expect.equal project.AlbumName { Value = "Test Album"; SortValue = "Album Sort" } "Album is correct"
                Expect.equal project.JapaneseTitle (Some "テスト曲") "Japanese title is correct"
                Expect.equal project.JapaneseArtistName (Some "テスト") "Japanese artist is correct"
                Expect.equal project.Year 2020 "Year is correct"
                Expect.equal project.DLCKey "TestKey1" "DLC key has only valid characters"
                Expect.equal project.AudioFile { Path = audioPath; Volume = -9.5 } "Audio file is correct"
                Expect.equal project.AudioPreviewFile.Volume -8.5 "Preview volume is correct"
                Expect.equal project.AudioPreviewStartTime (Some(TimeSpan.FromSeconds 1.5)) "Preview start is correct"
                Expect.sequenceEqual
                    (project.Tones |> List.map (fun tone -> tone.Key, tone.Name, tone.Volume))
                    [ "clean", "Clean Tone", -18.0; "lead", "Lead Tone", -15.0 ]
                    "Tones are correct"
                Expect.equal
                    (getMessages cmd)
                    [ ReadAudioLength; EditProject(SetAlbumArt coverPath) ]
                    "Volumes are not calculated")

        testCase "Song information that is already set is not replaced" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                writeWaveFile (Path.Combine(directory, "audio.wav")) 9
                File.WriteAllText(Path.Combine(directory, "cover.png"), "")
                let text value = { Value = value; SortValue = value }

                let project =
                    { initialState.Project with
                        Title = text "Title"
                        ArtistName = text "Artist"
                        AlbumName = text "Album"
                        JapaneseTitle = Some "曲"
                        JapaneseArtistName = Some "人"
                        Year = 1999
                        DLCKey = "UserKey"
                        AlbumArtFile = "user.png"
                        AudioFile = { Path = "user.wav"; Volume = -5.0 }
                        AudioPreviewFile = { Path = "user_preview.wav"; Volume = -4.0 }
                        AudioPreviewStartTime = Some(TimeSpan.FromSeconds 20.0)
                        Tones = [ { testTone with Key = "clean" } ] }

                let state, cmd = Main.update (AddArrangements [| path |]) { initialState with Project = project }
                let tones = state.Project.Tones |> List.map (fun tone -> tone.Key, tone.Name)

                Expect.equal { state.Project with Arrangements = []; Tones = project.Tones } project "Nothing was changed"
                Expect.equal tones [ "lead", "Lead Tone"; "clean", testTone.Name ] "Only the missing tone was added"
                Expect.isEmpty (getMessages cmd) "There is no message")

        testCase "Song information is used if a Charter project is added first" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                let audioPath = Path.Combine(directory, "audio.wav")
                writeWaveFile audioPath 9
                writeWaveFile (Path.Combine(directory, "charter.wav")) 9
                let charterPath = Path.Combine(directory, "first.rscp")
                File.WriteAllText(charterPath, File.ReadAllText("guitar6.rscp").Replace("audio.ogg", "charter.wav"))

                let { Project = project }, _ = Main.update (AddArrangements [| charterPath; path |]) initialState

                Expect.equal project.ArtistName.SortValue "Artist, Test" "Artist sort name is correct"
                Expect.equal project.DLCKey "TestKey1" "DLC key is correct"
                Expect.equal project.JapaneseTitle (Some "テスト曲") "Japanese title is correct"
                Expect.equal project.JapaneseArtistName (Some "テスト") "Japanese artist is correct"
                Expect.equal project.AudioPreviewStartTime (Some(TimeSpan.FromSeconds 1.5)) "Preview start is correct"
                Expect.equal project.AudioFile { Path = audioPath; Volume = -9.5 } "Audio file with a volume is used")

        testCase "Song information of the first of two .dcproj projects is used" <| fun _ ->
            withProject "guitar-and-bass" id (fun directory path ->
                let secondPath = Path.Combine(directory, "second.dcproj")
                File.WriteAllText(secondPath, File.ReadAllText(path).Replace("テスト曲", "別の曲").Replace("TestKey-1", "OtherKey-1"))

                let { Project = project }, _ = Main.update (AddArrangements [| path; secondPath |]) initialState

                Expect.equal project.DLCKey "TestKey1" "DLC key is correct"
                Expect.equal project.JapaneseTitle (Some "テスト曲") "Japanese title is correct")

        testCase "Tones with the same key in two projects are added once" <| fun _ ->
            withProject "guitar-and-bass" id (fun directory path ->
                let secondPath = Path.Combine(directory, "second.dcproj")
                File.Copy(path, secondPath)

                let state, _ = Main.update (AddArrangements [| path; secondPath |]) initialState

                Expect.equal (state.Project.Tones |> List.map (fun tone -> tone.Key)) [ "clean"; "lead" ] "Tones are correct")

        testCase "Audio file of a .dcproj project is converted if this is enabled" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                let audioPath = Path.Combine(directory, "audio.wav")
                writeWaveFile audioPath 9
                let state = { initialState with Config = { initialState.Config with AutoAudioConversion = true } }

                let _, cmd = Main.update (AddArrangements [| path |]) state

                Expect.equal
                    (getMessages cmd)
                    [ ToolsMsg(ConvertAudioToWem [| audioPath |]); ReadAudioLength ]
                    "Messages are correct")

        testCase "Album art in a format that DLC Builder can't use is not set" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("cover.png", "cover.webp")) (fun directory path ->
                File.WriteAllText(Path.Combine(directory, "cover.webp"), "")

                let _, cmd = Main.update (AddArrangements [| path |]) initialState

                Expect.isEmpty (getMessages cmd) "There is no message")

        testCase "Artist sort name is not used for the artist of another file" <| fun _ ->
            withProject "guitar-and-bass" id (fun _ path ->
                let update files = (Main.update (AddArrangements files) initialState |> fst).Project.ArtistName

                Expect.equal (update [| path; "instrumental.xml" |]) (update [| "instrumental.xml" |]) "Artist is from the XML file")

        testCase "Volume of a preview file that is already set is not replaced" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("audio.ogg", "audio.wav")) (fun directory path ->
                writeWaveFile (Path.Combine(directory, "audio.wav")) 9
                let preview: AudioFile = { Path = "user_preview.wav"; Volume = -4.0 }
                let state = { initialState with Project = { initialState.Project with AudioPreviewFile = preview } }

                let state, _ = Main.update (AddArrangements [| path |]) state

                Expect.equal state.Project.AudioPreviewFile preview "Preview file was not changed"
                Expect.equal state.Project.AudioFile.Volume -9.5 "Volume of the audio file is from the project")

        testCase "Tone that can't be used gives an error" <| fun _ ->
            withProject "guitar-and-bass" (fun text -> text.Replace("\"-15.000\"", "15")) (fun _ path ->
                let state, _ = Main.update (AddArrangements [| path |]) initialState

                Expect.equal (state.Project.Tones |> List.map (fun tone -> tone.Key)) [ "clean" ] "Other tone was added"
                Expect.hasLength state.Project.Arrangements 4 "Arrangements were added"

                match state.Modal with
                | ErrorMessage _ -> ()
                | _ -> failtest "Expected an error message")

        testCase "Existing files are not replaced" <| fun _ ->
            withProject "guitar6" id (fun directory path ->
                let importDirectory = Directory.CreateDirectory(Path.Combine(directory, CharterImport.folderName)).FullName
                let existingFile = Path.Combine(importDirectory, "dlcb_Lead_1.xml")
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

        testCase "Files outside of the project folder are used, but not from the network" <| fun _ ->
            // These prefixes make a local path look like a network path on Windows
            for prefix, isUsed in [ "", true; @"\\?\", false; "//?/", false; @"\??\", false ] do
                withProject "guitar-and-bass" id (fun directory path ->
                    let audioPath = Path.Combine(directory, "audio.wav")
                    let coverPath = Path.Combine(directory, "cover.png")
                    writeWaveFile audioPath 1
                    File.WriteAllText(coverPath, "")

                    let projectDirectory = Directory.CreateDirectory(Path.Combine(directory, "project")).FullName
                    let projectPath = Path.Combine(projectDirectory, Path.GetFileName path)
                    let text =
                        File.ReadAllText(path)
                            .Replace("audio.ogg", prefix + audioPath)
                            .Replace("cover.png", prefix + coverPath)
                    File.WriteAllText(projectPath, text)

                    let imported = CharterImport.import projectPath

                    Expect.equal imported.AudioFile (if isUsed then Some audioPath else None) "Audio file is correct"
                    Expect.equal imported.AlbumArtFile (if isUsed then Some coverPath else None) "Album art is correct")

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
                    Expect.stringContains message "newer version of the chart editor" "Reason is shown"
                | _ ->
                    failtest "Expected an error message"

                Expect.equal (getFileNames state) [ "instrumental.xml" ] "Other files are still added"
                Expect.hasLength (Directory.GetFileSystemEntries directory) 1 "No files were written")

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
            for audioFile in [ "audio.wav"; "audio.flac" ] do
                let messages =
                    StateUtils.handleFilesDrop initialState.Config [ "project.rscp"; audioFile ]
                    |> Cmd.batch
                    |> getMessages

                Expect.equal
                    messages
                    [ SetAudioFile audioFile; AddArrangements [| "project.rscp" |] ]
                    "The audio file of the project does not replace it"
    ]
