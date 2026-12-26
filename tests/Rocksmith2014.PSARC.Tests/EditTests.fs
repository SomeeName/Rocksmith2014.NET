module EditTests

open Expecto
open Rocksmith2014.PSARC
open System.IO

let copyToMemory (fileName: string) =
    task {
        use file = File.OpenRead(fileName)
        let memory = new MemoryStream(int file.Length)
        do! file.CopyToAsync(memory)
        memory.Position <- 0L
        return memory
    }

let options = { Mode = InMemory; EncryptTOC = true }

[<Tests>]
let editTests =
    testList "Edit Files" [
        testTask "Manifest is same after null edit" {
            use! memory = copyToMemory "test_edit_p.psarc"
            use psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest

            do! psarc.Edit(options, id)

            Expect.sequenceContainsOrder psarc.Manifest oldManifest "Manifest is unchanged"
        }

        testTask "Can be read after editing" {
            use! memory = copyToMemory "test_edit_p.psarc"
            let psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest
            let oldToc = psarc.TOC

            do! psarc.Edit(options, id)
            memory.Position <- 0L
            let psarc2 = PSARC.Read(memory)

            Expect.sequenceEqual psarc2.Manifest oldManifest "Manifest is unchanged"
            for i = 0 to psarc2.TOC.Count - 1 do
                Expect.equal psarc2.TOC.[i].Length oldToc.[i].Length "File length is same"
        }

        testTask "Can remove files" {
            use! memory = copyToMemory "test_edit_p.psarc"
            let psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest
            let oldSize = memory.Length

            // Remove all files ending in "wem" from the archive
            do! psarc.Edit(options, (List.filter (fun x -> not <| x.Name.EndsWith "wem")))
            memory.Position <- 0L
            let psarc2 = PSARC.Read(memory)

            Expect.equal psarc2.Manifest.Length (oldManifest.Length - 2) "Manifest size is correct"
            Expect.isTrue (memory.Length < oldSize) "Size is smaller"
        }

        testTask "Can add a file" {
            use! memory = copyToMemory "test_edit_p.psarc"
            let psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest
            let fileToAdd =
                { Name = "test/test.dll"
                  Data = File.OpenRead("Rocksmith2014.PSARC.dll") }

            do! psarc.Edit(options, (fun files -> fileToAdd :: files))

            Expect.equal psarc.Manifest.Length (oldManifest.Length + 1) "Manifest size is correct"
            Expect.equal psarc.Manifest.[0] fileToAdd.Name "Name in manifest is correct"
            Expect.isFalse fileToAdd.Data.CanRead "Data stream has been disposed"
        }

        testTask "Can reorder files" {
            use! memory = copyToMemory "test_edit_p.psarc"
            let psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest

            do! psarc.Edit(options, (fun files ->
                let first = List.head files
                (List.tail files) @ [ first ]))

            Expect.equal psarc.Manifest.Length oldManifest.Length "Manifest size is same"
            Expect.equal psarc.Manifest.[psarc.Manifest.Length - 1] oldManifest.[0] "First file is now last"
        }

        testTask "Can rename files" {
            use! memory = copyToMemory "test_edit_p.psarc"
            let psarc = PSARC.Read(memory)
            let oldManifest = psarc.Manifest

            do! psarc.Edit(options, List.mapi (fun i item ->
                if i = 0 then { item with Name = "new name" } else item))

            Expect.equal psarc.Manifest.Length oldManifest.Length "Manifest size is same"
            Expect.equal psarc.Manifest.[0] "new name" "File name is changed"
        }

        testTask "Can create a package for the RS Extended Range mod" {
            let path = Path.GetTempFileName()
            let content = "test"B

            try
                do! PSARC.CreateExtendedRange(path, [ { Name = "test.txt"; Data = new MemoryStream(content) } ])
                let bytes = File.ReadAllBytes(path)

                Expect.sequenceEqual bytes[..3] "PSXR"B "File identifier is correct"
                Expect.sequenceEqual bytes[28..31] (Array.zeroCreate 4) "Archive flags are not set"

                use memory = new MemoryStream()
                memory.Write(bytes, 0, bytes.Length)
                memory.Position <- 0L
                use psarc = PSARC.Read(memory)
                Expect.isTrue psarc.IsExtendedRange "The package is for the mod"
                Expect.equal psarc.Manifest [ "test.txt" ] "File name is correct"

                do! psarc.InflateFile("test.txt", path)
                Expect.sequenceEqual (File.ReadAllBytes(path)) content "File content is correct"

                do! psarc.Edit(EditOptions.Default, id)
                Expect.sequenceEqual (memory.ToArray()) bytes "The package does not change when it is saved again"
            finally
                File.Delete(path)
        }
    ]
