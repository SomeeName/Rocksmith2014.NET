module ProjectWriterTests

open Expecto
open Rocksmith2014.EOF
open Rocksmith2014.XML
open System.IO

[<Tests>]
let tests =
    testList "EOF project writer tests" [
        test "Extended range arrangement is refused before the file is written" {
            let path = Path.GetTempFileName()

            try
                File.WriteAllText(path, "original")
                let arr = InstrumentalArrangement()
                arr.MetaData.Tuning.SetExtendedStringCount(7)
                let project =
                    { PartGuitar = [| { Data = arr; CustomName = "" } |]
                      PartBass = Array.empty
                      PartBonus = None
                      PartVocals = None }

                Expect.throwsT<System.NotSupportedException>
                    (fun () -> EOFProjectWriter.writeEofProject "song.ogg" path project)
                    "Export was refused"
                Expect.equal (File.ReadAllText path) "original" "File was not changed"
            finally
                File.Delete(path)
        }
    ]
