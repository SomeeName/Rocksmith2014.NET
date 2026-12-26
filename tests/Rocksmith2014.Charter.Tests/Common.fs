module Common

open System
open System.IO
open Rocksmith2014.Charter

let private getFixturePath name = Path.Combine(AppContext.BaseDirectory, "fixtures", $"{name}.rscp")

let loadFixture name = CharterProject.load (getFixturePath name)

/// Loads a fixture after replacing a text in it.
let loadEdited name (oldText: string) (newText: string) =
    let path = Path.GetTempFileName()

    try
        let text = File.ReadAllText(getFixturePath name)

        if not (text.Contains oldText) then
            failwith $"The fixture does not contain: {oldText}"

        File.WriteAllText(path, text.Replace(oldText, newText))
        CharterProject.load path
    finally
        File.Delete path
