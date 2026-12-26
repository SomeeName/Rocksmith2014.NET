namespace Rocksmith2014.Common.Manifest

open System
open System.IO
open System.Text.Json
open System.Text.Encodings.Web
open Rocksmith2014.Common

type Manifest =
    { Entries: Map<string, AttributesContainer>
      /// The extended range arrangements in the header of a shared package. Only the RS Extended Range mod reads them.
      RsxrEntries: Map<string, AttributesContainer> option
      ModelName: string
      IterationVersion: Nullable<int>
      InsertRoot: string }

module Manifest =
    let private createEntries (attrs: Attributes list) =
        attrs
        |> List.map (fun a -> a.PersistentID, { Attributes = a })
        |> Map.ofList

    let private createInternal (attrs: Attributes list) (modelName: string option) (iterationVersion: int option) (insertRoot: string) =
        { Entries = createEntries attrs
          RsxrEntries = None
          ModelName = modelName |> Option.toObj
          IterationVersion = iterationVersion |> Option.toNullable
          InsertRoot = insertRoot }

    /// Creates a manifest from the given attributes.
    let create (attrs: Attributes) =
        createInternal [ attrs ] (Some "RSEnumerable_Song") (Some 2) "Static.Songs.Entries"

    /// Creates a manifest header from the given list of attributes objects.
    let createHeader (attrs: Attributes list) =
        createInternal attrs None None "Static.Songs.Headers"

    /// Creates the manifest header of a shared package.
    let createSharedHeader (visible: Attributes list) (hidden: Attributes list) =
        { createHeader visible with RsxrEntries = Some(createEntries hidden) }

    /// Returns all the entries of a manifest header, including the hidden ones of a shared package.
    let getAllEntries (manifest: Manifest) =
        Map.toList manifest.Entries
        @ (manifest.RsxrEntries |> Option.map Map.toList |> Option.defaultValue [])

    /// Returns the attributes from a manifest expected to have only one entry.
    let getSingletonAttributes (manifest: Manifest) =
        manifest.Entries
        |> Map.toArray
        |> Array.head
        |> fun (_, container) -> container.Attributes

    let private options =
        FSharpJsonOptions.Create(indent = true, ignoreNull = true)
        |> apply (fun o -> o.Encoder <- JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

    /// Serializes the manifest into a JSON string.
    let toJsonString (manifest: Manifest) =
        JsonSerializer.Serialize(manifest, options)

    /// Serializes the manifest as JSON into the output stream.
    let toJsonStream (output: Stream) (manifest: Manifest) =
        JsonSerializer.SerializeAsync(output, manifest, options)

    /// Deserializes a manifest from a JSON string.
    let fromJsonString (str: string) =
        JsonSerializer.Deserialize<Manifest>(str, options)

    /// Deserializes a manifest from a JSON stream.
    let fromJsonStream (input: Stream) =
        JsonSerializer.DeserializeAsync<Manifest>(input, options)

    /// Deserializes a manifest from a file.
    let fromJsonFile (path: string) =
        backgroundTask {
            use file =
                new FileStream(
                    path,
                    FileMode.Open,
                    FileAccess.Read,
                    FileShare.Read,
                    4096,
                    FileOptions.SequentialScan ||| FileOptions.Asynchronous
                )

            return! fromJsonStream file
        }
