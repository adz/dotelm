/// Makes a finished .NET program with the compiler that is written in Elm, which is several times faster than the one
/// in F#. That one still does whatever this one cannot, and says what is wrong with a program.
module DotElm.Cli.Assembled

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Assembling
open DotElm.Compiler
open DotElm.Compiler.Checking

/// What the compiler in Elm is asked for.
let wanted (purpose: Build.Purpose) =
    match purpose with
    | Build.Purpose.Run main -> $"dotnet {main}"
    | Build.Purpose.Call -> "dotnet"

/// The file for the text that the compiler wrote. `place` gives a debugger the file of a source path.
let image (place: string -> string) name (assemblies: Assembly list) (sources: SourceFile list) (text: string) =
    let texts = Dictionary<string, string>()
    for source in sources do
        texts[source.Path] <- source.Text
    let textOf path =
        match texts.TryGetValue path with
        | true, text -> text
        // Any other is of a library, and has its path there.
        | _ ->
            let ofPackage = Path.Combine(Project.libraries, path)
            FileSystem.readAllText ofPackage
            |> Flow.recover (fun _ -> FileSystem.readAllText (Path.Combine(Project.libraries, "builtin", path)))
            |> Host.run
            |> Result.defaultWith (string >> failwith)
    let sourceOf path = Source(place path, SHA256.HashData(Encoding.UTF8.GetBytes(textOf path)))
    let libraries = typeof<DotElm.ElmImage>.Assembly :: assemblies |> List.distinct |> List.toArray
    Assembler.Write(name, text, libraries, sourceOf)

/// The program, or nothing when the compiler in F# has to make it. `project` uses only the libraries that come with the
/// tool.
let build place name (project: string) (sources: SourceFile list) purpose : byte array option =
    let failed (reason: string) =
        Say.asideLine $"The quick compiler failed, so the slower one makes this program. Please report this: {reason}"
        None
    match Native.assembly project (wanted purpose) |> Host.run with
    | Ok(Some(text, assemblies)) ->
        try
            Some(Timing.step "writing the file" (fun () -> image place name assemblies sources text))
        with :? InvalidDataException as wrong ->
            failed wrong.Message
    | Ok None -> None
    | Error reason -> failed reason
