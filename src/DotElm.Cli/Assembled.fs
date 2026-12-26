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
let wanted repeatedImports (purpose: Build.Purpose) =
    let rule =
        match repeatedImports with
        | RepeatedImports.LastCounts -> "dotnet last-import-counts"
        | RepeatedImports.Refused -> "dotnet"
    match purpose with
    | Build.Purpose.Run main -> $"{rule} {main}"
    | Build.Purpose.Call -> rule

/// The file for the text that the compiler wrote. `place` gives a debugger the file of a source path.
let image
    (place: string -> string)
    name
    (folders: string list)
    (assemblies: Assembly list)
    (sources: SourceFile list)
    (text: string)
    =
    let texts = Dictionary<string, string>()
    for source in sources do
        texts[source.Path] <- source.Text
    let textOf path =
        match texts.TryGetValue path with
        | true, text -> text
        // Any other is of a library: a package, one that comes with the tool, or one in a folder of the user.
        | _ ->
            let beside =
                folders
                |> List.tryFind (fun folder ->
                    path.StartsWith(Path.GetFileName(Path.GetFullPath folder) + "/", StringComparison.Ordinal))
                |> Option.map (fun folder -> Path.GetDirectoryName(Path.GetFullPath folder))
            // Tests have some files of the test library in another form.
            let forTests = path.Replace("vendor/elm-explorations-test/src/", "verification-tests/")
            [
                yield Path.Combine(Project.libraries, forTests)
                yield Path.Combine(Project.libraries, path)
                yield Path.Combine(Project.libraries, "builtin", path)
                yield! beside |> Option.toList |> List.map (fun root -> Path.Combine(root, path))
            ]
            |> List.map FileSystem.readAllText
            |> List.reduce (fun first next -> first |> Flow.recover (fun _ -> next))
            |> Host.run
            |> Result.defaultWith (string >> failwith)
    let sourceOf (path: string) =
        // The compiler makes these modules itself, so there is no file with its text.
        let isMade = path.StartsWith("Generated/", StringComparison.Ordinal)
        Source(place path, (if isMade then [||] else SHA256.HashData(Encoding.UTF8.GetBytes(textOf path))))
    let libraries = typeof<DotElm.ElmImage>.Assembly :: assemblies |> List.distinct |> List.toArray
    Assembler.Write(name, text, libraries, sourceOf)

let private made
    place
    name
    (project: string)
    (library: Native.Own)
    (sources: SourceFile list)
    part
    wanted
    : byte array option =
    let failed (reason: string) =
        Say.asideLine $"The quick compiler failed, so the slower one makes this program. Please report this: {reason}"
        None
    match Native.assembly project library part wanted |> Host.run with
    | Ok(Some(text, assemblies)) ->
        try
            Some(Timing.step "writing the file" (fun () -> image place name library.Folders assemblies sources text))
        with :? InvalidDataException as wrong ->
            failed wrong.Message
    | Ok None -> None
    | Error reason -> failed reason

/// The program, or nothing when the compiler in F# has to make it.
let build place name project (library: Native.Own) sources purpose : byte array option =
    made place name project library sources Project.Part.Program (wanted library.RepeatedImports purpose)

/// The program that runs the project's tests, with `Test.DotElm.program` as its value. Nothing as with `build`, and
/// with `unlessRules` also when the project has something to prove.
let tests place name project (library: Native.Own) unlessRules sources : byte array option =
    let settings = if library.RepeatedImports = RepeatedImports.LastCounts then " last-import-counts" else ""
    made
        place
        name
        project
        library
        sources
        Project.Part.Everything
        ("tests" + settings + (if unlessRules then " unless-rules" else ""))
