/// `dotelm messages`: the Elm module for a grammar of messages. The compiler makes it; this reads and writes the files.
module DotElm.Cli.Messages

open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open System.IO

type Made = { Name: string; Text: string }

/// The module that a grammar makes, or the line of a mistake and what is wrong there. `source` is the grammar's file,
/// for whoever opens the module.
let made (source: string) (grammar: string) : Flow<Host, string, Made> = flow {
    let! answer = Native.alone [ source, grammar ] "messages"
    match answer.TrimEnd('\n').Split '\t' with
    | [| "file"; name; "text"; text |] -> return { Name = Told.plain name; Text = Told.plain text }
    | [| "file"; _; "problem"; problem |] -> return! Flow.fail (Told.plain problem)
    | _ -> return! Flow.fail "the compiler answer could not be read"
}

let private make check (path: string) (folder: string) : Flow<Host, string, int> = flow {
    let! grammar = FileSystem.readAllText path |> Flow.mapError string
    let! found = made (Path.GetFileName path) grammar |> Flow.mapError (fun problem -> $"{path}:{problem}")
    let elm = Path.Combine(folder, found.Name.Replace('.', '/') + ".elm")
    if check then
        let! there = FileSystem.fileExists elm |> Flow.mapError string
        let! present = if there then FileSystem.readAllText elm |> Flow.mapError string else Flow.ok ""
        if present = found.Text then
            return 0
        else
            Say.asideLine $"{elm} is not what {path} makes: run dotelm messages {path} --out {folder}"
            return 1
    else
        do! FileSystem.createDirectory (Path.GetDirectoryName elm) |> Flow.mapError string
        do! Replacing.text elm found.Text
        Say.line $"Wrote {elm}"
        return 0
}

/// `dotelm messages GRAMMAR --out DIR [--check]`: writes the Elm module, or with --check says whether it is current.
let run (arguments: string list) : int =
    match arguments |> List.filter ((<>) "--check") with
    | [ path; "--out"; folder ] ->
        match make (List.contains "--check" arguments) path folder |> Host.run with
        | Ok code -> code
        | Error problem ->
            Say.asideLine problem
            1
    | _ ->
        Say.asideLine "dotelm messages GRAMMAR --out DIR [--check]"
        2
