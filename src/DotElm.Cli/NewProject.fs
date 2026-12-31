/// `dotelm new`: copies one of the starting projects that come with the tool.
module DotElm.Cli.NewProject

open System
open System.IO
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

let private templates = Path.Combine(AppContext.BaseDirectory, "libraries", "new")

let rec private copy (source: string) (target: string) : Flow<Host, FileSystemError, unit> = flow {
    do! FileSystem.createDirectory target
    let! files = FileSystem.getFiles source "*" SearchOption.TopDirectoryOnly
    for file in files do
        do! Files.copyContent file (Path.Combine(target, Path.GetFileName file))
    let! folders = FileSystem.getDirectories source "*" SearchOption.TopDirectoryOnly
    for folder in folders do
        do! copy folder (Path.Combine(target, Path.GetFileName folder))
}

/// Whether something would be lost, or mixed with the new project.
let private taken (folder: string) : Flow<Host, FileSystemError, bool> = flow {
    let! file = FileSystem.fileExists folder
    let! there = FileSystem.directoryExists folder
    if there then
        let! inside = FileSystem.getFileSystemEntries folder "*" SearchOption.TopDirectoryOnly
        return inside.Length > 0
    else
        return file
}

let private make (template: string) (folder: string) : Flow<Host, string, unit> = flow {
    let! taken = taken folder |> Flow.mapError string
    if taken then
        return! Error $"{folder} is already there. Give a new or empty folder."
    else
        do! copy (Path.Combine(templates, template)) folder |> Flow.mapError string
}

let private start (template: string) (folder: string) (next: string) =
    match make template folder |> Host.run with
    | Error problem ->
        Say.asideLine problem
        2
    | Ok() ->
        Say.line $"Made {folder}. Next:"
        Say.line $"  cd {folder}"
        Say.line "  dotelm run --project ."
        Say.line $"  {next}"
        0

let run (arguments: string list) =
    match arguments with
    | [ folder ] when not (folder.StartsWith '-') -> start "app" folder "dotelm test --project ."
    | [ folder; "--template"; template ]
    | [ "--template"; template; folder ] when not (folder.StartsWith '-') ->
        match template with
        | "control_example" -> start "control" folder "dotelm check --project . --watch"
        | _ ->
            Say.asideLine
                $"There is no template {template}. Use --template control_example, or none for a small program."
            2
    | _ ->
        Say.asideLine "Usage: dotelm new DIR [--template control_example]"
        2
