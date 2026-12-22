/// `dotelm new`: copies one of the starting projects that come with the tool.
module DotElm.Cli.NewProject

open System
open System.IO

let private templates = Path.Combine(AppContext.BaseDirectory, "libraries", "new")

let rec private copy (source: string) (target: string) =
    Directory.CreateDirectory target |> ignore
    for file in Directory.GetFiles source do
        File.Copy(file, Path.Combine(target, Path.GetFileName file))
    for folder in Directory.GetDirectories source do
        copy folder (Path.Combine(target, Path.GetFileName folder))

let private start (template: string) (folder: string) =
    if
        File.Exists folder || Directory.Exists folder && Seq.length (Directory.EnumerateFileSystemEntries folder) > 0
    then
        eprintfn "%s is already there. Give a new or empty folder." folder
        2
    else
        try
            copy (Path.Combine(templates, template)) folder
            printfn "Made %s. Next:" folder
            printfn "  cd %s" folder
            printfn "  dotelm run --project ."
            printfn "  dotelm check --project . --watch"
            0
        with
        | :? IOException
        | :? UnauthorizedAccessException as error ->
            eprintfn "%s" error.Message
            2

let run (arguments: string list) =
    match arguments with
    | [ folder ] when not (folder.StartsWith '-') -> start "app" folder
    | [ folder; "--control" ]
    | [ "--control"; folder ] when not (folder.StartsWith '-') -> start "control" folder
    | _ ->
        eprintfn "Usage: dotelm new DIR [--control]"
        2
