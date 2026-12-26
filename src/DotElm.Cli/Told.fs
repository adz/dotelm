/// The errors that the compiler in Elm finds in a project, for the tool to show. `Told.elm` writes them.
module DotElm.Cli.Told

open System
open System.IO
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

let private plain (text: string) =
    let made = StringBuilder()
    let mutable index = 0
    while index < text.Length do
        if text[index] = '\\' then
            index <- index + 1
            let meant =
                match text[index] with
                | 't' -> '\t'
                | 'n' -> '\n'
                | 'r' -> '\r'
                | other -> other
            made.Append meant |> ignore
        else
            made.Append text[index] |> ignore
        index <- index + 1
    made.ToString()

let private range (numbers: string list) : SourceRange =
    match List.map int numbers with
    | [ offset; line; column; endOffset; endLine; endColumn ] -> {
        Start = { Offset = offset; Line = line; Column = column }
        End = { Offset = endOffset; Line = endLine; Column = endColumn }
      }
    | _ -> invalidArg (nameof numbers) "A range has six numbers."

/// The errors in this text, in the same order.
let read (text: string) : Diagnostic list =
    let add (line: string) (later: Related list, found: Diagnostic list) =
        match line.Split '\t' |> List.ofArray with
        | "related" :: path :: rest ->
            let related = {
                Path = plain path
                Range = range (List.take 6 rest)
                Message = plain rest[6]
                Origin = None
            }
            related :: later, found
        | "error" :: id :: code :: path :: rest ->
            let error = {
                Id = plain id
                Code = code
                Path = plain path
                Range = range (List.take 6 rest)
                Expected = plain rest[6]
                Found = plain rest[7]
                Hint = plain rest[8]
                Related = later
            }
            [], error :: found
        | _ -> invalidArg (nameof text) $"This is no error: {line}"
    List.foldBack add (text.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray) ([], []) |> snd

let private isLibrary (project: string) : Flow<Host, string, bool> = flow {
    let path = Path.Combine(project, "elm.json")
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if there then
        return! FileSystem.readAllText path |> Flow.map Bootstrap.isLibrary |> Flow.mapError string
    else
        return false
}

/// A project that is ready to be proved, or its errors.
type Core =
    | Program of CoreRead.Program
    | Errors of Diagnostic list

let private failed (reason: string) =
    Say.asideLine $"The quick compiler failed, so the slower one checks this. Please report this: {reason}"
    None

/// The project as the prover needs it. Nothing when the compiler in F# has to make that.
let core (project: string) (library: Native.Own) (sources: SourceFile list) : Core option =
    match Host.run (Native.core project library Project.Part.Everything) with
    | Error reason -> failed reason
    | Ok None -> None
    | Ok(Some(answer, _)) when answer.StartsWith("error", StringComparison.Ordinal) -> Some(Errors(read answer))
    | Ok(Some(answer, places)) ->
        let own = sources |> List.map (fun source -> source.Path, source.Text) |> Map.ofList
        let textOf path =
            match Map.tryFind path own with
            | Some text -> text
            | None -> FileSystem.readAllText places[path] |> Host.run |> Result.defaultWith (string >> failwith)
        Timing.step "reading what it found" (fun () -> Some(Program(CoreRead.program textOf answer)))

/// Every error in the project, or nothing when the compiler in F# has to look for them.
let errors (project: string) (library: Native.Own) (part: Project.Part) : Diagnostic list option =
    let asked = flow {
        let! isLibrary = isLibrary project
        return! Native.errors project library isLibrary part
    }
    match Host.run asked with
    | Ok found -> found |> Option.map read
    | Error reason -> failed reason
