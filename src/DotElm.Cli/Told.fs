/// The errors that the compiler in Elm finds in a project, for the tool to show. `Told.elm` writes them.
module DotElm.Cli.Told

open System
open System.Text
open System.Text.Json
open DotElm.Cli.Sources

let plain (text: string) =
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

let range (numbers: string list) : SourceRange =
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
            let related = { Path = plain path; Range = range (List.take 6 rest); Message = plain rest[6] }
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

/// What the compiler says after an edit, from one check of the project.
type Edited = { Errors: Diagnostic list; Notices: string list; Types: string list }

/// The answer to `service`. A library that is wrong is told as its errors are, in place of the answer.
let readEdited (answer: string) : Edited =
    if answer.StartsWith '{' then
        use document = JsonDocument.Parse answer
        let texts (name: string) = [
            for item in document.RootElement.GetProperty(name).EnumerateArray() -> item.GetString()
        ]
        {
            Errors = document.RootElement.GetProperty("errors").GetString() |> read
            Notices = texts "notices"
            Types = texts "types"
        }
    else
        { Errors = read answer; Notices = []; Types = [] }

/// What the compiler would write of these errors, for what the tool finds before it asks.
let text (errors: Diagnostic list) : string =
    let escaped (text: string) =
        text.Replace("\\", "\\\\").Replace("\t", "\\t").Replace("\n", "\\n").Replace("\r", "\\r")
    let line (kind: string) fields = String.Join('\t', kind :: fields) + "\n"
    let place (range: SourceRange) =
        [ range.Start; range.End ]
        |> List.collect (fun place -> [ string place.Offset; string place.Line; string place.Column ])
    String.Concat [
        for error in errors do
            line "error" [
                escaped error.Id
                error.Code
                escaped error.Path
                yield! place error.Range
                escaped error.Expected
                escaped error.Found
                escaped error.Hint
            ]
            for related in error.Related do
                line "related" [ escaped related.Path; yield! place related.Range; escaped related.Message ]
    ]
