/// Builds and writes what the checker reports. Both forms hold the same errors, in the same order.
module DotElm.Cli.Diagnostics

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open DotElm.Cli.Sources

let private invariant (number: int) = number.ToString CultureInfo.InvariantCulture

// Sorting is stable, so creation order decides between errors at one place with one code.
let internal arrange (diagnostics: Diagnostic list) =
    diagnostics
    |> List.distinctBy _.Id
    |> List.sortWith (fun left right ->
        match String.CompareOrdinal(left.Path, right.Path) with
        | 0 ->
            match compare left.Range.Start.Offset right.Range.Start.Offset with
            | 0 -> String.CompareOrdinal(left.Code, right.Code)
            | order -> order
        | order -> order)

/// Finds one source line for a place, so a diagnostic can carry the text that is wrong.
/// `line` is one-based, as positions are. Extracting one line keeps the lookup cheap even on large files.
let lineAt (sources: SourceFile seq) (path: string) (line: int) : string option =
    if line < 1 then
        None
    else
        sources
        |> Seq.tryPick (fun source ->
            if source.Path <> path then
                None
            else
                let text = source.Text
                let mutable start = 0
                for _ in 2..line do
                    let next = if start < 0 then -1 else text.IndexOf('\n', start)
                    if next < 0 then start <- -1 else start <- next + 1
                if start < 0 then
                    None
                else
                    let finish = text.IndexOf('\n', start)
                    let finish = if finish < 0 then text.Length else finish
                    Some(text.Substring(start, finish - start).TrimEnd('\r')))

let private relatedInOrder (diagnostic: Diagnostic) =
    diagnostic.Related
    |> List.sortWith (fun left right ->
        match String.CompareOrdinal(left.Path, right.Path) with
        | 0 -> compare left.Range.Start.Offset right.Range.Start.Offset
        | order -> order)

let private escapeControl (builder: StringBuilder) (character: char) =
    match character with
    | '\n' -> builder.Append "\\n"
    | '\r' -> builder.Append "\\r"
    | '\t' -> builder.Append "\\t"
    | _ -> builder.Append("\\u").Append((int character).ToString("x4", CultureInfo.InvariantCulture))

// Each error is one line, whatever its parts contain.
let private oneLine (text: string) =
    let builder = StringBuilder()
    for character in text do
        (if Char.IsControl character || character = '\u2028' || character = '\u2029' then
             escapeControl builder character
         else
             builder.Append character)
        |> ignore
    builder.ToString()

let text diagnostics =
    let builder = StringBuilder()
    let place path (position: Position) = $"{oneLine path}:{invariant position.Line}:{invariant position.Column}"
    for diagnostic in arrange diagnostics do
        builder
            .Append(place diagnostic.Path diagnostic.Range.Start)
            .Append($": {diagnostic.Code}: expected {oneLine diagnostic.Expected}; found {oneLine diagnostic.Found}. ")
            .Append(oneLine diagnostic.Hint)
            .Append('\n')
        |> ignore
        for related in relatedInOrder diagnostic do
            builder
                .Append("  ")
                .Append(place related.Path related.Range.Start)
                .Append(": ")
                .Append(oneLine related.Message)
                .Append('\n')
            |> ignore
    builder.ToString()

/// A text in JSON, with its quotes.
let private appendQuoted (builder: StringBuilder) (value: string) =
    builder.Append '"' |> ignore
    value
    |> Seq.iteri (fun index character ->
        // A lone half of a surrogate pair has no UTF-8 form.
        let paired =
            (Char.IsHighSurrogate character && index + 1 < value.Length && Char.IsLowSurrogate value[index + 1])
            || (Char.IsLowSurrogate character && index > 0 && Char.IsHighSurrogate value[index - 1])
        (match character with
         | '"' -> builder.Append "\\\""
         | '\\' -> builder.Append "\\\\"
         | _ when character < ' ' || (Char.IsSurrogate character && not paired) -> escapeControl builder character
         | _ -> builder.Append character)
        |> ignore)
    builder.Append '"' |> ignore

/// The diagnostics as one JSON array, for use inside a larger document.
let jsonArray (sourceLine: string -> int -> string option) diagnostics =
    let builder = StringBuilder()
    let raw (value: string) = builder.Append value |> ignore
    let field name value =
        appendQuoted builder name
        raw ":"
        appendQuoted builder value
    let position (position: Position) =
        raw $"{{\"offset\":{invariant position.Offset},\"line\":{invariant position.Line},"
        raw $"\"column\":{invariant position.Column}}}"
    let range (range: SourceRange) =
        raw "\"range\":{\"start\":"
        position range.Start
        raw ",\"end\":"
        position range.End
        raw "}"
    let separated write items =
        items
        |> List.iteri (fun index item ->
            (if index > 0 then raw ",")
            write item)
    raw "["
    arrange diagnostics
    |> separated (fun diagnostic ->
        raw "{"
        field "id" diagnostic.Id
        raw ","
        field "code" diagnostic.Code
        raw ","
        field "path" diagnostic.Path
        raw ","
        range diagnostic.Range
        raw ","
        field "expected" diagnostic.Expected
        raw ","
        field "found" diagnostic.Found
        raw ","
        field "hint" diagnostic.Hint
        raw ",\"related\":["
        relatedInOrder diagnostic
        |> separated (fun related ->
            raw "{"
            field "path" related.Path
            raw ","
            range related.Range
            raw ","
            field "message" related.Message
            raw "}")
        raw "]"
        match sourceLine diagnostic.Path diagnostic.Range.Start.Line with
        | Some line ->
            raw ","
            field "source" line
        | None -> ()
        raw "}")
    raw "]"
    builder.ToString()

let json sourceLine diagnostics = $"{{\"version\":1,\"diagnostics\":{jsonArray sourceLine diagnostics}}}\n"
