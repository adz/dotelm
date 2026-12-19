/// Builds and writes what the checker reports. Both forms hold the same errors, in the same order.
module Termacy.Elm.Compiler.Checking.Diagnostics

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open Termacy.Elm.Compiler

let private hints =
    Map.ofList
        [ "R001", "Define the name or import it explicitly."
          "R002", "Expose the member from its defining module, or use its public API."
          "R003", "Qualify this name with its module."
          "R004", "Rename or remove the duplicate binding."
          "R005", "Supply the declared number of type arguments."
          "R006", "Use a custom type to break the alias cycle."
          "R007", "Put the annotation immediately before its matching definition."
          "R008", "Match every constructor argument."
          "R009", "Add parentheses to choose the grouping."
          "R010", "Move this declaration to an authorised library."
          "R011", "Use a supported port shape with a closed serialisable payload."
          "R012", "Use a record pattern instead."
          "R013", "Expose the alias name without (..)."
          "R014", "Use a record for more than three values."
          "R015", "Remove the type variable, or use it in the alias."
          "R016", "Give only a type's name or a signature here, with records only as whole arguments. Elm code goes in an ordinary module beside this one."
          "T001", "Change this expression to match the expected type."
          "T002", "Break the self-application or use a custom recursive type."
          "T003", "Add the field or correct its name."
          "T004", "Use a smaller whole number, or a Float."
          "C001", "Add a branch for the missing pattern."
          "C002", "Remove this branch or make its pattern more specific."
          "G001", "Remove an import to break the module cycle."
          "G002", "Delay the recursive reference inside a function."
          "G003", "Rename the module, or move its file."
          "K001", "Add a reviewed signature for this authorised kernel reference."
          "K002", "Correct the signature catalog before checking sources." ]

let private invariant (number: int) = number.ToString CultureInfo.InvariantCulture

/// `index` counts earlier diagnostics with the same code at the same start. The hint belongs to the code.
let internal create code path (range: SourceRange) index expected found related =
    { Id = $"{path}:{invariant range.Start.Offset}:{code}:{invariant index}"
      Code = code; Path = path; Range = range
      Expected = expected; Found = found; Hint = Map.find code hints; Related = related }

/// Syntax errors as diagnostics, in the parser's own words.
let internal syntax path (errors: Error list) : Diagnostic list =
    let counts = Dictionary<int, int>()
    [ for error in errors do
        let offset = error.Range.Start.Offset
        let index = match counts.TryGetValue offset with | true, count -> count | _ -> 0
        counts[offset] <- index + 1
        { Id = $"{path}:{invariant offset}:P001:{invariant index}"; Code = "P001"; Path = path; Range = error.Range
          Expected = error.Expected; Found = error.Found; Hint = error.Hint; Related = [] } ]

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
    if line < 1 then None
    else
        sources |> Seq.tryPick (fun source ->
            if source.Path <> path then None
            else
                let text = source.Text
                let mutable start = 0
                for _ in 2 .. line do
                    let next = text.IndexOf('\n', start)
                    if next < 0 then start <- -1 else start <- next + 1
                if start < 0 then None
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
        (if Char.IsControl character || character = '\u2028' || character = '\u2029'
         then escapeControl builder character
         else builder.Append character) |> ignore
    builder.ToString()

let text diagnostics =
    let builder = StringBuilder()
    let place path (position: Position) =
        $"{oneLine path}:{invariant position.Line}:{invariant position.Column}"
    for diagnostic in arrange diagnostics do
        builder
            .Append(place diagnostic.Path diagnostic.Range.Start)
            .Append($": {diagnostic.Code}: expected {oneLine diagnostic.Expected}; found {oneLine diagnostic.Found}. ")
            .Append(oneLine diagnostic.Hint).Append('\n') |> ignore
        for related in relatedInOrder diagnostic do
            builder.Append("  ").Append(place related.Path related.Range.Start)
                .Append(": ").Append(oneLine related.Message).Append('\n') |> ignore
    builder.ToString()

/// The diagnostics as one JSON array, for use inside a larger document.
let jsonArray (sourceLine: string -> int -> string option) diagnostics =
    let builder = StringBuilder()
    let raw (value: string) = builder.Append value |> ignore
    let quoted (value: string) =
        raw "\""
        value |> Seq.iteri (fun index character ->
            // A lone half of a surrogate pair has no UTF-8 form.
            let paired =
                (Char.IsHighSurrogate character && index + 1 < value.Length && Char.IsLowSurrogate value[index + 1])
                || (Char.IsLowSurrogate character && index > 0 && Char.IsHighSurrogate value[index - 1])
            (match character with
             | '"' -> builder.Append "\\\""
             | '\\' -> builder.Append "\\\\"
             | _ when character < ' ' || (Char.IsSurrogate character && not paired) -> escapeControl builder character
             | _ -> builder.Append character) |> ignore)
        raw "\""
    let field name value = quoted name; raw ":"; quoted value
    let position (position: Position) =
        raw $"{{\"offset\":{invariant position.Offset},\"line\":{invariant position.Line},\"column\":{invariant position.Column}}}"
    let range (range: SourceRange) =
        raw "\"range\":{\"start\":"; position range.Start
        raw ",\"end\":"; position range.End; raw "}"
    let separated write items = items |> List.iteri (fun index item -> (if index > 0 then raw ","); write item)
    raw "["
    arrange diagnostics |> separated (fun diagnostic ->
        raw "{"; field "id" diagnostic.Id
        raw ","; field "code" diagnostic.Code
        raw ","; field "path" diagnostic.Path
        raw ","; range diagnostic.Range
        raw ","; field "expected" diagnostic.Expected
        raw ","; field "found" diagnostic.Found
        raw ","; field "hint" diagnostic.Hint
        raw ",\"related\":["
        relatedInOrder diagnostic |> separated (fun related ->
            raw "{"; field "path" related.Path
            raw ","; range related.Range
            raw ","; field "message" related.Message
            raw "}")
        raw "]"
        match sourceLine diagnostic.Path diagnostic.Range.Start.Line with
        | Some line -> raw ","; field "source" line
        | None -> ()
        raw "}")
    raw "]"
    builder.ToString()

let json sourceLine diagnostics = $"{{\"version\":1,\"diagnostics\":{jsonArray sourceLine diagnostics}}}\n"

/// Gathers what one stage finds wrong in one file, numbering errors that share a place and a code.
type internal Collector(path: string, inherited: Diagnostic list) =
    let found = ResizeArray<Diagnostic>(inherited)
    let counts = Dictionary<struct (string * int), int>()
    let next code (range: SourceRange) =
        let key = struct (code, range.Start.Offset)
        let index = match counts.TryGetValue key with | true, count -> count | _ -> 0
        counts[key] <- index + 1
        index
    do for diagnostic in inherited do if diagnostic.Path = path then next diagnostic.Code diagnostic.Range |> ignore
    member _.Report code range expected actual related =
        let diagnostic = create code path range (next code range) expected actual related
        found.Add diagnostic
        diagnostic.Id
    member _.Count = found.Count
    /// Changes the errors reported since `start` that cover exactly `range`.
    member _.Amend(start, range: SourceRange, change) =
        for index in start .. found.Count - 1 do
            if found[index].Range = range then found[index] <- change found[index]
    member _.All = arrange (List.ofSeq found)
