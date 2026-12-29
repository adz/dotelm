/// The signatures and effects that the compiler misses in the text of a project (L001, L002), and writing them there.
module DotElm.Cli.MissingLines

open System
open System.IO
open Axial
open DotElm.Cli.Host
open DotElm.Cli.Sources

let isOne (item: Diagnostic) = item.Code = "L001" || item.Code = "L002"

/// How to have so many lines written.
let advice (project: string) (count: int) : string option =
    let folder = if project.Contains ' ' then $"\"{project}\"" else project
    match count with
    | 0 -> None
    | 1 -> Some $"To write the missing line: dotelm check --project {folder} --fix"
    | _ -> Some $"To write the {count} missing lines: dotelm check --project {folder} --fix"

/// The hint ends with the line itself.
let private lineOf (item: Diagnostic) =
    let start = item.Hint.IndexOf(": ", StringComparison.Ordinal) + 2
    item.Hint.Substring start

/// A signature goes above the line where the definition starts.
let private withSignature (text: string) (item: Diagnostic) = text.Insert(item.Range.Start.Offset, lineOf item + "\n")

/// The effects go below the `=`. What follows it on the same line moves down, and the rest of the definition with it.
/// Nothing where that could change a text of several lines.
let private withEffects (text: string) (item: Diagnostic) : string option =
    let after = text.IndexOf('=', item.Range.End.Offset) + 1
    let endOfLine =
        match text.IndexOf('\n', after) with
        | -1 -> text.Length
        | place -> place
    let first = text.Substring(after, endOfLine - after).Trim()
    if first = "" then
        Some(text.Insert(after, "\n    " + lineOf item))
    else
        let belongs (line: string) = line = "" || Char.IsWhiteSpace line[0]
        let below = text.Substring(endOfLine).Split '\n' |> List.ofArray
        // The first is what stands before the end of the line itself: nothing.
        let own, others = List.tail below |> fun lines -> List.takeWhile belongs lines, List.skipWhile belongs lines
        if first.Contains "\"\"\"" || own |> List.exists _.Contains("\"\"\"") then
            None
        else
            let moved = own |> List.map (fun line -> if line = "" then line else "    " + line)
            let lines = $"\n    {lineOf item}" :: $"    {first}" :: moved @ others
            Some(text.Substring(0, after) + String.Join("\n", lines))

/// From the last to the first, so that the places of the others stay right.
let private withAll (text: string) (items: Diagnostic list) =
    items
    |> List.sortByDescending (fun item -> item.Range.Start.Offset, item.Code)
    |> List.fold
        (fun text item ->
            if item.Code = "L001" then withSignature text item else withEffects text item |> Option.defaultValue text)
        text

/// Writes the lines, and says how many are in which file. A file is left as it is when the compiler would not take it
/// with them. What is still missing then, the next check tells.
let write (project: string) (library: Native.Own) : Flow<Host, string, string list> = flow {
    let! errors = Native.errors project library Project.Part.Everything
    let missing = errors |> List.filter isOne
    if missing.IsEmpty then
        return []
    else
        let! sources = Project.checks project |> Flow.mapError string
        let! wanted =
            [
                for path, items in missing |> List.groupBy _.Path do
                    match sources |> List.tryFind (fun source -> source.Path = path) with
                    | Some source -> path, source.Text, items
                    | None -> ()
            ]
            |> Flow.traverse (fun (path, text, items) -> flow {
                let! outcome = Format.formatText (withAll text items) |> Flow.widenError
                return path, outcome, items.Length
            })
        let ready = [
            for path, outcome, count in wanted do
                if outcome.Problem.IsNone then path, outcome.Text, count
        ]
        let texts = ready |> List.map (fun (path, text, _) -> path, text)
        let! answer = Native.said project library Project.Part.Everything texts "check"
        let after = Told.read answer
        let isRight path = not (after |> List.exists (fun item -> item.Path = path && not (isOne item)))
        let still path = after |> List.filter (fun item -> item.Path = path) |> List.length
        return!
            ready
            |> List.filter (fun (path, _, count) -> isRight path && still path < count)
            |> Flow.traverse (fun (path, text, count) -> flow {
                do! Replacing.text (Path.Combine(project, path)) text
                let written = count - still path
                let lines = if written = 1 then "1 line" else $"{written} lines"
                return $"{path}: wrote {lines}."
            })
}
