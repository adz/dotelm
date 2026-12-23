/// Lossless transport of proof syntax through standard Elm tools. Comments never become checked conditions implicitly.
module DotElm.Compiler.Conditions

open System
open System.Text.RegularExpressions

let ranges (tree: Module) =
    tree.Declarations
    |> List.collect (fun declaration ->
        match declaration.Value with
        | ConditionedValue(_, conditions, _) -> conditions |> List.map _.Range
        | InvariantDeclaration _ -> [ declaration.Range ]
        | _ -> [])

let toComments (text: string) =
    Parser.parseModule text
    |> Result.bind (fun tree ->
        let ranges = ranges tree
        let lines = text.Split '\n'
        match
            ranges
            |> List.tryFind (fun range ->
                not (String.IsNullOrWhiteSpace(lines[range.Start.Line - 1].Substring(0, range.Start.Column - 1))))
        with
        | Some range ->
            Error [
                {
                    Range = range
                    Expected = "condition on its own line"
                    Found = "code before the condition"
                    Hint = "Put the condition on a separate indented line before converting it."
                }
            ]
        | None ->
            let marked = ranges |> List.collect (fun range -> [ range.Start.Line .. range.End.Line ]) |> Set.ofList
            lines
            |> Array.mapi (fun index line -> if marked.Contains(index + 1) then "--@ " + line else line)
            |> String.concat "\n"
            |> Ok)

let fromComments (text: string) =
    let restored =
        text.Split '\n'
        |> Array.map (fun line ->
            let content = line.TrimStart(' ', '\t')
            if content.StartsWith("--@ ", StringComparison.Ordinal) then content.Substring 4 else line)
        |> String.concat "\n"
    Parser.parseModule restored |> Result.map (fun _ -> restored)

/// One notice per file, even for several commented conditions. Looking at lexer comments avoids notices inside strings.
let notice (text: string) : Error option =
    if not (text.Contains("--@", StringComparison.Ordinal)) then
        None
    else
        let _, comments = Lexer.scan text
        comments
        |> List.tryPick (fun comment ->
            if
                comment.Value.Kind = LineComment
                && Regex.IsMatch(comment.Value.Text, @"^--@\s+(requires|ensures|invariant)\b")
            then
                Some {
                    Range = comment.Range
                    Expected = "checked proof conditions"
                    Found = "commented conditions are not being checked"
                    Hint = "Run dotelm convert --from-comments FILE to check them."
                }
            else
                None)

/// A notice about the file with this path, in words.
let told (path: string) (kind: string) (notice: Error) =
    $"{path}:{notice.Range.Start.Line}:{notice.Range.Start.Column}: {kind}: {notice.Found}. {notice.Hint}"

let notices (sources: seq<string * string>) =
    sources |> Seq.choose (fun (path, text) -> notice text |> Option.map (told path "notice")) |> Seq.toList
