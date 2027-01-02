/// What a program of the Elm test suite has to do, as the comments in it say. The README of the suite describes them.
module ElmSuite.Expected

open System
open System.Text.RegularExpressions

/// A pattern in the output, and those that have to come right after it, in the same line or the next.
type private Found = { First: string; Later: (string * string) list }

type private Pattern =
    | Has of Found
    | HasNot of string

type Wanted =
    /// The compiler refuses it, and this is the title of what Elm's own says about it. It is empty when any will do.
    | Refused of title: string
    | Runs of endsWell: bool

type Test = {
    /// The folder of the suite that it is in, and its module.
    Name: string
    Source: string
    Wanted: Wanted
    Variables: (string * string) list
}

let private linesOf (text: string) = text.Replace("\r\n", "\n").Split '\n' |> List.ofArray

let private directives (name: string) source = [
    let start = $"-- {name}:"
    for line in linesOf source do
        if line.StartsWith(start, StringComparison.Ordinal) then line.Substring(start.Length).Trim()
]

/// Every pattern, with the kind that stands before it: `-- CHECK-NEXT: text` is NEXT. The suite's other harness has
/// kinds of its own, which this one leaves out as the suite does.
let private checks source = [
    for line in linesOf source do
        let found = Regex.Match(line, @"-- CHECK(?:-(NOT|SAME|NEXT|DAG|LABEL))?:[ \t]*(.*?)\s*$")
        if found.Success && found.Groups[2].Value <> "" then found.Groups[1].Value, found.Groups[2].Value
]

let private patterns source =
    let add made (kind, text) =
        match kind, made with
        | "NOT", _ -> HasNot text :: made
        | ("SAME" | "NEXT"), Has before :: others -> Has { before with Later = before.Later @ [ kind, text ] } :: others
        | _ -> Has { First = text; Later = [] } :: made
    checks source |> List.fold add [] |> List.rev

/// `{{...}}` in a pattern is a regular expression, and the rest stands for itself.
let private expression (pattern: string) =
    let parts = Regex.Split(pattern, @"\{\{(.*?)\}\}")
    parts
    |> Array.mapi (fun index part -> if index % 2 = 0 then Regex.Escape part else part)
    |> String.concat ""
    |> Regex

let private firstIn (text: string) (pattern: string) from =
    let found = (expression pattern).Match(text, from)
    if found.Success then Some(found.Index, found.Index + found.Length) else None

let private allFound (output: string) pattern =
    let lines = linesOf output |> Array.ofList
    let rec goesOn line finish later =
        match later with
        | [] -> true
        | (kind, text) :: others ->
            let line, from = if kind = "NEXT" then line + 1, 0 else line, finish
            line < lines.Length
            && (match firstIn lines[line] text from with
                | Some(_, finish) -> goesOn line finish others
                | None -> false)
    let rec starts line from =
        match firstIn lines[line] pattern.First from with
        | None -> false
        | Some(start, finish) ->
            goesOn line finish pattern.Later || start < lines[line].Length && starts line (start + 1)
    seq { 0 .. lines.Length - 1 } |> Seq.exists (fun line -> starts line 0)

/// The first pattern that the output does not meet.
let missing (source: string) (output: string) : string option =
    patterns source
    |> List.tryPick (fun pattern ->
        match pattern with
        | Has({ Later = [] } as alone) when (firstIn output alone.First 0).IsNone -> Some $"no: {alone.First}"
        | Has found when not found.Later.IsEmpty && not (allFound output found) ->
            Some $"""no: {found.First} ... {found.Later |> List.map snd |> String.concat " ... "}"""
        | HasNot text when (firstIn output text 0).IsSome -> Some $"has: {text}"
        | _ -> None)

/// A module of the suite, unless it is only there for others to import.
let read name (source: string) : Test option =
    let has pattern = Regex.IsMatch(source, pattern, RegexOptions.Multiline)
    let wanted =
        if has "^-- COMPILE-ERROR:" then
            let report = checks source |> List.tryFind (fun (kind, text) -> kind = "" && text.StartsWith "-- ")
            Refused(report |> Option.map (fun (_, text) -> text.Trim(' ', '-')) |> Option.defaultValue "")
        else
            Runs(directives "EXIT" source |> List.forall ((=) "0"))
    if has "^-- HELPER:" || not (has @"^main\b" || has "^-- COMPILE-ERROR:") then
        None
    else
        let variable (text: string) = text.Substring(0, text.IndexOf '='), text.Substring(text.IndexOf '=' + 1)
        Some { Name = name; Source = source; Wanted = wanted; Variables = directives "ENV" source |> List.map variable }

/// Whether an error with this code says what Elm says under this title. What else Elm writes is not compared, as dotelm
/// has its own words. Without this, a program could be refused for something that has nothing to do with it.
let says (title: string) (code: string) =
    let same =
        match title with
        | ""
        | "BAD FLAGS" -> [ "" ]
        | "TYPE MISMATCH"
        | "BAD MAIN"
        | "BAD MAIN TYPE"
        | "INFINITE TYPE" -> [ "T" ]
        | "UNSAFE PATTERN"
        | "MISSING PATTERNS" -> [ "C001" ]
        | "REDUNDANT PATTERN" -> [ "C002" ]
        | "TOO MANY ARGS"
        | "TOO FEW ARGS" -> [ "T001"; "R005"; "R008" ]
        | "NAME CLASH"
        | "SHADOWING" -> [ "R004" ]
        | "NAMING ERROR"
        | "UNKNOWN OPERATOR" -> [ "R001"; "R002" ]
        | "ALIAS PROBLEM" -> [ "R006" ]
        | "PORT ERROR" -> [ "R011" ]
        | "BAD TUPLE" -> [ "R014" ]
        | "CYCLIC VALUE"
        | "CYCLIC DEFINITION" -> [ "G002" ]
        | "MODULE NAME MISSING" -> [ "G003" ]
        // The others are about the syntax.
        | _ -> [ "P" ]
    same |> List.exists (fun start -> code.StartsWith(start, StringComparison.Ordinal))
