/// What the suite wants and dotelm does not do, beside the list of what is known of that.
module ElmSuite.Differences

open System
open System.Text.RegularExpressions
open ElmSuite.Expected
open ElmSuite.Dotelm

type Outcome =
    | AsExpected
    /// It needs something that dotelm leaves to a host: see docs/language.md and docs/packages.md.
    | NeedsHost of what: string
    /// `what` is short, and stands in the list. `output` is for whoever looks into it.
    | Differs of what: string * output: string

let private (|ForHost|_|) (answer: Answer) =
    match answer with
    | NotMade(codes, output) when codes.IsEmpty && output.StartsWith "No library provides port:" -> Some "ports"
    | NotMade([ "R001" ], output) when output.Contains "found unknown module 'Browser" -> Some "elm/browser"
    | Ended(_, output) when output.Contains "This program takes flags." -> Some "flags"
    | _ -> None

/// The code of the fault that ended a program, as it stands in its message.
let private faultIn output =
    let found = Regex.Match(output, @"\b(F\d{3}): ")
    if found.Success then found.Groups[1].Value else "an exception"

let judge (test: Test) (answer: Answer) : Outcome =
    let named codes = if List.isEmpty codes then "no code" else String.concat " " codes
    match test.Wanted, answer with
    | _, TooLong -> Differs("does not end", "")
    | Refused title, NotMade(codes, _) when codes |> List.exists (says title) -> AsExpected
    | Refused _, NotMade(codes, output) when not codes.IsEmpty -> Differs($"refused with {named codes}", output)
    | Refused _, (NotMade(_, output) | Ended(_, output)) -> Differs("not refused", output)
    | Runs _, ForHost what -> NeedsHost what
    | Runs _, NotMade(codes, output) -> Differs($"refused with {named codes}", output)
    | Runs endsWell, Ended(exitCode, output) ->
        match exitCode, missing test.Source output with
        | 0, None when endsWell -> AsExpected
        | 3, None when not endsWell -> AsExpected
        | 0, lacks -> Differs("other output", $"""{Option.defaultValue "" lacks}{"\n"}{output}""")
        | 3, _ -> Differs($"stops with {faultIn output}", output)
        | other, _ -> Differs($"breaks off with {other}", output)

/// What the list says of one program, under its reason.
type Listed = { Name: string; What: string; Reason: string }

/// A line with `==` in front is the reason for the programs below it, `#` begins a comment, and each other line is the
/// name of a program, a colon and what it does instead.
let read (text: string) : Listed list =
    let add (reason, listed: Listed list) (line: string) =
        let named = Regex.Match(line, @"^([\w-]+/\w+): (.+)$")
        if line = "" || line.StartsWith '#' then
            reason, listed
        elif line.StartsWith "== " then
            line.Substring 3, listed
        elif reason <> "" && named.Success then
            let name = named.Groups[1].Value
            if listed |> List.exists (fun one -> one.Name = name) then failwith $"{name} is in the list twice."
            reason, { Name = name; What = named.Groups[2].Value; Reason = reason } :: listed
        else
            failwith $"This line of the list names no program under a reason: {line}"
    text.Split '\n' |> Array.map _.Trim() |> Array.fold add ("", []) |> snd |> List.rev

/// What the list has to say before it is right again. `all` is every program of the suite, and `found` those that ran.
let wrong (listed: Listed list) (all: string list) (found: (string * Outcome) list) : string list =
    let known = listed |> List.map (fun one -> one.Name, one) |> Map.ofList
    let all = Set.ofList all
    [
        for one in listed do
            if not (all.Contains one.Name) then $"{one.Name} is listed, and the suite has no such program."
        for name, outcome in found do
            match Map.tryFind name known, outcome with
            | None, Differs(what, output) ->
                let shown = output.Trim().Split '\n' |> Array.truncate 12 |> Array.map (fun line -> "    " + line)
                String.concat "\n" (Seq.append [ $"{name}: {what}"; "  That is new." ] shown)
            | Some before, Differs(what, _) when what <> before.What -> $"{name}: {what}\n  The list has: {before.What}"
            | Some _, (AsExpected | NeedsHost _) -> $"{name} is listed, and differs no longer. Take it off the list."
            | _ -> ()
    ]
