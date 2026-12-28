/// The search for rules that are missing: the compiler changes the program in small ways, and a change that no rule and
/// no
/// test notices shows something that nothing says.
module DotElm.Cli.Missing

open System
open System.Reflection
open System.Text.Json
open Axial
open DotElm.Cli.Host
open DotElm.Cli.Sources
open DotElm.Programs

type Outcome =
    /// It has errors, so it says nothing.
    | Invalid
    /// A rule no longer holds.
    | Killed
    | KilledByTest
    /// The program does something else, and no rule and no test says so.
    | Missed
    | PossiblyEquivalent
    /// A rule is no longer proved, and has not failed either.
    | SurvivedUnknown

type Change = {
    Outcome: Outcome
    Kind: string
    Path: string
    Line: int
    Column: int
    Before: string
    After: string
    /// Which rule or test noticed it, or what is different.
    Detail: string
}

type Found = {
    /// The rules and tests that fail without any change, and so say nothing after one.
    Failing: string list
    Changes: Change list
    /// The parts of the program in which every change that was tried was noticed.
    Searched: Set<string>
}

let private names = [
    Invalid, "INVALID"
    Killed, "KILLED"
    KilledByTest, "KILLED-BY-TEST"
    Missed, "MISSED"
    PossiblyEquivalent, "POSSIBLY-EQUIVALENT"
    SurvivedUnknown, "SURVIVED-UNKNOWN"
]
let private nameOf outcome = names |> List.find (fst >> (=) outcome) |> snd

let private read (text: string) =
    let lines = text.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray |> List.map _.Split('\t')
    {
        Failing = [
            for line in lines do
                if line[0] = "before" then Told.plain line[1]
        ]
        Changes = [
            for line in lines do
                if line[0] = "change" then
                    {
                        Outcome = names |> List.find (snd >> (=) line[1]) |> fst
                        Kind = line[2]
                        Path = Told.plain line[3]
                        Line = int line[4]
                        Column = int line[5]
                        Before = Told.plain line[6]
                        After = Told.plain line[7]
                        Detail = Told.plain line[8]
                    }
        ]
        Searched =
            Set.ofList [
                for line in lines do
                    if line[0] = "searched" then yield! line[1].Split(',', StringSplitOptions.RemoveEmptyEntries)
            ]
    }

/// Why a change is invalid: the first error in it, which the compiler tells as it tells every error.
let private reasonOf (detail: string) =
    if detail.StartsWith("error\t", StringComparison.Ordinal) then
        match Told.read detail with
        | first :: _ -> $"{first.Code}: expected {first.Expected}; found {first.Found}"
        | [] -> detail
    else
        detail

/// A change of a long expression keeps to one line.
let private onOneLine (text: string) =
    text.Split([| ' '; '\n'; '\r'; '\t' |], StringSplitOptions.RemoveEmptyEntries) |> String.concat " "

/// How many changes to try, and in which order.
type Settings = { Count: int; Seed: int }
let defaults = { Count = 50; Seed = 217 }

/// Tries changes for as long as `go` says so. Parts that were searched before get none. The project has no errors.
let look
    known
    (go: unit -> bool)
    project
    (library: Native.Own)
    (assemblies: Assembly list)
    (sources: SourceFile list)
    (surroundings: Surroundings)
    (settings: Settings)
    (searched: Set<string>)
    : Flow<Host, string, Found> =
    let mutable tests: TestSuite.Changed option = None
    let others imageOf =
        let changed = new TestSuite.Changed(project, assemblies, imageOf, surroundings)
        tests <- Some changed
        fun what text ->
            match what with
            | "tests" -> changed.Ask text
            | other -> "failed nobody knows what this asks: " + other
    let already = [ "searched", String.concat "\n" searched ]
    let wanted = $"missing --count={settings.Count} --seed={settings.Seed}"
    Proving.conversation known go surroundings project library sources already wanted others
    |> Proving.whileAllowed go
    |> Flow.ensuring (Flow.sync (fun () -> tests |> Option.iter (fun changed -> (changed :> IDisposable).Dispose())))
    |> Flow.map (fun text ->
        let found = read text
        let failing = tests |> Option.map _.Failing |> Option.defaultValue []
        { found with Failing = found.Failing @ failing })

let text (settings: Settings) (found: Found) =
    let valid = found.Changes |> List.filter (fun change -> change.Outcome <> Invalid) |> List.length
    let lines = [
        $"Mutation seed {settings.Seed}: {valid} valid mutants, {found.Changes.Length} candidates."
        for name in found.Failing do
            $"{name}: fails already, so it says nothing about the changes"
        for change in found.Changes do
            let explanation =
                match change.Outcome with
                | Missed -> "conditions too weak: changed behavior passed every checked condition and test"
                | KilledByTest -> $"caught: a test fails: {change.Detail}"
                | Killed -> "caught: a condition fails and its counterexample reproduces"
                | PossiblyEquivalent ->
                    "may be equivalent: no bounded input distinguished it; not a proof of equivalence"
                | SurvivedUnknown -> "unknown: no complete proof; not evidence that the conditions are sufficient"
                | Invalid -> "invalid: " + onOneLine (reasonOf change.Detail)
            let place = $"{change.Path}:{change.Line}:{change.Column}"
            $"{place}: {change.Kind}: `{onOneLine change.Before}` -> `{onOneLine change.After}`: {explanation}"
            if List.contains change.Outcome [ Missed; Killed; SurvivedUnknown ] && change.Detail <> "" then
                "  " + onOneLine change.Detail
        for label, key in [ "file", _.Path; "kind", _.Kind ] do
            $"By {label}:"
            for name, changes in found.Changes |> List.groupBy key |> List.sortBy fst do
                let outcomes =
                    changes
                    |> List.countBy (_.Outcome >> nameOf)
                    |> List.sortBy fst
                    |> List.map (fun (outcome, count) -> $"{outcome}={count}")
                    |> String.concat ", "
                $"  {name}: {outcomes}"
    ]
    String.concat "\n" lines + "\n"

let json (settings: Settings) (found: Found) =
    JsonSerializer.Serialize(
        {|
            version = 2
            seed = settings.Seed
            requested = settings.Count
            valid = found.Changes |> List.filter (fun change -> change.Outcome <> Invalid) |> List.length
            failingBefore = found.Failing
            changes = [
                for change in found.Changes do
                    {|
                        outcome = nameOf change.Outcome
                        kind = change.Kind
                        path = change.Path
                        line = change.Line
                        column = change.Column
                        before = change.Before
                        after = change.After
                        detail = (if change.Outcome = Invalid then reasonOf change.Detail else change.Detail)
                    |}
            ]
        |}
    )
    + "\n"
