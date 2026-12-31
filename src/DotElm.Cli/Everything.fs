/// `dotelm check`: one answer to whether a program is right, as far as its types, its rules and its tests can say.
module DotElm.Cli.Everything

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open System.Threading
open Axial
open Axial.Telemetry
open DotElm.Cli.Sources
open DotElm.Programs

/// A changed program that no rule and no test told from the original, so something is left unsaid.
type Gap = { Path: string; Line: int; Column: int; Before: string; After: string }

type Answer = {
    /// Errors in the code, or what the rules and tests gave.
    Report: Verification.Report
    /// Whether there is any rule or test at all.
    Says: bool
    /// How many questions about rules had an answer from before.
    Kept: int
}

let private proof (answer: Checks.Answer) : Verification.Finding = {
    Kind = Verification.Kind.Proof
    Diagnostic = answer.Diagnostic
    Basis = if answer.Verdict = Checks.Verdict.Proved then "proof" else $"{answer.Met} cases"
    Dependencies = answer.Lemmas |> List.map (fun name -> String.Join(".", name.Module.Name @ [ name.Name ]))
    Seed = None
    Arguments = None
    Shrink = None
    Diff = None
    ExceptionReason = None
    Refused = answer.Verdict = Checks.Verdict.Refused
}

/// An error in the code, whichever part found it.
let isMistake (item: Verification.Finding) = Verification.state item.Diagnostic.Code = "error"

let private mistake (diagnostic: Diagnostic) : Verification.Finding = {
    Kind = Verification.Kind.Unit
    Diagnostic = diagnostic
    Basis = "source checking"
    Dependencies = []
    Seed = None
    Arguments = None
    Shrink = None
    Diff = None
    ExceptionReason = None
    Refused = false
}

/// The answer for a project with these errors, in which nothing can be proved or tested yet.
let withMistakes (problems: Diagnostic list) : Answer =
    let nothing = TestSuite.nothing Verification.defaults
    { Report = { nothing with Results = List.map mistake problems }; Says = true; Kept = 0 }

/// The answer for a project without errors that has tests and nothing else.
let withTests (report: Verification.Report) : Answer = { Report = report; Says = not report.Results.IsEmpty; Kept = 0 }

/// The rules proved and the tests that were run, together.
let together (rules: Checks.Report) (tests: Verification.Report option) : Answer =
    let tests = tests |> Option.defaultWith (fun () -> TestSuite.nothing Verification.defaults)
    let report = { tests with Results = List.map proof rules.Answers @ tests.Results }
    { Report = report; Says = not report.Results.IsEmpty; Kept = rules.Reused }

/// Whether there are rules, only the compiler knows. With these it does not have to be asked.
let private hasRules (source: SourceFile) =
    source.Path.StartsWith("checks/", StringComparison.Ordinal)
    || Regex.IsMatch(source.Text, @"^\s*(requires|ensures|invariant)\b", RegexOptions.Multiline)

/// What is no error but should be known.
let notices (library: Native.Own) (sources: SourceFile list) : string list =
    let wanted = Native.withRules library "notices"
    let said = Native.alone [ for source in sources -> source.Path, source.Text ] wanted |> Host.run
    match said with
    | Ok text -> text.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
    | Error reason -> raise (Host.GivenUp reason)

/// The signatures and effects that are not written, for a project that wants to be warned of them. They are told when
/// the types fit.
let private missingLines project (library: Native.Own) : string list =
    if library.Unwritten <> Settings.Unwritten.Warned then
        []
    else
        let asked = { library with Unwritten = Settings.Unwritten.Refused }
        match Native.errors project asked Project.Part.Everything |> Host.run with
        | Error reason -> raise (Host.GivenUp reason)
        | Ok errors ->
            let missing = errors |> List.filter MissingLines.isOne
            [
                for item in missing do
                    let place = item.Range.Start
                    $"{item.Path}:{place.Line}:{place.Column}: warning: {item.Found}. {item.Hint}"
                yield! MissingLines.advice project missing.Length |> Option.toList
            ]

/// Keeps what it knows between answers, so that after an edit only what depends on it is done again. `recordings`
/// repeats those that the project has.
type Checker
    (
        project: string,
        library: Native.Own,
        assemblies: Reflection.Assembly list,
        surroundings: Surroundings,
        ?recordings: SourceFile list -> Verification.Finding list,
        ?memory: Remembered.Place,
        ?isAskedAgain: bool,
        ?helpers: Proving.Helpers
    ) =
    let before = memory |> Option.map (Remembered.load >> Host.get) |> Option.defaultValue Remembered.nothing
    let known = Proving.Known(before.Solved, ?helpers = helpers)
    /// For programs that this makes itself. The lines of the project were asked for by then.
    let unasked = { library with Unwritten = Settings.Unwritten.NotAsked }
    let passed = TestSuite.Passed(before.Passed |> Seq.map KeyValuePair)
    /// What the last tests rested on. The others are of older versions, so they are not kept.
    let mutable used = before.Passed
    let mutable searched = before.Searched
    /// Only for one who asks again after an edit: it takes longer to start and keeps its memory.
    let staying = if isAskedAgain = Some true then Some(Proving.staying project known) else None
    let spare = if isAskedAgain = Some true then Some(new TestSuite.Spare()) else None
    let prove tests sources =
        match staying with
        | Some staying -> Proving.proveAgain staying known tests surroundings project library sources
        | None -> Proving.prove known surroundings project library sources

    let remember () =
        let found: Remembered.Memory = { Solved = known.Used; Passed = used; Searched = searched }
        memory |> Option.iter (fun place -> Remembered.save place found |> Host.get)

    /// The tests as they were in the program that the compiler that stays knew at its start.
    let mutable testsAtStart: TestSuite.Whole option = None
    let mutable testsAgain = 0
    /// For each file its text when it was asked about, and what was said.
    let mutable noticed: Map<string, string * string list> = Map.empty

    let runTests unlessRules again sources =
        Timing.step "the tests" (fun () ->
            TestSuite.remembering library assemblies project unlessRules passed surroundings again spare sources)

    /// The tests as they were at the start of the compiler that stays, when it can say which an edit can matter to.
    let testsBefore () =
        match staying, testsAtStart with
        | Some staying, Some before when staying.Start = Some before.Files -> Some before
        | _ -> None

    /// A program of only the tests that an edit can matter to.
    let testsAfter (sources: SourceFile list) before text : TestSuite.Again =
        testsAgain <- testsAgain + 1
        let assemblies = staying |> Option.bind _.Assemblies |> Option.defaultValue assemblies
        { Made = Assembled.testsAfter "Tests" library assemblies sources text; Before = before }

    /// The tests run while the rules are proved.
    let whole hasTests sources =
        flow {
            let! toRepeat = Deferred.make ()
            let before = if hasTests then testsBefore () else None
            let tests = flow {
                let! again =
                    match before with
                    | Some before -> Deferred.await toRepeat |> Flow.map (Option.map (testsAfter sources before))
                    | None -> Flow.succeed None
                return! Flow.sync (fun () -> if hasTests then runTests false again sources else None)
            }
            let! tests = Flow.fork tests
            let wanted: Proving.TestsAgain option =
                before
                |> Option.map (fun before -> {
                    Also = TestSuite.toRepeat before passed
                    Tell = fun text -> Deferred.succeedNow (Some text) toRepeat |> ignore
                })
            let! rules = prove wanted sources |> Activity.traceOn Timing.source "the rules"
            match rules with
            | Error errors -> return withMistakes errors
            | Ok rules ->
                // Unless it was told which, all of them are needed.
                Deferred.succeedNow None toRepeat |> ignore
                let! tests = Fiber.join tests
                match tests with
                | None -> return together rules None
                | Some(report, found, whole) ->
                    used <- found
                    if staying |> Option.exists (fun it -> it.Start = Some whole.Files) then testsAtStart <- Some whole
                    return together rules (Some report)
        }
        |> Flow.scoped
        |> Host.run
        |> Result.defaultWith (Host.GivenUp >> raise)

    member _.Project = project

    member _.Check(sources: SourceFile list) : Answer =
        if staying.IsNone then known.Forget()
        let hasTests = List.exists TestSuite.isSuite sources
        let answer =
            // Most projects have no rules, and then one program is all that has to be made.
            let isSmall = staying.IsNone && hasTests && not (List.exists hasRules sources)
            match (if isSmall then runTests true None sources else None) with
            | Some(report, found, _) ->
                used <- found
                withTests report
            | None -> whole hasTests sources
        let found =
            match recordings with
            | Some repeat when not (List.exists isMistake answer.Report.Results) ->
                Timing.step "recordings" (fun () -> repeat sources)
            | _ -> []
        Timing.step "keeping what was found" remember
        if found.IsEmpty then
            answer
        else
            { answer with Report = { answer.Report with Results = answer.Report.Results @ found }; Says = true }

    /// The same as `notices`. What is said about a file depends on that file alone, so only those with
    /// another text than before are asked about.
    member _.Notices(sources: SourceFile list) : string list =
        let isKnown (source: SourceFile) =
            match Map.tryFind source.Path noticed with
            | Some(text, _) -> text = source.Text
            | None -> false
        let asked = sources |> List.filter (isKnown >> not)
        let said = if asked.IsEmpty then [] else notices library asked
        let about (source: SourceFile) =
            if isKnown source then
                snd noticed[source.Path]
            else
                said |> List.filter _.StartsWith(source.Path + ":", StringComparison.Ordinal)
        noticed <- Map.ofList [ for source in sources -> source.Path, (source.Text, about source) ]
        (sources |> List.collect (fun source -> snd noticed[source.Path])) @ missingLines project library

    /// After how many edits only the tests ran that the edit could matter to.
    member _.TestsAgain = testsAgain

    interface IDisposable with
        member _.Dispose() =
            staying |> Option.iter (fun it -> (it :> IDisposable).Dispose())
            spare |> Option.iter (fun it -> (it :> IDisposable).Dispose())

    /// Changes the program, which has no errors, in small ways for as long as it may, and gives the changes that
    /// nothing
    /// noticed. That is done where its text is new since the last time, or where something was missing then, or
    /// `everywhere`. Nothing when it was stopped.
    member _.Gaps(sources: SourceFile list, count: int, everywhere: bool, go: unit -> bool) =
        let settings = { Missing.defaults with Count = count }
        let already = if everywhere then Set.empty else searched
        match Missing.look known go project unasked assemblies sources surroundings settings already |> Host.run with
        | _ when not (go ()) -> Ok []
        | Error reason -> Error reason
        | Ok found ->
            searched <- found.Searched
            remember ()
            Ok [
                for change in found.Changes do
                    if change.Outcome = Missing.Missed then
                        {
                            Path = change.Path
                            Line = change.Line
                            Column = change.Column
                            Before = change.Before
                            After = change.After
                        }
            ]

/// Whether a rule held for every case that was tried: nobody has to act on it.
let private isTested (item: Verification.Finding) = item.Kind = Verification.Kind.Proof && item.Diagnostic.Code = "Q004"

/// Where those rules are, in few words, so that they don't hide what is wrong.
let private tested items =
    if List.isEmpty items then
        []
    else
        [
            "Tested but not proved, which is enough until a release (`dotelm prove` says why):"
            for path, items in items |> List.groupBy (fun (item: Verification.Finding) -> item.Diagnostic.Path) do
                let lines = items |> List.map _.Diagnostic.Range.Start.Line |> List.distinct |> List.map string
                $"""    {path}: {String.Join(", ", lines)}"""
            ""
        ]

/// What is wrong and where, in words. Nothing is said about what is right.
let private explain (item: Verification.Finding) =
    let found = item.Diagnostic
    let isProof = item.Kind = Verification.Kind.Proof
    let isMistake = isMistake item
    let heading =
        match found.Code with
        | "V001"
        | "Q001"
        | "Q007" -> None
        | "Q004" when not isProof -> None
        | "Q002" -> Some "this rule is broken"
        | "Q003" -> Some "the prover made a mistake here; please report it"
        | "Q006" when isProof -> Some "this rule was not checked"
        | _ when isProof -> Some "this rule was tested but is not proved"
        | code when isMistake -> Some $"error {code}"
        | code -> Some $"test {Verification.state code}: {Uri.UnescapeDataString found.Id}"
    [
        match heading with
        | None -> ()
        | Some _ when item.Refused ->
            Checks.refusalText found
            ""
        | Some heading ->
            $"{found.Path}:{found.Range.Start.Line}:{found.Range.Start.Column}: {heading}"
            yield! Verification.indented found.Found
            for more in List.choose id [ item.Arguments |> Option.map ((+) "with "); item.Shrink; item.Diff ] do
                yield! Verification.indented more
            if isMistake then yield! Verification.indented ("expected " + found.Expected)
            if isMistake || isProof then yield! Verification.indented found.Hint
            for related in found.Related do
                $"    {related.Path}:{related.Range.Start.Line}:{related.Range.Start.Column}: {related.Message}"
            ""
    ]

let private several count (noun: string) = if count = 1 then $"1 {noun}" else $"{count} {noun}s"

/// `project` is the folder as the command was given it.
let text (project: string) (answer: Answer) =
    let results = answer.Report.Results
    let count kind codes =
        results
        |> List.filter (fun item ->
            (item.Kind = Verification.Kind.Proof) = kind && List.contains item.Diagnostic.Code codes)
        |> List.length
    let proved, open' = count true [ "Q001"; "Q007" ], count true [ "Q004" ]
    let unchecked =
        results |> List.filter (fun item -> item.Diagnostic.Code = "Q006" && not item.Refused) |> List.length
    let passed = count false [ "V001"; "Q004" ]
    let wrong = results.Length - proved - open' - unchecked - passed
    let good = Verification.exitCode answer.Report = 0
    let verdict =
        if not answer.Says then
            "OK so far: the types fit. No rule or test says what the program must do."
        else
            let parts = [
                if wrong > 0 then several wrong "problem"
                if proved > 0 then several proved "rule" + " proved"
                if open' > 0 then several open' "rule" + " tested but not proved"
                if unchecked > 0 then several unchecked "rule" + " NOT CHECKED"
                if passed > 0 then several passed "test" + " passed"
            ]
            (if good then "OK: " else "NOT OK: ") + String.Join(", ", parts) + "."
    let enough, others = Verification.ordered answer.Report |> List.partition isTested
    let missing = results |> List.filter (fun item -> MissingLines.isOne item.Diagnostic) |> List.length
    let advice = MissingLines.advice project missing
    String.Join("\n", tested enough @ List.collect explain others @ [ verdict ] @ Option.toList advice @ [ "" ])

/// A long expression is cut: its place says which it is.
let private short (code: string) = if code.Length > 80 then code.Substring(0, 77) + "..." else code

let gapsText (gaps: Gap list) =
    if gaps.IsEmpty then
        ""
    else
        let lines = [
            for gap in gaps do
                $"{gap.Path}:{gap.Line}:{gap.Column}: no rule or test notices if "
                + $"`{short gap.Before}` becomes `{short gap.After}`."
            "The program is not wrong for that, but nothing says what must be true there. If it matters, write"
            "that down as a rule or test: what must hold, and not what the code does now."
            ""
        ]
        String.Join("\n", lines)

/// Whether the types fit and nothing that was asked for is broken. Without rules or tests nothing was asked.
let exitCode answer = if answer.Says then Verification.exitCode answer.Report else 0

/// How many changed programs are tried. `mutate` takes any number.
let changes = 20

/// Answers again whenever a file is saved, until it is stopped.
let watch
    (checker: Checker)
    (everywhere: bool)
    (read: Flow<Host.Host, Never, SourceFile list option>)
    (say: string -> unit)
    : Flow<Host.Host, Never, unit> =
    let answer sources (stop: CancellationToken) =
        let answer = checker.Check sources
        say (text checker.Project answer)
        if answer.Says && exitCode answer = 0 then
            let same () = not stop.IsCancellationRequested && Host.get read |> Option.forall ((=) sources)
            match checker.Gaps(sources, changes, everywhere, same) with
            | Ok gaps when same () -> say (gapsText gaps)
            | Ok _ -> ()
            | Error reason -> say (reason + "\n")
    flow {
        let seen = ref []
        while true do
            match! read with
            | Some sources when sources <> seen.Value ->
                seen.Value <- sources
                do! Flow.fromBlocking (answer sources)
            | _ -> do! Flow.sleep (TimeSpan.FromMilliseconds 200.)
    }
