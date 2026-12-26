/// `dotelm check`: one answer to whether a program is right, as far as its types, its rules and its tests can say.
module DotElm.Cli.Everything

open System
open System.Threading
open Axial
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Programs

/// A changed program that no rule and no test told from the original, so something is left unsaid.
type Gap = { Path: string; Line: int; Column: int; Before: string; After: string }

type Answer = {
    /// Errors in the code, or what the rules and tests gave.
    Report: Verification.Report
    /// Whether there is any rule or test at all.
    Says: bool
    /// How many rules rest on the same code as when they were proved before.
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
}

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
}

/// The answer for a project with these errors, in which nothing can be proved or tested yet.
let withMistakes (problems: Diagnostic list) : Answer =
    let nothing = TestSuite.nothing Verification.defaults
    { Report = { nothing with Results = List.map mistake problems }; Says = true; Kept = 0 }

/// The answer for a project without errors that has tests and nothing else.
let withTests (report: Verification.Report) : Answer = { Report = report; Says = not report.Results.IsEmpty; Kept = 0 }

/// The quick answers, and for a rule they leave open the thorough one.
let private prove (run: bool -> Result<Checks.Report, 'problem>) =
    match run true with
    | Ok quick when quick.Answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Unknown) ->
        run false |> Result.map (fun thorough -> { thorough with Reused = quick.Reused })
    | answer -> answer

/// The rules proved and the tests that were run, together.
let together (rules: Checks.Report) (tests: Verification.Report option) : Answer =
    let tests = tests |> Option.defaultWith (fun () -> TestSuite.nothing Verification.defaults)
    let report = { tests with Results = List.map proof rules.Answers @ tests.Results }
    { Report = report; Says = not report.Results.IsEmpty; Kept = rules.Reused }

/// What can be proved of a project that the compiler in Elm checked. It is kept in `memory`.
let proveCore
    (checkerOf: Map<GlobalName, GlobalName> -> Checks.Checker)
    (program: Core.CoreRead.Program)
    (memory: Remembered.Place option)
    : Checks.Report =
    let checker = checkerOf program.Contents
    let before = memory |> Option.map (Remembered.load >> Host.get) |> Option.defaultValue Remembered.nothing
    checker.Remember before.Proofs
    let rules =
        Timing.step "proving the rules" (fun () -> prove (fun quick -> Ok(checker.Run(program.Modules, quick = quick))))
        |> Result.defaultWith (fun () -> invalidOp "A program that was read has no errors.")
    let proofs = checker.Kept |> Seq.map (fun entry -> entry.Key, entry.Value) |> List.ofSeq
    memory |> Option.iter (fun place -> Remembered.save place { before with Proofs = proofs } |> Host.get)
    rules

/// Repeats kept recordings in the project. Modules are only lowered when the project has some.
type RecordingCheck =
    Held.Held
        -> DotElm.Compiler.Checking.Session.Reply
        -> (unit -> Map<ModuleId, Core.Module>)
        -> Verification.Finding list

/// Keeps what it knows between answers, so that after an edit only what depends on it is done again.
/// `start` is a program that is checked already, to begin with.
type Checker
    (
        project: string,
        catalog: Bootstrap.Catalog,
        assemblies: Reflection.Assembly list,
        surroundings: Surroundings,
        ?start: Held.Held,
        ?recordings: RecordingCheck,
        ?memory: Remembered.Place
    ) =
    let proofs = Build.PropertySession(catalog, assemblies, surroundings)
    let mutable searched: Set<string> = Set.empty
    let mutable answers: Checks.Answer list = []
    let mutable held = start |> Option.defaultWith (fun () -> Held.empty catalog)
    let tests = TestAdapter.Adapter(catalog, assemblies, (fun () -> held))
    let mutable lowered = Build.empty
    do
        match memory with
        | Some place ->
            let before = Remembered.load place |> Host.get
            proofs.Checker.Remember before.Proofs
            tests.Remember before.Passed
            searched <- before.Searched
        | None -> ()
    let remember () =
        let proofs = proofs.Checker.Kept |> Seq.map (fun entry -> entry.Key, entry.Value) |> List.ofSeq
        let found: Remembered.Memory = { Proofs = proofs; Passed = tests.Passed; Searched = searched }
        memory |> Option.iter (fun place -> Remembered.save place found |> Host.get)

    let loweredModules (reply: DotElm.Compiler.Checking.Session.Reply) () =
        let cache, modules, _ = Build.prepare catalog held.Snapshot reply.Interfaces lowered
        lowered <- cache
        modules

    let update (sources: SourceFile list) =
        let next, reply = Timing.step "reading and checking types" (fun () -> Held.follow catalog sources held)
        held <- next
        reply

    member _.Check(sources: SourceFile list) : Answer =
        let reply = update sources
        let proved () =
            Timing.step "proving the rules" (fun () ->
                prove (fun quick -> proofs.Run(held.Snapshot, reply, quick = quick)))
        match (if reply.Diagnostics.IsEmpty then proved () else Error reply.Diagnostics) with
        | Error problems -> withMistakes problems
        | Ok rules ->
            answers <- rules.Answers
            let tests =
                if List.exists TestAdapter.isSuite sources then
                    Timing.step "the tests" (fun () ->
                        Some(TestSuite.runWith tests project surroundings None Verification.defaults))
                else
                    None
            let answer = together rules tests
            let found =
                recordings
                |> Option.map (fun check ->
                    Timing.step "recordings" (fun () -> check held reply (loweredModules reply)))
                |> Option.defaultValue []
            Timing.step "keeping what was found" remember
            if found.IsEmpty then
                answer
            else
                { answer with Report = { answer.Report with Results = answer.Report.Results @ found }; Says = true }

    /// Changes the program that was checked last in small ways for as long as it may, and gives the changes that
    /// nothing noticed. That is done where its text is new since the last time, or where something was missing then,
    /// or `everywhere`.
    member _.Gaps(sources: SourceFile list, count: int, everywhere: bool, go: unit -> bool) : Result<Gap list, string> =
        let library = Generate.Library.load assemblies
        let tests = TestSuite.forMutation project tests sources surroundings
        let settings = { MutationTesting.defaults with Count = count; Audit = false }
        let settings = { settings with Searched = if everywhere then Set.empty else searched }
        let known: MutationTesting.Checked = {
            Snapshot = held.Snapshot
            Modules = proofs.Modules
            Checker = proofs.Checker
            Answers = answers
        }
        MutationTesting.runWhile go (Some known) catalog library tests sources settings surroundings
        |> Result.bind (fun report ->
            if not report.Searched.IsEmpty then
                searched <- report.Searched
                remember ()
            if MutationTesting.hasBugs report then
                Error("The prover contradicted itself. Please report this:\n" + MutationTesting.text report)
            else
                Ok [
                    for mutant in report.Mutants do
                        if mutant.Outcome = "MISSED" then
                            {
                                Path = mutant.File
                                Line = mutant.Line
                                Column = mutant.Column
                                Before = mutant.Before
                                After = mutant.After
                            }
                ])

/// Whether a rule held for every case that was tried: nobody has to act on it.
let private isTested (item: Verification.Finding) = item.Kind = Verification.Kind.Proof && item.Diagnostic.Code = "Q004"

/// Where those rules are, in few words, so that they don't hide what is wrong.
let private tested items =
    if List.isEmpty items then
        []
    else
        [
            "Tested but not proved, which is enough until a release (`dotelm prove --full` says why):"
            for path, items in items |> List.groupBy (fun (item: Verification.Finding) -> item.Diagnostic.Path) do
                let lines = items |> List.map _.Diagnostic.Range.Start.Line |> List.distinct |> List.map string
                $"""    {path}: {String.Join(", ", lines)}"""
            ""
        ]

/// What is wrong and where, in words. Nothing is said about what is right.
let private explain (item: Verification.Finding) =
    let found = item.Diagnostic
    let isProof = item.Kind = Verification.Kind.Proof
    let isMistake = Verification.state found.Code = "error"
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

let text (answer: Answer) =
    let results = answer.Report.Results
    let count kind codes =
        results
        |> List.filter (fun item ->
            (item.Kind = Verification.Kind.Proof) = kind && List.contains item.Diagnostic.Code codes)
        |> List.length
    let proved, open' = count true [ "Q001"; "Q007" ], count true [ "Q004"; "Q005" ]
    let unchecked = count true [ "Q006" ]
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
    String.Join("\n", tested enough @ List.collect explain others @ [ verdict; "" ])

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
        say (text answer)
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
