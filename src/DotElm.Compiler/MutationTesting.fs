/// Mutation testing is advisory about conditions, but a reproduced wrong proof is a checker bug.
module DotElm.Compiler.MutationTesting

open System.Collections.Generic
open System.Text.Json
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Programs

type Options = {
    Count: int
    Seed: int
    Full: bool
    /// Also runs every answer of the prover in compiled code, to look for its faults. That takes most of the time.
    Audit: bool
    /// For the time that a proof may take, and that a change took.
    Clock: Elapsed.Elapsed
    /// Parts of the program that get no changes, because they were searched before.
    Searched: Set<string>
}
let defaults = { Count = 50; Seed = 217; Full = false; Audit = true; Clock = Elapsed.live; Searched = Set.empty }
type Mutant = {
    Index: int
    File: string
    Line: int
    Column: int
    Kind: string
    Before: string
    After: string
    Source: string
    Outcome: string
    Detail: string
    Milliseconds: int64
    Audits: Mutations.Observation list
    Unknowns: string list
}
/// The project's own tests, run by the caller because the compiler does not know the test package.
type Tests = {
    /// Files of tests, which are never changed: a changed test says nothing about the code.
    Holds: SourceFile -> bool
    /// Tests that already fail, which cannot catch anything.
    Baseline: string list
    /// The first test that fails on the changed sources and did not before.
    Failing: SourceFile list -> string option
}
type Report = {
    Seed: int
    Requested: int
    Valid: int
    BaselineFailures: string list
    Mutants: Mutant list
    /// The parts of the program where every change that was tried was noticed, or that had none to try. There are none
    /// when the search was stopped.
    Searched: Set<string>
}

let private qualified (name: GlobalName) = String.concat "." (name.Module.Name @ [ name.Name ])
let private hasClaims (source: SourceFile) =
    let selected =
        source.Path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")
    match Parser.parseModule source.Text with
    | Ok tree ->
        selected
        || tree.Declarations
           |> List.exists (fun declaration ->
               match declaration.Value with
               | ConditionedValue _
               | InvariantDeclaration _ -> true
               | _ -> false)
    | Error _ -> false

/// A program that is checked already, and what its rules gave.
type Checked = {
    Snapshot: Session.Snapshot
    Modules: Map<ModuleId, Module>
    /// It must not be at work while the changes are tried.
    Checker: Checks.Checker
    Answers: Checks.Answer list
}

type private Context = {
    Library: Generate.Library.Library
    Contents: Map<GlobalName, GlobalName>
    Lower: Session.Snapshot -> Map<ModuleId, Interface> -> Map<ModuleId, Module>
    Snapshot: Session.Snapshot
    Original: Slices.Whole
    Own: Set<ModuleId>
    /// Whether the program has any rule. That none is about a changed function is what the search is for.
    IsRuled: bool
    /// Conditions that already fail before any change.
    Baseline: Set<string>
    /// Conditions that are not proved before any change, so that they say nothing when they are not after one.
    Undecided: Set<string>
    Options: Options
    Tests: Tests option
    /// What is proved of the program as it is. A change is only asked about what it can touch.
    Proved: Checks.Checker option
    Surroundings: Surroundings
}

let private refused (tests: Tests option) (sources: SourceFile list) (options: Options) =
    if options.Count < 1 || options.Count > 2000 then
        Some "Mutation count must be between 1 and 2000; reduce --count."
    elif tests.IsNone && not (List.exists hasClaims sources) then
        Some(
            "No proof conditions, checks/ properties or tests were found. "
            + "Add requires, ensures, invariant, an exposed Bool property or an exposed Test."
        )
    elif sources |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
        Some "Module names must be unique across source roots. Rename a duplicate module."
    else
        None

/// Whether a quick proof stopped at a limit that a full one does not have. Its silence says nothing about the rule.
let private hurried (answers: Checks.Answer list) =
    answers |> List.exists (fun answer -> answer.Reason |> Option.exists ChecksOutcome.Reason.isDeferred)

let private having verdict (answers: Checks.Answer list) =
    answers
    |> List.filter (fun answer -> answer.Verdict = verdict)
    |> List.map (fun answer -> qualified answer.Property)
    |> Set.ofList

/// What fails and what is not decided before any change.
let private baseline (context: Context) =
    let checker =
        Checks.Checker(
            context.Library,
            context.Contents,
            context.Surroundings,
            context.Options.Clock,
            ?after = context.Proved
        )
    let answers, slow =
        let original = context.Original.Modules
        let answers = checker.Run(original, quick = not context.Options.Full).Answers
        if hurried answers then checker.Run(original, quick = false).Answers, true else answers, false
    {
        context with
            IsRuled = not answers.IsEmpty
            Baseline = having Checks.Verdict.Refuted answers
            Undecided = having Checks.Verdict.Unknown answers
            // An audit is there to doubt the prover, so it takes nothing from before.
            Proved = if context.Options.Audit then None else Some checker
            // What a quick proof leaves open here it leaves open after a change too, so it is not tried again.
            Options = { context.Options with Full = context.Options.Full || (slow && not context.Options.Audit) }
    }

/// The answer for one changed program, from its audits, in order of how much each finding matters.
let private judge (context: Context) (audits: Mutations.Observation list) detail (unknowns: string list) =
    let refuted (audit: Mutations.Observation) = audit.Verdict = "Refuted"
    let any test = List.exists test audits
    match () with
    | _ when any (fun audit -> audit.Verdict = "Proved" && audit.Failure.IsSome) -> Some "SURVIVED-PROVED"
    | _ when any (fun audit -> audit.Reproduced = Some false) -> Some "FALSE-COUNTEREXAMPLE"
    | _ when detail <> "" -> Some "CHECKER-ERROR"
    | _ when any (fun audit -> audit.Problem <> "" || (refuted audit && audit.Reproduced.IsNone)) -> Some "UNVALIDATED"
    | _ when
        any (fun audit ->
            refuted audit && audit.Reproduced = Some true && not (context.Baseline.Contains audit.Property))
        ->
        Some "KILLED"
    | _ when any refuted -> Some "BASELINE-FAILS"
    | _ when not unknowns.IsEmpty -> Some "SURVIVED-UNKNOWN"
    | _ when not context.IsRuled && context.Tests.IsNone -> Some "NO-OBLIGATIONS"
    | _ -> None

/// Proves a changed program that compiles, and replays every answer in compiled code when the options ask for it.
let private examineProofs (context: Context) seed modules =
    let checker =
        Checks.Checker(
            context.Library,
            context.Contents,
            context.Surroundings,
            context.Options.Clock,
            ?after = context.Proved
        )
    let mutable detail = ""
    let prove quick =
        try
            checker.Run(modules, quick = quick)
        with error ->
            detail <- error.Message
            { Checks.Report.Answers = []; Replayed = 0; Reused = 0; Notice = Some error.Message }
    // Without an audit nothing is asked about the quick answers, so a full proof does not need them first.
    let onlyFull = context.Options.Full && not context.Options.Audit
    let quick = prove (not onlyFull)
    let complete = if context.Options.Full && not onlyFull then prove false else quick
    let audit report tier =
        if context.Options.Audit then
            MutationReplay.audit context.Library context.Contents modules report seed tier context.Surroundings
        else
            MutationReplay.trusted report tier
    let first = audit quick (if onlyFull then "full" else "quick")
    let again =
        if context.Options.Full && not onlyFull then
            let seen, unseen =
                complete.Answers
                |> List.map (fun answer -> answer, MutationReplay.seenBefore first answer)
                |> List.partition (fun (_, before) -> before.IsSome)
            (seen |> List.map (fun (_, before) -> { before.Value with Tier = "full" }))
            @ audit { complete with Answers = List.map fst unseen } "full"
        else
            []
    let audits = first @ again
    let unknowns =
        complete.Answers
        |> List.filter (fun answer ->
            answer.Verdict = Checks.Verdict.Unknown && not (context.Undecided.Contains(qualified answer.Property)))
        |> List.map _.Diagnostic.Found
    judge context audits detail unknowns, detail, audits, unknowns, hurried complete.Answers

let private examine (context: Context) seed changed modules =
    let original, modules = Slices.around context.Original modules
    let outcome, detail, audits, unknowns, hurried = examineProofs context seed modules
    let undecided = outcome |> Option.forall (fun name -> List.contains name [ "SURVIVED-UNKNOWN"; "BASELINE-FAILS" ])
    let failing = if undecided then context.Tests |> Option.bind (fun tests -> tests.Failing changed) else None
    match failing, outcome with
    | Some test, _ -> "KILLED-BY-TEST", test, audits, unknowns, false
    | None, Some outcome ->
        let hurried = hurried && outcome = "SURVIVED-UNKNOWN"
        outcome, detail, audits, unknowns, hurried
    | None, None ->
        let differences =
            MutationValues.compare
                context.Library
                context.Contents
                context.Own
                original
                modules
                seed
                context.Surroundings
        let outcome =
            if differences |> List.exists (fun audit -> audit.Failure.IsSome) then "MISSED" else "POSSIBLY-EQUIVALENT"
        outcome, detail, audits @ differences, unknowns, false

/// The mutant, and whether more time could give it a better answer.
let private attempt (context: Context) sources index (source: SourceFile) (change: Mutations.Change) =
    let after = { source with Text = change.Source }
    let started = context.Options.Clock()
    let snapshot, reply = Session.update 2L [ Session.Replace after ] context.Snapshot
    let outcome, detail, audits, unknowns, hurried =
        if reply.Diagnostics.IsEmpty then
            let changed =
                sources |> List.map (fun (file: SourceFile) -> if file.Path = source.Path then after else file)
            examine context (context.Options.Seed + index) changed (context.Lower snapshot reply.Interfaces)
        else
            "INVALID", Diagnostics.text reply.Diagnostics, [], [], false
    {
        Index = index
        File = source.Path
        Line = change.Line
        Column = change.Column
        Kind = change.Kind
        Before = change.Before
        After = change.After
        Source = change.Source
        Outcome = outcome
        Detail = detail
        Milliseconds = context.Options.Clock() - started
        Audits = audits
        Unknowns = unknowns
    },
    hurried

/// Tries changes in seeded order until `Count` of them compile, for as long as it may.
let private campaign (go: unit -> bool) (context: Context) (sources: SourceFile list) =
    let modules = [
        let fixedFile file = context.Tests |> Option.exists (fun tests -> tests.Holds file)
        for source in sources |> List.filter (fixedFile >> not) |> List.sortBy (fun (file: SourceFile) -> file.Path) do
            if go () then source, Mutations.find source.Path context.Options.Searched source.Text
    ]
    let candidates: (SourceFile * Mutations.Possible) list = [
        for source, found in modules do
            for change in found.Possible do
                source, change
    ]
    let selected = Mutations.spread (fun (file: SourceFile) -> file.Path) context.Options.Seed 2000 candidates
    let written = HashSet<struct (string * string)>()
    // A change is written out when it is its turn, because most never get one.
    let waiting =
        (seq {
            for source, possible in selected do
                match possible.Make() with
                | Some change when written.Add(struct (source.Path, change.Source)) -> source, change, possible.Part
                | _ -> ()
        })
            .GetEnumerator()
    let take count = [
        let mutable left = count
        while left > 0 && go () && waiting.MoveNext() do
            left <- left - 1
            waiting.Current
    ]
    // Several at a time, but never more than are still wanted, so that the answer is the one that they give in turn.
    // A proof uses more than one thread itself, and has a time limit.
    let several = OwnThreads.perProcessor (fun processors -> processors / 2)
    let rec next valid index found =
        let wanted = take (context.Options.Count - valid)
        let tried =
            List.indexed wanted
            |> Array.ofList
            |> OwnThreads.map several (fun (offset, (source, change, _)) ->
                if go () then Some(attempt context sources (index + offset) source change) else None)
            |> List.ofArray
        // They take time from each other, so one that ran out of it is tried again alone, and gets more.
        let patient = { context with Context.Options = { context.Options with Full = true } }
        let mutants =
            List.zip wanted tried
            |> List.choose (function
                | (source, change, part), Some(mutant, true) when go () ->
                    Some(attempt patient sources mutant.Index source change |> fst, part)
                | (_, _, part), found -> found |> Option.map (fun (mutant, _) -> mutant, part))
        let valid = valid + (mutants |> List.filter (fun (mutant, _) -> mutant.Outcome <> "INVALID") |> List.length)
        let found = found @ mutants
        if wanted.IsEmpty || mutants.Length < wanted.Length then
            valid, found
        else
            next valid (index + wanted.Length) found
    let valid, found = next 0 0 []
    let weak = found |> List.filter (fun (mutant, _) -> mutant.Outcome = "MISSED") |> List.map snd |> Set.ofList
    let searched = if go () then modules |> List.map (fun (_, found) -> found.Parts) |> Set.unionMany else Set.empty
    valid, List.map fst found, searched - weak

let private compiled catalog lowerOne sources =
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    if reply.Diagnostics.IsEmpty then
        Ok(snapshot, Session.modules snapshot |> Map.map (fun _ owner -> lowerOne reply.Interfaces owner))
    else
        Error(Diagnostics.text reply.Diagnostics)

/// What is known of the program before any change: from its last check, or worked out here.
let private prepared (known: Checked option) (context: Context) =
    match known with
    | Some known -> {
        context with
            IsRuled = not known.Answers.IsEmpty
            Baseline = having Checks.Verdict.Refuted known.Answers
            Undecided = having Checks.Verdict.Unknown known.Answers
            Proved = Some known.Checker
      }
    | None -> baseline context

/// `known` is the program with these sources, when it is checked already.
let runWhile
    go
    (known: Checked option)
    catalog
    library
    (tests: Tests option)
    (sources: SourceFile list)
    (options: Options)
    (surroundings: Surroundings)
    =
    match refused tests sources options with
    | Some reason -> Error reason
    | None ->
        let known = if options.Audit then None else known
        let lowerOne interfaces owner = Lower.run (Bootstrap.meanings catalog) interfaces owner
        let start =
            match known with
            | Some known -> Ok(known.Snapshot, known.Modules)
            | None -> compiled catalog lowerOne sources
        match start with
        | Error reason -> Error reason
        | Ok(snapshot, original) ->
            let own = sources |> List.map _.Id |> Set.ofList
            let before = Session.modules snapshot
            // Checking gives a module that a change can't touch back as it was.
            let lower snapshot interfaces =
                Session.modules snapshot
                |> Map.map (fun id owner ->
                    if obj.ReferenceEquals(owner, before[id]) then original[id] else lowerOne interfaces owner)
            let context = {
                Library = library
                Contents = Bootstrap.contents catalog
                Lower = lower
                Snapshot = snapshot
                Original = Slices.whole own original
                Own = own
                IsRuled = false
                Baseline = Set.empty
                Undecided = Set.empty
                Options = options
                Tests = tests
                Proved = None
                Surroundings = surroundings
            }
            let context = prepared known context
            let valid, mutants, searched = campaign go context sources
            Ok {
                Seed = options.Seed
                Requested = options.Count
                Valid = valid
                BaselineFailures =
                    Set.toList context.Baseline @ (tests |> Option.map _.Baseline |> Option.defaultValue [])
                Mutants = mutants
                Searched = searched
            }

let run catalog library tests sources options surroundings =
    runWhile (fun () -> true) None catalog library tests sources options surroundings

let hasBugs report =
    report.Mutants
    |> List.exists (fun mutant ->
        List.contains mutant.Outcome [ "SURVIVED-PROVED"; "FALSE-COUNTEREXAMPLE"; "CHECKER-ERROR" ])

let json report =
    JsonSerializer.Serialize(
        {|
            version = 1
            seed = report.Seed
            requested = report.Requested
            valid = report.Valid
            baselineFailures = report.BaselineFailures
            mutants = report.Mutants
        |}
    )
    + "\n"

let text report =
    let lines = ResizeArray<string>()
    lines.Add $"Mutation seed {report.Seed}: {report.Valid} valid mutants, {report.Mutants.Length} candidates."
    for mutant in report.Mutants do
        let explanation =
            match mutant.Outcome with
            | "SURVIVED-PROVED" -> "PROVER BUG: answered proved, but compiled code fails"
            | "FALSE-COUNTEREXAMPLE" -> "PROVER BUG: the reported counterexample does not reproduce"
            | "MISSED" -> "conditions too weak: changed behavior passed every checked condition and test"
            | "KILLED-BY-TEST" -> $"caught: a test fails: {mutant.Detail}"
            | "KILLED" -> "caught: a condition fails and its counterexample reproduces"
            | "POSSIBLY-EQUIVALENT" ->
                "may be equivalent: no bounded input distinguished it; not a proof of equivalence"
            | "SURVIVED-UNKNOWN" -> "unknown: no complete proof; not evidence that the conditions are sufficient"
            | "BASELINE-FAILS" -> "the original program already fails these conditions; excluded from the score"
            | other -> other.ToLowerInvariant() + ": " + mutant.Detail
        let place = $"{mutant.File}:{mutant.Line}:{mutant.Column}"
        lines.Add $"{place}: {mutant.Kind}: `{mutant.Before}` -> `{mutant.After}`: {explanation}"
        for audit in mutant.Audits do
            match audit.Failure with
            | Some failure -> lines.Add $"  {audit.Tier} {audit.Property}: {failure}"
            | None -> ()
    for label, key in [ "file", (fun mutant -> mutant.File); "kind", (fun mutant -> mutant.Kind) ] do
        lines.Add $"By {label}:"
        for name, mutants in report.Mutants |> List.groupBy key |> List.sortBy fst do
            let outcomes =
                mutants
                |> List.countBy _.Outcome
                |> List.sortBy fst
                |> List.map (fun (outcome, count) -> $"{outcome}={count}")
                |> String.concat ", "
            lines.Add $"  {name}: {outcomes}"
    String.concat "\n" lines + "\n"
