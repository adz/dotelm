/// The tests of a project. User code never runs in this process: each root has a bounded worker of its own.
module DotElm.Cli.TestSuite

open System
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json.Nodes
open Axial
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Programs
open DotElm.Cli.Verification

let private point = { Offset = 0; Line = 1; Column = 1 }
let private nowhere = { Start = point; End = point }
let private hash (bytes: byte array) = Convert.ToHexStringLower(SHA256.HashData bytes)
let private hashText value = Encoding.UTF8.GetBytes(value: string) |> hash

/// FNV-1a32 over the ID byte length, UTF-8 ID and signed seed, both integers little-endian.
let leafSeed (identifier: string) seed =
    let bytes = Encoding.UTF8.GetBytes identifier
    let little value = [| for offset in 0..3 -> byte ((uint32 value >>> (offset * 8)) &&& 255u) |]
    Array.concat [ little bytes.Length; bytes; little seed ]
    |> Array.fold
        (fun state value -> uint32 ((uint64 (state ^^^ uint32 value) * 16777619UL) &&& 0xffffffffUL))
        2166136261u
    |> int32

let private finding kind identifier path range code found basis = {
    Kind = kind
    Diagnostic = {
        Id = identifier
        Code = code
        Path = path
        Range = range
        Expected = "a completed successful test without a fault"
        Found = found
        Hint = "Run only this test with --test " + identifier + "."
        Related = []
    }
    Basis = basis
    Dependencies = []
    Seed = None
    Arguments = None
    Shrink = None
    Diff = None
    ExceptionReason = None
}

let private empty (settings: Options) (selection: string option) = {
    Scope = selection |> Option.map Scope.Selected |> Option.defaultValue Scope.All
    SourceFingerprint = None
    ConfigurationFingerprint = None
    Options = settings
    Complete = true
    Results = []
    Work = { Replayed = Some 0; Generated = Some 0; Admitted = Some 0; Rejected = None; Reused = Some 0 }
    Artifacts = []
    Next = []
    RequestError = None
}

/// The report of a project without tests.
let nothing settings = empty settings None

let invalid settings selection message = { empty settings selection with RequestError = Some message; Complete = false }

type private Leaf = { Id: string; Index: int; Fuzz: bool; Skipped: bool; Selected: bool }
type private Discovery = { Root: TestAdapter.Root; Session: TestWorker.Session; Mode: string; Leaves: Leaf list }
type private Executed = {
    Finding: Finding
    Generated: int option
    Admitted: int option
    Replayed: int
    Snapshots: Snapshots.Snapshot list
}

let private rootFinding (root: TestAdapter.Root) code message =
    finding Kind.Unit root.Id root.Path root.Range code message "isolated root discovery"

let private workerFailure root (leaf: Leaf option) failure =
    let code =
        match failure with
        | ChecksReplay.WorkerFailure.Timeout _
        | ChecksReplay.WorkerFailure.Resource _ -> "V004"
        | ChecksReplay.WorkerFailure.Crash _ -> "V003"
        | ChecksReplay.WorkerFailure.Infrastructure _ -> "V012"
    match leaf with
    | None -> rootFinding root code (ChecksReplay.failureText failure)
    | Some leaf ->
        finding
            (if leaf.Fuzz then Kind.Fuzz else Kind.Unit)
            leaf.Id
            root.Path
            root.Range
            code
            (ChecksReplay.failureText failure)
            "isolated compiled execution"

let private resultFailure (response: JsonNode) =
    match response["workerFailure"] with
    | null -> None
    | kind ->
        let message = response["message"].GetValue<string>()
        match kind.GetValue<string>() with
        | "resource" -> Some(ChecksReplay.WorkerFailure.Resource message)
        | "fault"
        | "crash" -> Some(ChecksReplay.WorkerFailure.Crash message)
        | _ -> Some(ChecksReplay.WorkerFailure.Infrastructure message)

let private discover
    (kept: TestWorker.Session -> TestWorker.Session)
    (prepared: TestAdapter.Prepared)
    (settings: Options)
    (surroundings: Surroundings)
    (root: TestAdapter.Root)
    =
    match TestAdapter.image prepared root with
    | Error problems -> Error(rootFinding root "V012" (String.concat "\n" problems))
    | Ok image ->
        let session = new TestWorker.Session(image, prepared.References, settings.Limits, surroundings)
        let session = kept session
        match session.Run [ 0L ] with
        | Error failure -> Error(workerFailure root None failure)
        | Ok response ->
            match resultFailure response with
            | Some failure -> Error(workerFailure root None failure)
            | None ->
                let value = response["value"]
                let leaves =
                    value["leaves"].AsArray()
                    |> Seq.map (fun item ->
                        let labels =
                            item["labels"].AsArray()
                            |> Seq.map (fun label -> Uri.EscapeDataString(label.GetValue<string>()))
                        let suffix = String.concat "/" labels
                        {
                            Id = if suffix = "" then root.Id else root.Id + "/" + suffix
                            Index = item["index"].GetValue<int>()
                            Fuzz = item["fuzz"].GetValue<bool>()
                            Skipped = item["skipped"].GetValue<bool>()
                            Selected = item["selected"].GetValue<bool>()
                        })
                    |> Seq.toList
                if leaves.IsEmpty then
                    Error(rootFinding root "V011" "The declared suite is empty.")
                elif leaves |> List.countBy _.Id |> List.exists (fun (_, count) -> count > 1) then
                    Error(
                        rootFinding root "V011" "Duplicate label paths within this root; rename the duplicate labels."
                    )
                else
                    Ok { Root = root; Session = session; Mode = value["mode"].GetValue<string>(); Leaves = leaves }

let private decode (discovery: Discovery) (leaf: Leaf) seed (response: JsonNode) =
    let value = response["value"]
    let failures = value["failures"].AsArray() |> Seq.toList
    let code =
        if not (isNull response["fault"]) then "V003"
        elif failures |> List.exists (fun failure -> failure["invalid"].GetValue<bool>()) then "V011"
        else value["code"].GetValue<string>()
    let arguments =
        failures
        |> List.choose (fun failure ->
            if isNull failure["arguments"] then None else Some(failure["arguments"].GetValue<string>()))
    let found =
        if not (isNull response["fault"]) then
            response["fault"].GetValue<string>()
        elif failures.IsEmpty then
            (if leaf.Fuzz then "Sampled successfully; not a universal proof." else "Executed successfully.")
        else
            failures |> List.map (fun failure -> failure["message"].GetValue<string>()) |> String.concat "\n"
    let basis = "upstream Test.Runner.fromTest/getFailureReason; compiled execution"
    let basis = if leaf.Fuzz then basis + "; case digest " + response["caseDigest"].GetValue<string>() else basis
    let shrinks = response["shrinks"].GetValue<int>()
    {
        finding
            (if leaf.Fuzz then Kind.Fuzz else Kind.Unit)
            leaf.Id
            discovery.Root.Path
            discovery.Root.Range
            code
            found
            basis with
            Seed = if leaf.Fuzz then Some seed else None
            Arguments = if arguments.IsEmpty then None else Some(String.concat "; " arguments)
            Shrink =
                if leaf.Fuzz && not failures.IsEmpty then
                    match response["stopped"].GetValue<string>() with
                    | "" -> Some $"shrinking completed after {shrinks} steps"
                    | limit ->
                        Some $"stopped by the {limit} limit after {shrinks} steps; a smaller failing value may exist"
                else
                    None
    }

/// Whether a test failed again in the same way. How far shrinking gets in a fixed time varies.
let private same (first: JsonNode) (second: JsonNode) =
    let code (response: JsonNode) =
        if isNull response["workerFailure"] then response["value"].["code"].GetValue<string>() else ""
    if isNull first["workerFailure"] && first["stopped"].GetValue<string>() = "time" then
        code first = code second
    else
        first.ToJsonString() = second.ToJsonString()

/// A test that passed still has to match its approved files.
let private compared project (result: Finding) (response: JsonNode) =
    let changed code found diff = {
        result with
            Diagnostic = { result.Diagnostic with Code = code; Found = found }
            Diff = diff
    }
    let snapshots =
        response["snapshots"].AsObject()
        |> Flow.traverse (fun item ->
            Snapshots.read project result.Diagnostic.Id item.Key (item.Value.GetValue<string>()))
        |> Host.run
        |> Result.defaultWith (string >> failwith)
    let different = snapshots |> List.filter (Snapshots.matches >> not)
    let told (snapshot: Snapshots.Snapshot) = snapshot.Path + "\n" + Snapshots.diff snapshot
    let diff = different |> List.map told |> String.concat "\n"
    let approve = $"Run dotelm approve --project {project} --test {result.Diagnostic.Id} if this is right."
    if not (List.contains result.Diagnostic.Code [ "V001"; "Q004" ]) then
        result, []
    elif not (isNull response["conflict"]) then
        let name = response["conflict"].GetValue<string>()
        changed "V011" $"Two snapshots named '{name}' have different content. Give each its own name." None, []
    elif different.IsEmpty then
        result, snapshots
    elif different |> List.exists (fun snapshot -> snapshot.Approved.IsSome) then
        changed "V008" ("The snapshot changed. " + approve) (Some diff), snapshots
    else
        changed "V007" ("Nothing is approved yet. " + approve) (Some diff), snapshots

let private execute project (settings: Options) (discovery: Discovery) (leaf: Leaf) =
    let seed = leafSeed leaf.Id settings.Seed
    let words = [
        1L
        int64 leaf.Index
        int64 seed
        int64 settings.Count
        if leaf.Fuzz then 1L else 0L
    ]
    let attempt () = discovery.Session.Run words
    let failed failure = {
        Finding = workerFailure discovery.Root (Some leaf) failure
        Generated = None
        Admitted = None
        Replayed = 0
        Snapshots = []
    }
    match attempt () with
    | Error failure -> failed failure
    | Ok response ->
        match resultFailure response with
        | Some failure -> failed failure
        | None ->
            let result = decode discovery leaf seed response
            let replayed = leaf.Fuzz && result.Diagnostic.Code = "V002"
            let result =
                if not replayed then
                    result
                else
                    discovery.Session.Fresh()
                    match attempt () with
                    | Ok repeated when same response repeated -> {
                        result with
                            Basis = result.Basis + "; fresh worker reproduced the same cases and shrunk failure"
                      }
                    | _ -> {
                        result with
                            Diagnostic = {
                                result.Diagnostic with
                                    Code = "V009"
                                    Found = "The final fresh-worker rerun did not reproduce the same failure."
                            }
                      }
            let result, snapshots = compared project result response
            {
                Finding = result
                Generated = Some(response["generated"].GetValue<int>())
                Admitted = Some(response["admitted"].GetValue<int>())
                Replayed = if replayed then 1 else 0
                Snapshots = snapshots
            }

/// What came of one root. Its worker is gone by then, so a project with many roots does not keep many processes.
type private Suite = { Mode: string; Slowest: int64; Reused: bool; Executed: Executed list }

let private notRun (root: TestAdapter.Root) (leaf: Leaf) reason = {
    Finding =
        finding
            (if leaf.Fuzz then Kind.Fuzz else Kind.Unit)
            leaf.Id
            root.Path
            root.Range
            "V006"
            reason
            "upstream runner selection"
    Generated = Some 0
    Admitted = Some 0
    Replayed = 0
    Snapshots = []
}

let private focusedOut = "Focused out by Test.only."

/// Runs the tests of a root in turn, and stops after one for which `last` holds.
let private runRoot last project prepared (settings: Options) surroundings (selection: string option) root =
    let mutable session: TestWorker.Session option = None
    let kept opened =
        session <- Some opened
        opened
    try
        discover kept prepared settings surroundings root
        |> Result.map (fun discovery ->
            let mutable slowest = 0L
            let mutable stopped = false
            let executed = [
                for leaf in discovery.Leaves do
                    if not stopped && (selection.IsNone || selection = Some root.Id || selection = Some leaf.Id) then
                        if leaf.Skipped || not leaf.Selected then
                            notRun root leaf (if leaf.Skipped then "Explicitly skipped by Test.skip." else focusedOut)
                        else
                            let started = Elapsed.live ()
                            let result = execute project settings discovery leaf
                            slowest <- max slowest (Elapsed.live () - started)
                            stopped <- last result.Finding
                            result
            ]
            { Mode = discovery.Mode; Slowest = slowest; Reused = false; Executed = executed })
    finally
        session |> Option.iter (fun session -> (session :> IDisposable).Dispose())

let private passed (executed: Executed) =
    List.contains executed.Finding.Diagnostic.Code [ "V001"; "Q004" ] && executed.Snapshots.IsEmpty

/// The same without running a root that passed with exactly this code. One that compares files, or that is narrowed
/// to a part, always runs.
let private runOrReuse last project (prepared: TestAdapter.Prepared) (settings: Options) surroundings selection root =
    let isUsual = settings.Seed = defaults.Seed && settings.Count = defaults.Count && selection = None
    let basis = if isUsual then Some(prepared.Basis root) else None
    match basis |> Option.map prepared.Passed.TryGetValue with
    | Some(true, known) ->
        let reused finding = { Finding = finding; Generated = Some 0; Admitted = Some 0; Replayed = 0; Snapshots = [] }
        Ok { Mode = "all"; Slowest = known.Slowest; Reused = true; Executed = List.map reused known.Results }
    | _ ->
        let suite = runRoot last project prepared settings surroundings selection root
        match suite, basis with
        | Ok suite, Some basis when suite.Mode <> "only" && List.forall passed suite.Executed ->
            prepared.Passed[basis] <- { Results = suite.Executed |> List.map _.Finding; Slowest = suite.Slowest }
        | _ -> ()
        suite

/// All roots, several at a time, in their order. When one has a `Test.only`, only those with one count.
let private runRoots project prepared (settings: Options) surroundings selection (roots: TestAdapter.Root list) =
    let atOnce = OwnThreads.perProcessor (fun processors -> processors / 2)
    let never _ = false
    let suites =
        Array.ofList roots
        |> OwnThreads.map atOnce (runOrReuse never project prepared settings surroundings selection)
        |> List.ofArray
    let isFocused = suites |> List.exists (fun suite -> suite |> Result.exists (fun suite -> suite.Mode = "only"))
    let outside (executed: Executed) =
        let found = executed.Finding.Diagnostic
        if found.Code = "V006" then
            executed
        else
            {
                Finding = {
                    executed.Finding with
                        Diagnostic = { found with Code = "V006"; Found = focusedOut }
                        Basis = "upstream runner selection"
                        Seed = None
                        Arguments = None
                        Shrink = None
                        Diff = None
                }
                Generated = Some 0
                Admitted = Some 0
                Replayed = 0
                Snapshots = []
            }
    suites
    |> List.map (
        Result.map (fun suite ->
            if isFocused && suite.Mode <> "only" then
                { suite with Executed = List.map outside suite.Executed }
            else
                suite)
    )

let private combined counts =
    if counts |> List.exists Option.isNone then None else counts |> List.sumBy Option.get |> Some

let private unused (prepared: TestAdapter.Prepared) (selection: string option) = [
    if selection.IsNone then
        for root in prepared.Unused do
            "No exposed Test.Test value uses this, so it never runs. "
            + "Expose it as a Test, add it to a suite, or remove it."
            |> rootFinding root "V011"
]

/// Whether the selection names this root or something inside it.
let private isChosen selection (root: TestAdapter.Root) =
    match selection with
    | None -> true
    | Some selected -> selected = root.Id || selected.StartsWith(root.Id + "/", StringComparison.Ordinal)

let private campaign
    project
    (prepared: TestAdapter.Prepared)
    settings
    surroundings
    selection
    (sources: SourceFile list)
    =
    let roots = prepared.Roots |> List.filter (isChosen selection)
    let suites = Timing.step "running them" (fun () -> runRoots project prepared settings surroundings selection roots)
    let failures =
        suites
        |> List.choose (function
            | Error finding -> Some finding
            | Ok _ -> None)
    let suites = suites |> List.choose Result.toOption
    let executed = suites |> List.collect _.Executed
    let reused = suites |> List.sumBy (fun suite -> if suite.Reused then suite.Executed.Length else 0)
    let results = failures @ unused prepared selection @ (executed |> List.map _.Finding)
    let sourceHash =
        sources
        |> List.sortBy (fun source -> source.Path)
        |> List.map (fun source -> source.Path + "\000" + source.Text)
        |> String.concat "\000"
        |> hashText
    let configuration = roots |> List.sortBy _.Id |> List.map (fun root -> (prepared.Basis root).ToString "x32")
    let snapshots = executed |> List.collect _.Snapshots
    // Only a whole run in which every test got as far as its snapshots knows which files nothing uses.
    let complete =
        results |> List.forall (fun item -> List.contains item.Diagnostic.Code [ "V001"; "Q004"; "V007"; "V008" ])
    let abandoned =
        if selection.IsNone && complete then
            Snapshots.unused project (snapshots |> List.map _.Path |> Set.ofList)
            |> Host.run
            |> Result.defaultWith (string >> failwith)
        else
            []
    let next =
        results
        |> List.filter (fun result -> result.Diagnostic.Code <> "V001" && result.Diagnostic.Code <> "Q004")
        |> List.map (fun result -> "test --test " + result.Diagnostic.Id)
    let report = {
        empty settings selection with
            Results = results
            SourceFingerprint = Some sourceHash
            ConfigurationFingerprint = Some(hashText (String.concat "\000" configuration))
            Next = next
            Artifacts = abandoned
            Work = {
                Replayed = Some(executed |> List.sumBy _.Replayed)
                Generated = if failures.IsEmpty then combined (executed |> List.map _.Generated) else None
                Admitted = if failures.IsEmpty then combined (executed |> List.map _.Admitted) else None
                Rejected = None
                Reused = Some reused
            }
    }
    if results.IsEmpty then
        { report with RequestError = Some "No exposed Test.Test values matched under tests/." }, []
    else
        report, snapshots

let private runAll (adapter: TestAdapter.Adapter) project surroundings selection settings =
    if settings.Count < 1 || settings.Count > 100000 then
        invalid settings selection "--count must be between 1 and 100000.", []
    elif selection = Some "" then
        invalid settings selection "--test needs an exact root or leaf ID.", []
    else
        try
            let sources = Project.checks project |> Host.run |> Result.defaultWith (string >> failwith)
            match Timing.step "their program" (fun () -> adapter.Prepare sources) with
            | Error problems ->
                let results =
                    problems
                    |> List.map (fun diagnostic ->
                        let item =
                            finding
                                Kind.Unit
                                diagnostic.Id
                                diagnostic.Path
                                diagnostic.Range
                                diagnostic.Code
                                diagnostic.Found
                                "source checking"
                        { item with Diagnostic = diagnostic })
                { empty settings selection with Results = results }, []
            | Ok prepared -> campaign project prepared settings surroundings selection sources
        with error ->
            let problem =
                finding Kind.Unit "verification" project nowhere "V012" error.Message "verification infrastructure"
            { empty settings selection with Results = [ problem ] }, []

/// The same with an adapter that may know the project from before.
let runWith adapter project surroundings selection settings =
    runAll adapter project surroundings selection settings |> fst

let run catalog assemblies surroundings project selection settings =
    runWith (TestAdapter.Adapter(catalog, assemblies)) project surroundings selection settings

/// Runs the tests, then writes the snapshots that differ from their approved files. Gives the paths it wrote, and what
/// the run found apart from them. A test that did not pass has nothing to approve.
let approve catalog assemblies surroundings project selection =
    let report, snapshots = runAll (TestAdapter.Adapter(catalog, assemblies)) project surroundings selection defaults
    let written = snapshots |> List.filter (Snapshots.matches >> not)
    let saved = written |> Flow.forEach (Snapshots.approve project) |> Host.run |> Result.mapError string
    let others =
        report.Results
        |> List.filter (fun item -> not (List.contains item.Diagnostic.Code [ "V001"; "Q004"; "V007"; "V008" ]))
    saved
    |> Result.map (fun () ->
        written,
        (if report.RequestError.IsSome || not others.IsEmpty then Some { report with Results = others } else None))

/// How many milliseconds a test of a changed program may take, when the slowest took this many before the change. A
/// change can make an endless loop, and nobody needs to wait for one as long as for a test of their own.
let limitAfter (slowest: int64) = min (int64 defaults.Limits.EvaluationMilliseconds) (max 1000L (10L * slowest)) |> int

/// The tests as mutation testing uses them, or none when the project has no suite.
let forMutation
    project
    (adapter: TestAdapter.Adapter)
    (sources: SourceFile list)
    (surroundings: Surroundings)
    : MutationTesting.Tests option =
    let fails (item: Finding) = List.contains item.Diagnostic.Code [ "V002"; "V003"; "V004"; "V008" ]
    let found suite =
        match suite with
        | Ok suite -> suite.Executed |> List.map _.Finding
        | Error finding -> [ finding ]
    let ready (prepared: Result<TestAdapter.Prepared, Diagnostic list>) =
        match prepared with
        | Error _ -> None
        | Ok prepared when prepared.Roots.IsEmpty -> None
        | Ok prepared -> Some prepared
    ready (adapter.Prepare sources)
    |> Option.map (fun prepared ->
        let suites = runRoots project prepared defaults surroundings None prepared.Roots
        let findings = suites |> List.collect found
        let baseline = findings |> List.filter fails |> List.map _.Diagnostic.Id |> Set.ofList
        let slowest = suites |> List.map (Result.map _.Slowest >> Result.defaultValue 0L) |> List.fold max 0L
        let settings = { defaults with Limits = { defaults.Limits with EvaluationMilliseconds = limitAfter slowest } }
        {
            Holds = TestAdapter.isSuite
            Baseline = Set.toList baseline
            Failing =
                adapter.Try
                >> ready
                >> Option.bind (fun prepared ->
                    let isNew (item: Finding) = fails item && not (baseline.Contains item.Diagnostic.Id)
                    // Only the roots that the change can touch run, and none after the first failure.
                    prepared.Roots
                    |> Seq.collect (runOrReuse isNew project prepared settings surroundings None >> found)
                    |> Seq.tryFind isNew
                    |> Option.map _.Diagnostic.Id)
        })
