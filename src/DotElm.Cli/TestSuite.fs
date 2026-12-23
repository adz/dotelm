/// Discovery never executes user values in the host. Each root and each leaf gets a fresh bounded worker.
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
type private Discovery = {
    Root: TestAdapter.Root
    Image: byte array
    Session: TestWorker.Session
    Mode: string
    Leaves: Leaf list
}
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
    (prepared: TestAdapter.Prepared)
    (settings: Options)
    (surroundings: Surroundings)
    (root: TestAdapter.Root)
    =
    match TestAdapter.image prepared root with
    | Error problems -> Error(rootFinding root "V012" (String.concat "\n" problems))
    | Ok image ->
        let session = new TestWorker.Session(image, prepared.References, settings.Limits, surroundings)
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
                    Ok {
                        Root = root
                        Image = image
                        Session = session
                        Mode = value["mode"].GetValue<string>()
                        Leaves = leaves
                    }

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

/// Each result is worked out when it is asked for.
let private runLeaves project settings (selection: string option) (discoveries: Discovery list) =
    let focused = discoveries |> List.exists (fun suite -> suite.Mode = "only")
    seq {
        for discovery in discoveries do
            for leaf in discovery.Leaves do
                if selection.IsNone || selection = Some discovery.Root.Id || selection = Some leaf.Id then
                    if leaf.Skipped || not leaf.Selected || (focused && discovery.Mode <> "only") then
                        let reason =
                            if leaf.Skipped then "Explicitly skipped by Test.skip." else "Focused out by Test.only."
                        yield {
                            Finding =
                                finding
                                    (if leaf.Fuzz then Kind.Fuzz else Kind.Unit)
                                    leaf.Id
                                    discovery.Root.Path
                                    discovery.Root.Range
                                    "V006"
                                    reason
                                    "upstream runner selection"
                            Generated = Some 0
                            Admitted = Some 0
                            Replayed = 0
                            Snapshots = []
                        }
                    else
                        yield execute project settings discovery leaf
    }

let private combined counts =
    if counts |> List.exists Option.isNone then None else counts |> List.sumBy Option.get |> Some

let private unused (prepared: TestAdapter.Prepared) (selection: string option) = [
    if selection.IsNone then
        for root in prepared.Unused do
            "No exposed Test.Test value uses this, so it never runs. "
            + "Expose it as a Test, add it to a suite, or remove it."
            |> rootFinding root "V011"
]

/// Both in reverse order.
let private discoverAll prepared settings surroundings roots =
    roots
    |> List.map (discover prepared settings surroundings)
    |> List.fold
        (fun (good, bad) outcome ->
            match outcome with
            | Ok suite -> suite :: good, bad
            | Error finding -> good, finding :: bad)
        ([], [])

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
    let discoveries, failures =
        prepared.Roots |> List.filter (isChosen selection) |> discoverAll prepared settings surroundings
    let executed =
        try
            runLeaves project settings selection (List.rev discoveries) |> List.ofSeq
        finally
            for discovery in discoveries do
                (discovery.Session :> IDisposable).Dispose()
    let results = List.rev failures @ unused prepared selection @ (executed |> List.map _.Finding)
    let sourceHash =
        sources
        |> List.sortBy (fun source -> source.Path)
        |> List.map (fun source -> source.Path + "\000" + source.Text)
        |> String.concat "\000"
        |> hashText
    let configuration =
        discoveries |> List.sortBy (fun suite -> suite.Root.Id) |> List.map (fun suite -> hash suite.Image)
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
                Reused = Some 0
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
            match adapter.Prepare sources with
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

/// The tests as mutation testing uses them, or none when the project has no suite.
let forMutation
    project
    (adapter: TestAdapter.Adapter)
    (sources: SourceFile list)
    (surroundings: Surroundings)
    : MutationTesting.Tests option =
    let fails (item: Finding) = List.contains item.Diagnostic.Code [ "V002"; "V003"; "V004"; "V008" ]
    let ready (prepared: Result<TestAdapter.Prepared, Diagnostic list>) =
        match prepared with
        | Error _ -> None
        | Ok prepared when prepared.Roots.IsEmpty -> None
        | Ok prepared -> Some prepared
    let results settings (prepared: TestAdapter.Prepared) (use': Finding seq -> 'a) : 'a =
        let discoveries, failures = discoverAll prepared settings surroundings prepared.Roots
        try
            Seq.append failures (runLeaves project settings None (List.rev discoveries) |> Seq.map _.Finding) |> use'
        finally
            for discovery in discoveries do
                (discovery.Session :> IDisposable).Dispose()
    let failed (findings: Finding seq) = findings |> Seq.filter fails |> Seq.map _.Diagnostic.Id
    ready (adapter.Prepare sources)
    |> Option.map (fun prepared ->
        let slowest = ref 0L
        let baseline =
            results defaults prepared (fun findings ->
                use findings = findings.GetEnumerator()
                let timed = [
                    let mutable started = Elapsed.live ()
                    while findings.MoveNext() do
                        slowest.Value <- max slowest.Value (Elapsed.live () - started)
                        yield findings.Current
                        started <- Elapsed.live ()
                ]
                Set.ofSeq (failed timed))
        // A change can make an endless loop. Nobody needs to wait for one as long as for a test of their own.
        let limit = min (int64 defaults.Limits.EvaluationMilliseconds) (max 1000L (10L * slowest.Value)) |> int
        let settings = { defaults with Limits = { defaults.Limits with EvaluationMilliseconds = limit } }
        {
            Holds = TestAdapter.isSuite
            Baseline = Set.toList baseline
            Failing =
                adapter.Try
                >> ready
                >> Option.bind (fun prepared ->
                    results settings prepared (failed >> Seq.tryFind (baseline.Contains >> not)))
        })
