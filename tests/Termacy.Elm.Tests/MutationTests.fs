module Termacy.Elm.Tests.MutationTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate
open Termacy.Elm.Tests.GenerateTests
open Xunit

type private Project = { Name: string; Sources: SourceFile list }
type private Candidate = { Project: Project; File: SourceFile }
type Audit = { Tier: string; Property: string; Verdict: string; Trials: int; Failure: string option; Counterexample: string; Reproduced: bool option; Problem: string }

let private repository = Libraries.root
let private fixture = Path.Combine(__SOURCE_DIRECTORY__, "fixtures/mutation")
let private sourceFile path =
    let text = File.ReadAllText path
    let file = Libraries.moduleOf text
    { file with Path = path }

let private project folder =
    let files = Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories) |> Array.sort
    let sources = files |> Array.map (fun path ->
        let relative = Path.GetRelativePath(folder, path)
        let relative = if Path.GetDirectoryName relative = "" then (if List.contains (Path.GetFileNameWithoutExtension path) [ "Attacks"; "Properties" ] then "checks/" else "src/") + relative else relative
        { sourceFile path with Path = relative }) |> List.ofArray
    { Name = folder; Sources = sources }

let private containsClaims (file: SourceFile) =
    let path = "/" + file.Path.Replace('\\', '/')
    path.Contains("/checks/") || path.Contains("/tests/") ||
    [ "requires "; "ensures "; "invariant " ] |> List.exists file.Text.Contains

let private discover full =
    if not full then [ project (Path.Combine(fixture, "sample")) ]
    else
        let roots = [
            Path.Combine(repository, "examples")
            Path.Combine(repository, "tests/elm")
            "/home/adam/projects/scratch/termacy-corpus/cases"
        ]
        let folders = ResizeArray<string>()
        let rec visit folder =
            if Directory.Exists folder && Path.GetFileName folder <> "held" then
                if File.Exists(Path.Combine(folder, "elm.json")) || Directory.Exists(Path.Combine(folder, "src")) || Directory.Exists(Path.Combine(folder, "checks")) then folders.Add folder
                else
                    if Directory.GetFiles(folder, "*.elm").Length > 0 then folders.Add folder
                    for child in Directory.GetDirectories folder |> Array.sort do visit child
        for root in roots do visit root
        for folder in Directory.GetDirectories(Path.Combine(__SOURCE_DIRECTORY__, "fixtures")) |> Array.sort do
            if folder = fixture then for child in Directory.GetDirectories folder |> Array.sort do folders.Add child
            else folders.Add folder
        let coordination = "/home/adam/projects/scratch/termacy-coord"
        if Directory.Exists coordination then
            for folder in Directory.GetDirectories(coordination, "prove-attacks*") |> Array.sort do folders.Add folder
        folders |> Seq.distinct |> Seq.map project |> Seq.filter (fun project -> List.exists containsClaims project.Sources) |> List.ofSeq

let private prepare modules =
    let contracts = ChecksContracts.prepare modules
    let rules = ChecksRules.prepareWith contracts.Forced contracts.Premises contracts.Modules
    rules.Modules, contracts.Forced + rules.Forced

let private inputs (plan: ChecksInput.Plan) seed = seq {
    let edges = [| 0L; 1L; -1L; Int64.MinValue; Int64.MaxValue; 2L; -2L; 10L; -10L; 11L; -11L |]
    let random = Random seed
    for round in 0 .. 255 do yield ChecksInput.sample plan round random
    if plan.Sizes.Length > 0 then
        for variant in 0 .. plan.Sizes.Length - 1 do
            for edge in edges do
                let values = Array.create plan.Bits.Length edge
                values[0] <- int64 variant
                yield values
    for edge in edges do
        yield plan.Bits |> Array.map (fun bit -> if bit then 0L else edge)
        yield plan.Bits |> Array.map (fun bit -> if bit then 1L else edge)
    for slot in 0 .. plan.Bits.Length - 1 do
        for edge in (if plan.Bits[slot] then [| 0L; 1L |] else edges) do
            let values = Array.zeroCreate plan.Bits.Length
            values[slot] <- edge
            yield values
    let domains = plan.Bits |> Array.map (fun bit -> if bit then [| 0L; 1L |] else [| -2L; -1L; 0L; 1L; 2L |])
    let combinations = domains |> Array.fold (fun count domain -> min 20001L (count * int64 domain.Length)) 1L
    if combinations <= 20000L then
        for index in 0L .. combinations - 1L do
            let mutable remaining = index
            yield domains |> Array.map (fun domain -> let value = domain[int (remaining % int64 domain.Length)] in remaining <- remaining / int64 domain.Length; value)
}

let private counterexampleWords (plan: ChecksInput.Plan) text =
    let values = Array.zeroCreate plan.Bits.Length
    let rec encode (shape: ChecksInput.Shape) (syntax: Located<Expression>) =
        let many (shapes: ChecksInput.Shape list) expressions = shapes.Length = List.length expressions && List.forall2 encode shapes expressions
        let arguments name =
            match syntax.Value with
            | Reference reference when List.last reference.Value = name -> Some []
            | Application({ Value = Reference reference }, arguments) when List.last reference.Value = name -> Some arguments
            | _ -> None
        let attempt shape =
            let saved = Array.copy values
            if encode shape syntax then true
            else
                Array.blit saved 0 values 0 values.Length
                false
        match shape.Form, syntax.Value with
        | ChecksInput.Whole index, NumberLiteral(Integer number) when number >= bigint Int64.MinValue && number <= bigint Int64.MaxValue -> values[index] <- int64 number; true
        | ChecksInput.Whole index, Negation { Value = NumberLiteral(Integer number) } when -number >= bigint Int64.MinValue && -number <= bigint Int64.MaxValue -> values[index] <- int64 -number; true
        | ChecksInput.Bit index, Reference name when name.Value = [ "True" ] || name.Value = [ "False" ] -> values[index] <- (if name.Value = [ "True" ] then 1L else 0L); true
        | ChecksInput.Text index, StringLiteral text when List.contains text [ ""; "a"; "b" ] -> values[index] <- int64 (List.findIndex ((=) text) [ ""; "a"; "b" ]); true
        | ChecksInput.Unit, UnitExpression -> true
        | ChecksInput.Tuple shapes, TupleExpression expressions -> many shapes expressions
        | ChecksInput.Record shapes, RecordExpression fields -> shapes |> List.forall (fun (name, shape) -> fields |> List.tryFind (fun field -> field.Value.Name.Value = name) |> Option.exists (fun field -> encode shape field.Value.Expression))
        | ChecksInput.Nil, ListExpression [] -> true
        | ChecksInput.Cons(head, tail), ListExpression(first :: rest) -> encode head first && encode tail { syntax with Value = ListExpression rest }
        | ChecksInput.Case(constructor, _, shapes), _ -> arguments constructor.Name |> Option.exists (many shapes)
        | ChecksInput.Call(name, shapes), _ -> arguments name.Name |> Option.exists (many shapes)
        | ChecksInput.Select(index, whenFalse, whenTrue), _ ->
            if attempt whenFalse then values[index] <- 0L; true
            elif attempt whenTrue then values[index] <- 1L; true
            else false
        | ChecksInput.Pick(index, shapes), _ ->
            let choice = int values[index]
            choice >= 0 && choice < shapes.Length && encode shapes[choice] syntax
        | ChecksInput.Function(keys, whenTrue, whenFalse), Lambda(_, { Value = IfExpression({ Value = OperatorChain(_, [ _, key ]) }, yes, no) }) ->
            let keyExpressions = match key.Value with TupleExpression items -> items | _ -> [ key ]
            many keys keyExpressions && encode whenTrue yes && encode whenFalse no
        | _ -> false
    match Parser.parseModule ("module Replay exposing (..)\nvalue = replay " + text) with
    | Ok tree ->
        match tree.Declarations.Head.Value with
        | ValueDeclaration(_, { Value = Application(_, expressions) }) when List.length expressions = plan.Arguments.Length ->
            [ 0 .. max 0 (plan.Sizes.Length - 1) ] |> List.tryPick (fun variant ->
                Array.Clear values
                if plan.Sizes.Length > 0 then values[0] <- int64 variant
                if List.forall2 encode plan.Arguments expressions then Some(Array.copy values) else None)
        | _ -> None
    | Error _ -> None

let private audit modules (report: Checks.Report) seed tier =
    let prepared, _ = prepare modules
    let definitions = prepared |> Map.values |> Seq.collect Definitions.ofModule |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    let types = prepared |> Map.values |> Seq.collect _.Types |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    [
        for answer in report.Answers do
            if answer.Verdict <> Checks.Verdict.Unknown then
                let mutable trials = 0
                let mutable failure = None
                let mutable problem = ""
                let mutable reproduced = None
                match Map.tryFind answer.Property definitions with
                | None -> problem <- "no executable obligation"
                | Some definition ->
                    let arguments, _ = Arrows.split definition.Body.Type
                    match ChecksInput.makeSampledUsing types (fun () -> definitions) arguments 4 with
                    | Error reason -> problem <- reason
                    | Ok plan ->
                        let bridge = { Package = "app"; Name = [ "MutationReplay" ] }
                        let wrapper = Checks.wrapper bridge 0 prepared[definition.Name.Module] definition plan
                        let template = prepared[definition.Name.Module]
                        let adapter = { template with Id = bridge; Path = "mutation"; Conditions = []; Invariants = []; Types = []; Definitions = [ false, [ wrapper ] ]; Exports = Set.singleton wrapper.Name.Name }
                        match Emit.run "MutationReplay" Generated.library (Bootstrap.contents catalog.Value) (prepared.Add(bridge, adapter)) [ wrapper.Name ] None with
                        | Error errors -> problem <- String.concat "; " errors
                        | Ok image ->
                            use client = new ChecksReplay.Client(image, bridge.Name.Head, wrapper.Name.Name, 1000)
                            if answer.Verdict = Checks.Verdict.Refuted then
                                let words = if arguments.IsEmpty then Some [||] else answer.Counterexample |> Option.bind (counterexampleWords plan)
                                match words with
                                | None -> problem <- "counterexample encoding unavailable"
                                | Some words ->
                                    match client.Attempt words with
                                    | Ok result -> reproduced <- Some result.IsSome
                                    | Error reason -> problem <- reason
                            use iterator = (inputs plan seed |> Seq.distinct).GetEnumerator()
                            let mutable running = true
                            while running && iterator.MoveNext() do
                                trials <- trials + 1
                                match client.Attempt iterator.Current with
                                | Error reason -> problem <- reason; running <- false
                                | Ok(Some reason) ->
                                    failure <- None
                                    running <- false
                                | Ok None -> ()
                yield { Tier = tier; Property = String.concat "." (answer.Property.Module.Name @ [ answer.Property.Name ]); Verdict = string answer.Verdict; Trials = trials; Failure = failure; Counterexample = defaultArg answer.Counterexample ""; Reproduced = reproduced; Problem = problem }
    ]

let private lowerSources files =
    let snapshot, reply = Session.empty catalog.Value |> Session.update 1L (List.map Session.Replace files)
    if not reply.Diagnostics.IsEmpty then Error(Diagnostics.text reply.Diagnostics)
    else Ok(Session.modules snapshot |> Map.map (fun _ item -> Lower.run (Bootstrap.meanings catalog.Value) reply.Interfaces item))

[<Fact>]
let ``syntax mutations include claims and every required mutation kind`` () =
    let sample = project (Path.Combine(fixture, "sample"))
    let changes = sample.Sources |> List.collect (fun file -> Mutation.generate file.Text)
    for kind in [ "comparison"; "literal-bound"; "boolean-swap"; "drop-conjunct"; "add-conjunct"; "arithmetic-swap"; "arithmetic-bound"; "branch-swap"; "argument-swap"; "case-result"; "remove-guard"; "record-field"; "remove-error-check" ] do
        Assert.True(changes |> List.exists (fun change -> change.Kind = kind), "Missing mutation kind: " + kind)
    Assert.Contains(changes, fun change -> change.Source.Contains("ensures (result > 0)"))
    let inputs = changes |> List.mapi (fun index change -> index, change)
    let select () = Mutation.spread (fun _ -> "sample") 42 50 inputs |> List.map (fun (index, change) -> index, change.Source)
    Assert.Equal<(int * string) list>(select (), select ())

[<Fact>]
let ``recursive argument encodings share their constructor choice`` () =
    let modules = lower [ { source "Encoding" "module Encoding exposing (..)\ntype Tree = Empty | Node Tree Int Tree\nlaw : Tree -> Tree -> Bool\nlaw first second = first == second" with Path = "checks/Encoding.elm" } ]
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun definition -> definition.Name, definition) |> Map.ofSeq
    let kind = Type.Named({ Module = appModule "Encoding"; Name = "Tree" }, [])
    let plan = ChecksInput.makeSampled types [ kind; kind ] 3 |> Result.defaultWith failwith
    let example = "(Node Empty 0 Empty) (Node Empty (-1) (Node Empty 0 Empty))"
    let words = counterexampleWords plan example |> Option.defaultWith (fun () -> failwith "counterexample was not encoded")
    Assert.Equal(example, ChecksInput.show plan words)

[<Fact>]
let ``compiled audit detects a planted false proof and a false counterexample`` () =
    let modules = lower [ { source "Oracle" "module Oracle exposing (..)\nfalseLaw : Int -> Bool\nfalseLaw number = number > 0\ntrueLaw : Int -> Bool\ntrueLaw number = number == number" with Path = "checks/Oracle.elm" } ]
    let report = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run modules
    let answers =
        report.Answers |> List.map (fun answer ->
            if answer.Property.Name = "falseLaw" then { answer with Verdict = Checks.Verdict.Proved }
            else { answer with Verdict = Checks.Verdict.Refuted; Counterexample = Some "0" })
    let planted = { report with Answers = answers }
    let results = audit modules planted 217 "full"
    Assert.Contains(results, fun result -> result.Property = "Oracle.falseLaw" && result.Failure.IsSome)
    Assert.Contains(results, fun result -> result.Property = "Oracle.trueLaw" && result.Reproduced = Some false)

[<Fact>]
let ``seeded mutations never receive a false proof`` () =
    let full = Environment.GetEnvironmentVariable "TERMACY_MUTATION_FULL" = "1"
    let number name fallback = match Int32.TryParse(Environment.GetEnvironmentVariable name) with true, number -> number | _ -> fallback
    let seed = number "TERMACY_MUTATION_SEED" 217
    let maximum = min 2000 (max 1 (number "TERMACY_MUTATION_COUNT" (if full then 2000 else 50)))
    let output = defaultArg (Option.ofObj(Environment.GetEnvironmentVariable "TERMACY_MUTATION_OUTPUT")) (Path.Combine(Path.GetTempPath(), "termacy-mutation-results"))
    Directory.CreateDirectory output |> ignore
    use results = new StreamWriter(Path.Combine(output, "results.jsonl"))
    let projects = discover full
    File.WriteAllText(Path.Combine(output, "projects.json"), JsonSerializer.Serialize(projects |> List.map (fun project -> project.Name)))
    let candidates = [ for project in projects do for file in project.Sources do if containsClaims file then for change in Mutation.generate file.Text do yield { Project = project; File = file }, change ]
    let selected = Mutation.spread (fun candidate -> candidate.Project.Name) seed (if full then maximum else candidates.Length) candidates
    let mutable valid = 0
    let bugs = ResizeArray<string>()
    let baselines = Collections.Generic.Dictionary<string, Set<string>>()
    let baseline (project: Project) =
        match baselines.TryGetValue project.Name with
        | true, failures -> failures
        | _ ->
            let failures =
                match lowerSources project.Sources with
                | Error _ -> Set.empty
                | Ok modules ->
                    Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run(modules).Answers
                    |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refuted)
                    |> List.map (fun answer -> String.concat "." (answer.Property.Module.Name @ [ answer.Property.Name ]))
                    |> Set.ofList
            baselines[project.Name] <- failures
            failures
    let only = Environment.GetEnvironmentVariable "TERMACY_MUTATION_INDICES"
    for index, (candidate, change) in selected |> List.indexed |> List.filter (fun (index, _) -> String.IsNullOrEmpty only || only.Split(',') |> Array.contains (string index)) do
      if full || valid < maximum then
        let watch = Stopwatch.StartNew()
        let files = candidate.Project.Sources |> List.map (fun file -> if file.Path = candidate.File.Path then { file with Text = change.Source } else file)
        let mutable outcome = "INVALID"
        let mutable detail = ""
        let mutable audits = []
        let mutable unknowns = []
        let mutable priorFailures = Set.empty
        File.WriteAllText(Path.Combine(output, $"mutant-{index:D4}.elm"), change.Source)
        match lowerSources files with
        | Error reason -> detail <- reason
        | Ok modules ->
            valid <- valid + 1
            priorFailures <- baseline candidate.Project
            let checker = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)
            let quick = checker.Run(modules, quick = true)
            let complete = checker.Run(modules, quick = false)
            let quickAudit = audit modules quick (seed + index) "quick"
            let fullAudit = audit modules complete (seed + index) "full"
            audits <- quickAudit @ fullAudit
            unknowns <- complete.Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Unknown) |> List.map _.Diagnostic.Found
            let falseProofs = audits |> List.filter (fun result -> result.Verdict = "Proved" && result.Failure.IsSome)
            let falseFailures = audits |> List.filter (fun result -> result.Reproduced = Some false)
            if not falseProofs.IsEmpty || not falseFailures.IsEmpty then
                outcome <- if falseProofs.IsEmpty then "FALSE-COUNTEREXAMPLE" else "SURVIVED-PROVED"
                let sourcePath = Path.Combine(output, $"soundness-{index}.elm")
                File.WriteAllText(sourcePath, change.Source)
                bugs.Add sourcePath
                // Persist the source before any regression or fix is attempted.
            elif audits |> List.exists (fun result -> result.Problem <> "" || (result.Verdict = "Refuted" && result.Reproduced.IsNone)) then outcome <- "UNVALIDATED"
            elif audits |> List.exists (fun result -> result.Verdict = "Refuted" && result.Reproduced = Some true && not (priorFailures.Contains result.Property)) then outcome <- "KILLED"
            elif audits |> List.exists (fun result -> result.Verdict = "Refuted") then outcome <- "BASELINE-FAILS"
            elif complete.Answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Unknown) then outcome <- "SURVIVED-UNKNOWN"
            elif audits.IsEmpty then outcome <- "NO-OBLIGATIONS"
            else outcome <- "POSSIBLY-EQUIVALENT"
        results.WriteLine(JsonSerializer.Serialize {| index = index; project = candidate.Project.Name; file = candidate.File.Path; line = change.Line; column = change.Column; kind = change.Kind; before = change.Before; after = change.After; outcome = outcome; milliseconds = watch.ElapsedMilliseconds; detail = detail; audits = audits; unknowns = unknowns; baselineFailures = priorFailures |})
        results.Flush()
    Assert.True(valid > 0, "No valid mutants ran")
    if not full then Assert.Equal(maximum, valid)
    Assert.True(bugs.Count = 0, "False proofs or counterexamples: " + String.concat ", " bugs)
