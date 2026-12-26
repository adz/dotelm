/// Properties are ordinary exposed Bool definitions under checks/ or tests/.
module DotElm.Compiler.Checks

open DotElm.Programs
open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Runtime.Loader
open System.Threading
open DotElm
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Compiler.ChecksInput
open DotElm.Compiler.ChecksOutcome

[<RequireQualifiedAccess>]
type Verdict =
    | Proved
    | Refuted
    | Unknown

    override this.ToString() =
        match this with
        | Proved -> "Proved"
        | Refuted -> "Refuted"
        | Unknown -> "Unknown"

    /// As it stands in a sentence.
    member this.Word = this.ToString().ToLowerInvariant()

type Answer = {
    Property: GlobalName
    Verdict: Verdict
    Counterexample: string option
    Diagnostic: Diagnostic
    Samples: int
    /// The samples that met what the rule requires. Others say nothing about it.
    Met: int
    Bound: int option
    Reason: Reason option
    /// Proved checks the proof used as lemmas: it stands only while each of them is proved.
    Lemmas: GlobalName list
    /// Whether the proof made sure itself of each promise that it uses, so that no other answer can take it back.
    StandsAlone: bool
}

type Report = { Answers: Answer list; Replayed: int; Reused: int; Notice: string option }

type private Trial =
    | Passed
    | Discarded
    | Failed of string
    | Unavailable of string
type private Slot = {
    Owner: Module
    Definition: Definition
    Plan: Plan
    Reached: Set<GlobalName>
    mutable Samples: int
    mutable Accepted: int
    mutable Result: Answer option
    mutable NeedsZ3: bool
    Attempt: int64 array -> Trial
    /// Runs cases in order until one fails or their time is over. That is much faster than one after the other where
    /// another process runs them.
    AttemptMany: int64 array array -> Result<ChecksReplay.Batch, string>
    /// How long another process has worked for its attempts.
    Worked: unit -> TimeSpan
    /// Ends the process that it has for itself, if any. Another attempt starts a new one.
    Stop: unit -> unit
    mutable Random: Axial.IRandom
}

let private withNotices (modules: Map<ModuleId, Module>) (report: Report) =
    let notices = Conditions.notices (modules.Values |> Seq.map (fun owner -> owner.Path, owner.SourceText))
    let notices = (report.Notice |> Option.toList) @ notices
    { report with Notice = if notices.IsEmpty then None else Some(String.concat "\n" notices) }

let private arrows = Arrows.split
let private selected (item: Module) =
    item.Path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")
let private supported = ChecksPrimitives.views

exception private Unsupported of Module * Site * Reason

let private native = lazy (Library.load [ typeof<DotElm.Core.Order>.Assembly ])

// These bounds keep proof search from monopolizing an interactive request or a replay worker.
module private Limits =
    let coreNesting = 128
    let expandedExpressions = 200000
    let shrinkTrials = 1024
    let quickMilliseconds = 850L
    let quickSolverMilliseconds = 150
    let fullSolverMilliseconds = ChecksZ3.fullMilliseconds
    let quickPropertyWork = 200
    let quickInputWords = 8
    let quickCompilationWork = 15000
    let compilationWorkPerWord = 8
    let quickSampleBatch = 8
    let quickDiagramNodes = 6000
    let minimumDiagramShare = 100
    let minimumSolverMilliseconds = 50L
    let fullDiagramNodes = 30000
    let fullScalarSamples = 64
    let fullRecursiveSamples = 4096
    let sampleBatch = 256
    let samplesPerShape = 74
    let fullSamplingMilliseconds = 2000L
    let quickReplayMilliseconds = 200
    let fullReplayMilliseconds = 1000
    let quickListElements = 1
    let fullListElements = 3
    // Recursive definitions are cut off here; isolated sampling enforces their runtime bound.
    let recursiveCallWork = 4

type private Work = { Compilation: int; Evaluation: int }

type private ProofInputs = {
    Modules: Map<ModuleId, Module>
    Definitions: Map<GlobalName, Definition>
    Types: Map<GlobalName, TypeDefinition>
    Rules: Map<Type, Expr list>
    Trusted: Set<string>
    Runnable: Set<string>
    Reviewed: Set<string>
    Opaque: Set<GlobalName>
}

let private dependencies inputs (root: Definition) (alreadyReached: Set<GlobalName>) =
    let reached = HashSet<GlobalName>()
    let active = HashSet<GlobalName>()
    let costs = Dictionary<GlobalName, Work>()
    let expressions count = { Compilation = count; Evaluation = count }
    let isOpaque =
        function
        | Type.Named(name, _) -> inputs.Opaque.Contains name
        | _ -> false
    let rec visitDefinition depth name =
        match costs.TryGetValue name with
        | _ when alreadyReached.Contains name -> expressions 0
        | _ when active.Contains name -> expressions Limits.recursiveCallWork
        // Code is compiled once, but calling a shared function still evaluates its body again.
        | true, cost -> { cost with Compilation = 1 }
        | _ ->
            active.Add name |> ignore
            reached.Add name |> ignore
            let cost = visitExpression inputs.Modules[name.Module] depth inputs.Definitions[name].Body
            costs[name] <- cost
            active.Remove name |> ignore
            cost
    and visitExpression owner depth (item: Expr) =
        if depth > Limits.coreNesting then
            raise (
                Unsupported(
                    owner,
                    item.Site,
                    Reason.Unsupported "core nesting exceeds the checker's 128-level work bound"
                )
            )
        let childrenWork children =
            (expressions 1, children)
            ||> List.fold (fun cost child ->
                let more = visitExpression owner (depth + 1) child
                let cost = {
                    Compilation = cost.Compilation + more.Compilation
                    Evaluation = cost.Evaluation + more.Evaluation
                }
                if cost.Evaluation > Limits.expandedExpressions then
                    raise (
                        Unsupported(
                            owner,
                            child.Site,
                            Reason.Unsupported "expanded computation exceeds the 200000-expression sampling bound"
                        )
                    )
                cost)
        match item.Form with
        | Core.Form.Global(name, _) -> visitDefinition (depth + 1) name
        | Core.Form.External(view, _) when
            not (inputs.Trusted.Contains view || inputs.Runnable.Contains view)
            && not (inputs.Reviewed.Contains view && isOpaque (snd (Arrows.split item.Type)))
            ->
            raise (
                Unsupported(owner, item.Site, Reason.Unsupported $"a check does not run the foreign function {view}")
            )
        | _ -> childrenWork (Exprs.children item.Form)
    let cost = visitDefinition 0 root.Name
    Set.ofSeq reached, cost

let private diagnostic (owner: Module) site (name: string) (verdict: Verdict) (reason: string) =
    let code, hint =
        match verdict with
        | Verdict.Proved -> "Q001", "Keep this property when changing its dependencies."
        | Verdict.Refuted ->
            "Q002", "Correct the function or guard its inputs; keep this counterexample as a regression test."
        | Verdict.Unknown ->
            "Q003", "Simplify the property, add bounds, or check the unsupported dependency separately."
    {
        Id = $"{owner.Path}:{site}:{code}:{name}"
        Code = code
        Path = owner.Path
        Range = owner.Sites[site]
        Expected = $"{name} returns True without a fault for all its arguments"
        Found = $"{verdict.Word}: {reason}"
        Hint = hint
        Related = []
    }

let private answer owner (definition: Definition) verdict counterexample reason = {
    Property = definition.Name
    Verdict = verdict
    Counterexample = counterexample
    Samples = 0
    Met = 0
    Bound = None
    Reason = None
    Lemmas = []
    StandsAlone = false
    Diagnostic = diagnostic owner definition.Body.Site definition.Name.Name verdict reason
}

let private standingAlone owner definition basis = {
    answer owner definition Verdict.Proved None basis with
        StandsAlone = true
}

let private incompleteAnswer owner definition reason = {
    answer owner definition Verdict.Unknown None (Reason.text reason) with
        Reason = Some reason
}

let private bounded owner definition =
    let result =
        answer
            owner
            definition
            Verdict.Unknown
            None
            "proved up to 3 list elements (bounded); not a proof for arbitrary lists"
    {
        result with
            Bound = Some Limits.fullListElements
            Diagnostic = { result.Diagnostic with Code = "Q004"; Id = result.Diagnostic.Id.Replace(":Q003:", ":Q004:") }
    }

/// Where the condition is written that a rule is about, and its words. Every condition is looked at once, when the
/// modules are given, because there can be thousands of rules.
let private conditions (modules: Map<ModuleId, Module>) : GlobalName -> (string * SourceRange * string) option =
    let postconditions, invariants = Dictionary<GlobalName, _>(), Dictionary<string, _>()
    for index, owner in modules.Values |> Seq.indexed do
        for condition in owner.Conditions do
            if condition.Kind = Ensures && condition.Function.Module = owner.Id then
                let name = condition.Function.Name + "/ensures" + string condition.Number
                postconditions.TryAdd(
                    { condition.Function with Name = name },
                    (owner.Path, condition.Range, condition.Text)
                )
                |> ignore
        for place, invariant in List.indexed owner.Invariants do
            let name = invariant.Definition.Name
            let qualified = String.concat "." (name.Module.Name @ [ name.Name ])
            let found = owner.Path, owner.Sites[invariant.Definition.Body.Site], invariant.Text
            for label in [ name.Name; qualified; name.Module.Package + "::" + qualified ] do
                invariants.TryAdd(label, ((index, place), found)) |> ignore
    // An invariant is named after any of the slashes, since the name of a package has one too.
    let invariant (name: string) =
        [
            for place in 0 .. name.Length - 1 do
                if name[place] = '/' then name.Substring(place + 1)
        ]
        |> List.choose (fun label ->
            match invariants.TryGetValue label with
            | true, found -> Some found
            | _ -> None)
        |> function
            | [] -> None
            | found -> found |> List.minBy fst |> snd |> Some
    fun property ->
        match postconditions.TryGetValue property with
        | true, found -> Some found
        | _ -> invariant property.Name

let private quoteCondition (modules: Map<ModuleId, Module>) : Answer -> Answer =
    let conditionOf = conditions modules
    fun answer ->
        match conditionOf answer.Property with
        | Some(path, range, text) ->
            let quote = "; condition: `" + text + "`"
            {
                answer with
                    Diagnostic = {
                        answer.Diagnostic with
                            Path = path
                            Range = range
                            Found =
                                if answer.Diagnostic.Found.EndsWith(quote, StringComparison.Ordinal) then
                                    answer.Diagnostic.Found
                                else
                                    answer.Diagnostic.Found + quote
                    }
            }
        | None -> answer

/// The words an answer can carry. Q001 and Q002 keep their meaning; each other
/// outcome has its own code so a caller never reads a reason to tell them apart.
let private finish (result: Answer) =
    let code, word, hint =
        match result.Verdict with
        | Verdict.Proved -> "Q001", "proved", "Keep this property when changing its dependencies."
        | Verdict.Refuted ->
            "Q002", "fails", "Correct the function or guard its inputs; keep this counterexample as a regression test."
        | Verdict.Unknown ->
            match result.Reason with
            | Some reason when Reason.isBug reason ->
                "Q003", "unknown", "Report the prover bug; the sampled cases are not a proof."
            | Some reason when Reason.isDeferred reason ->
                "Q005", "still checking", "Run a full check to settle this property."
            | _ when result.Met = 0 ->
                "Q006", "not checked", "No case was tried that it is about, so also write a test of what it says."
            | _ ->
                "Q004",
                "tested, not proved",
                "The rule is useful as it is. Only a release asks for a proof, or for an approved exception."
    // What another rule lacks may have taken the place of it, but that no case counted is what matters.
    let isUnmet =
        code = "Q006" && result.Samples > 0 && not (result.Diagnostic.Found.Contains "none met the assumptions")
    let reason =
        match result.Diagnostic.Found.IndexOf ": " with
        | _ when isUnmet -> $"none of the {result.Samples} cases that were tried met the assumptions"
        | -1 -> result.Diagnostic.Found
        | colon -> result.Diagnostic.Found.Substring(colon + 2)
    // A specific hint (for example from a rule or contract problem) outranks the word's default.
    let hint =
        if
            result.Verdict = Verdict.Unknown
            && not isUnmet
            && result.Diagnostic.Hint
               <> "Simplify the property, add bounds, or check the unsupported dependency separately."
        then
            result.Diagnostic.Hint
        else
            hint
    let replace (code: string) (id: string) =
        id
            .Replace(":Q003:", ":" + code + ":")
            .Replace(":Q004:", ":" + code + ":")
            .Replace(":Q005:", ":" + code + ":")
            .Replace(":Q006:", ":" + code + ":")
    {
        result with
            Diagnostic = {
                result.Diagnostic with
                    Code = code
                    Id = replace code result.Diagnostic.Id
                    Hint = hint
                    Found = $"{word}: {reason}"
            }
    }

let private coverage (plan: Plan) samples accepted =
    let assumptions = if accepted = 0 then "none met the assumptions" else $"{accepted} met assumptions"
    let size =
        if plan.Sizes.Length = 0 then
            ""
        else
            $"; size reached {plan.Sizes |> Array.take (min samples plan.Sizes.Length) |> Array.fold max 0}"
    $"; {samples} generated cases ran; {assumptions}{size}"

let internal confirm (attempt: int64 array -> string option) owner definition plan values =
    match attempt values with
    | Some failure ->
        let example = show plan values
        let reason = if example = "" then failure else $"{failure}; arguments {example}"
        answer owner definition Verdict.Refuted (if example = "" then None else Some example) reason
    | None ->
        incompleteAnswer owner definition (Reason.ProverBug "the counterexample did not reproduce in compiled code")

let private confirmTrial attempt owner definition plan values =
    match attempt values with
    | Unavailable reason -> answer owner definition Verdict.Unknown None reason
    | Failed text -> confirm (fun _ -> Some text) owner definition plan values
    | Passed
    | Discarded -> confirm (fun _ -> None) owner definition plan values

/// A function of the numbers of a case that runs one rule on it.
let internal wrapper (readers: ChecksReading.Readers) bridge index (definition: Definition) (plan: Plan) =
    let expr kind form : Expr = { Type = kind; Site = index; Form = form }
    let parameter = { Local = 0; Name = "inputs"; Type = listType }
    let input = { Type = listType; Site = 0; Form = Core.Form.Local(0, []) }
    let body =
        readers.Arguments plan input (fun arguments ->
            let rule = expr definition.Body.Type (Core.Form.Global(definition.Name, []))
            expr boolType (Core.Form.Apply(rule, arguments)))
    {
        Name = { Module = bridge; Name = $"check{index}" }
        Quantified = []
        Body = expr (Type.Function(listType, boolType)) (Core.Form.Lambda([ parameter ], body))
    }

/// Whether a case meets what its rule assumes.
let internal eligibility (readers: ChecksReading.Readers) (adapter: Definition) plan premise rules =
    let expr kind form : Expr = { adapter.Body with Type = kind; Form = form }
    let parameter = { Local = 0; Name = "inputs"; Type = listType }
    let input = expr listType (Core.Form.Local(parameter.Local, []))
    let truth value = expr boolType (Core.Form.Constant(Constant.Bool value))
    let condition =
        readers.Arguments plan input (fun arguments ->
            let assumed = premise |> Option.map (fun premise -> expr boolType (Core.Form.Apply(premise, arguments)))
            let results = [
                for shape, rules in ChecksInput.functionRuleOutputs rules plan do
                    for rule in rules do
                        expr boolType (Core.Form.Apply(rule, [ ChecksInput.decode input shape ]))
            ]
            let both condition rest = expr boolType (Core.Form.If(condition, rest, truth false))
            List.foldBack both (Option.toList assumed @ results) (truth true))
    {
        adapter with
            Name = { adapter.Name with Name = adapter.Name.Name + "_eligible" }
            Body = { adapter.Body with Form = Core.Form.Lambda([ parameter ], condition) }
    }

let private inputs (values: int64 array) =
    let mutable items = ElmList<int64>.Empty
    for value in Array.rev values do
        items <- ElmList<int64>(value, items)
    items

let private faultText (fault: ElmFault) =
    let struct (line, column) = fault.Start
    $"{fault.Code}: {fault.Found} at {fault.Place}:{line}:{column}"

let private replayImage (image: byte array) home name values =
    let context = new AssemblyLoadContext("check-replay", true)
    use unload =
        { new IDisposable with
            member _.Dispose() = context.Unload()
        }
    use stream = new MemoryStream(image)
    let assembly = context.LoadFromStream stream
    let program = assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage
    let run = assembly.GetType(home).GetMethod(name).CreateDelegate<Func<ElmList<int64>, bool>>()
    let guard = assembly.GetType(home).GetMethod(name + "_eligible")
    let guard = if isNull guard then None else Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())
    try
        program.Start()
        let values = inputs values
        let admissible =
            try
                guard |> Option.forall (fun g -> g.Invoke values)
            with :? ElmFault ->
                false
        match admissible with
        | false -> Some ChecksReplay.discarded
        | true when run.Invoke values -> None
        | true -> Some "returned False in compiled code"
    with :? ElmFault as fault ->
        Some(faultText fault)

/// Every accepted shrink still fails in compiled code; the final replay is independent of that search.
let private shrink (plan: Plan) (attempt: int64 array -> string option) (original: int64 array) expired =
    let values = Array.copy original
    let mutable changed = true
    let mutable trials = 0
    while changed && trials < Limits.shrinkTrials && not (expired ()) do
        changed <- false
        for index in 0 .. values.Length - 1 do
            let before = values[index]
            let candidates =
                if index = 0 && plan.Sizes.Length > 0 then
                    [ 0L .. before - 1L ]
                elif plan.Bits[index] then
                    [ 0L ]
                else
                    let rec halves value = if value = 0L then [] else value :: halves (value / 2L)
                    0L :: 1L :: -1L :: (halves (before / 2L) |> List.rev)
            let mutable smaller = false
            for candidate in candidates do
                // Each accepted step decreases shape rank or magnitude; retry shapes after payloads change.
                if
                    not smaller
                    && trials < Limits.shrinkTrials
                    && not (expired ())
                    && abs (bigint candidate) < abs (bigint before)
                then
                    trials <- trials + 1
                    values[index] <- candidate
                    if (attempt values).IsSome then
                        smaller <- true
                        changed <- true
                    else
                        values[index] <- before
    values

type private PropertyPreparation = {
    Inputs: ProofInputs
    Quick: bool
    Clock: Elapsed.Elapsed
    Expired: unit -> bool
    Producers: Lazy<Map<GlobalName, Definition>>
    Assumptions: Map<GlobalName, Expr>
    Witnesses: Set<GlobalName>
}

type private PreparedProperty = { Plan: Plan; Reached: Set<GlobalName>; Work: Work; CompilationCharge: int }

let private selectedProperties modules (forced: Set<GlobalName>) = seq {
    for KeyValue(_, owner) in modules do
        if selected owner || forced |> Set.exists (fun name -> name.Module = owner.Id) then
            for definition in Definitions.ofModule owner do
                let arguments, result = arrows definition.Body.Type
                if
                    (selected owner || forced.Contains definition.Name)
                    && owner.Exports.Contains definition.Name.Name
                    && result = boolType
                then
                    yield owner, definition, arguments
}

let private sampledPlan preparation (definition: Definition) arguments =
    let generators () =
        if preparation.Quick then
            preparation.Producers.Value
            |> Map.filter (fun _ definition ->
                match definition.Body.Type with
                | Type.Function _ -> false
                | _ -> true)
        else
            preparation.Producers.Value
    let size = if preparation.Quick then Limits.quickListElements else Limits.fullListElements
    match makeSampledWithin preparation.Inputs.Types generators arguments size with
    | Ok plan -> plan
    | Error reason ->
        raise (
            Unsupported(
                preparation.Inputs.Modules[definition.Name.Module],
                definition.Body.Site,
                Reason.Unsupported reason
            )
        )

let private includeGeneratedDependencies preparation (definition: Definition) plan reachedWork =
    let extra =
        match Map.tryFind definition.Name preparation.Assumptions with
        | Some { Form = Core.Form.Global(name, _) } -> Set.add name (globals plan)
        | _ -> globals plan
    let extra =
        extra
        + (ChecksInput.functionRuleOutputs preparation.Inputs.Rules plan
           |> List.collect snd
           |> List.map ChecksContracts.references
           |> Set.unionMany)
    (reachedWork, extra)
    ||> Set.fold (fun (reached, cost) name ->
        let more, expense = dependencies preparation.Inputs preparation.Inputs.Definitions[name] reached
        Set.union reached more,
        { Compilation = cost.Compilation + expense.Compilation; Evaluation = cost.Evaluation + expense.Evaluation })

let private prepareProperty preparation pendingCost (definition: Definition) arguments =
    let owner = preparation.Inputs.Modules[definition.Name.Module]
    if preparation.Expired() then raise (Unsupported(owner, definition.Body.Site, Reason.QuickTimeBudget))
    let reachedWork = dependencies preparation.Inputs definition Set.empty
    if not definition.Quantified.IsEmpty then
        raise (
            Unsupported(
                owner,
                definition.Body.Site,
                Reason.Unsupported(
                    "checking every possible argument type of this polymorphic function is not supported; "
                    + "give the function a concrete annotation to check one type"
                )
            )
        )
    let plan = sampledPlan preparation definition arguments
    let reached, cost = includeGeneratedDependencies preparation definition plan reachedWork
    let charge = cost.Compilation + plan.Bits.Length * Limits.compilationWorkPerWord
    // A consistency witness needs one successful case; closed propositions can use diagrams without sampling.
    if
        preparation.Quick
        && (cost.Compilation > Limits.quickPropertyWork
            || (plan.Bits.Length > 0
                && not (preparation.Witnesses.Contains definition.Name)
                && cost.Evaluation > Limits.quickPropertyWork)
            || plan.Bits.Length > Limits.quickInputWords
            || pendingCost + charge > Limits.quickCompilationWork)
    then
        raise (Unsupported(owner, definition.Body.Site, Reason.QuickCompilationBudget))
    { Plan = plan; Reached = reached; Work = cost; CompilationCharge = charge }

type private ProofRequest = {
    Inputs: ProofInputs
    Solver: ChecksZ3.Z3
    Clock: Elapsed.Elapsed
    Started: int64
    Expired: unit -> bool
    Replayed: unit -> unit
    Ready: unit -> unit
}

type private ProofAttempt =
    | Established of string
    | Candidate of int64 array
    | Limited of GlobalName * Site * Reason
    | NeedsSolver

let private functionBasis plan =
    if ChecksInput.functionResults plan |> List.isEmpty then
        ""
    else
        "; passed functions are arbitrary total extensional functions"

let private translationContext clock (inputs: ProofInputs) : ChecksTranslate.Context = {
    Definitions = inputs.Definitions
    Types = inputs.Types
    Trusted = inputs.Trusted
    Reviewed = inputs.Reviewed
    Opaque = inputs.Opaque
    Contracts = Map.empty
    InputRules = inputs.Rules
    Facts = Set.empty
    Walks = Map.empty
    IsStep = false
    Lemmas = Map.empty
    Clock = clock
}

let private solverFor path patience quick : ChecksZ3.Z3 = {
    Path = path
    Timeout = if quick then Limits.quickSolverMilliseconds else Limits.fullSolverMilliseconds
    Patience = patience
}

let private solveDiagram request maximum (slot: Slot) =
    let context = { translationContext request.Clock request.Inputs with InputRules = Map.empty }
    match ChecksSymbolic.solve context maximum slot.Definition slot.Plan request.Expired with
    | ChecksOutcome.Valid ->
        Established
            "all signed 64-bit inputs and all constructors; reduced Boolean diagrams include every overflow path"
    | ChecksOutcome.Counterexample values -> Candidate values
    | ChecksOutcome.Incomplete(_, _, Reason.DiagramBudget _)
    | ChecksOutcome.Incomplete(_, _, Reason.NeedsExtensionalModel) -> NeedsSolver
    | ChecksOutcome.Incomplete(name, site, reason) -> Limited(name, site, reason)

let private solveZ3 request (configuration: ChecksZ3.Z3) (slot: Slot) =
    let context = translationContext request.Clock request.Inputs
    let quick = configuration.Timeout < Limits.fullSolverMilliseconds
    match ChecksZ3.solve context configuration slot.Definition slot.Plan with
    | ChecksOutcome.Valid ->
        Established(
            "all signed 64-bit inputs and all constructors; z3 checked bit-vector overflow" + functionBasis slot.Plan
        )
    | ChecksOutcome.Counterexample values -> Candidate values
    | ChecksOutcome.Incomplete(name, site, reason) -> Limited(name, site, Reason.inTier quick reason)

let private shrinkFailure expired (slot: Slot) values =
    let failure values =
        match slot.Attempt values with
        | Failed text -> Some text
        | Passed
        | Discarded
        | Unavailable _ -> None
    shrink slot.Plan failure values expired

let private confirmQuickSample expired (slot: Slot) values =
    let smaller = if expired () then values else shrinkFailure expired slot values
    confirmTrial slot.Attempt slot.Owner slot.Definition slot.Plan smaller

let private confirmFullSample expired (slot: Slot) values =
    let smaller = shrinkFailure expired slot values
    confirmTrial slot.Attempt slot.Owner slot.Definition slot.Plan smaller

let private countReplay request result =
    if result.Verdict = Verdict.Refuted then request.Replayed()
    result

/// A function that a definition reaches and that a proof takes as giving any value. A counterexample can then rest on a
/// value that the function never gives, which is no fault of the prover.
let private anyResultIn inputs (root: Definition) =
    let seen = HashSet<GlobalName>()
    let rec find (item: Expr) =
        match item.Form with
        | Core.Form.External(view, _) when
            Map.tryFind view ChecksPrimitives.byView = Some ChecksPrimitives.Operation.AnyResult
            ->
            Some view
        | Core.Form.Global(name, _) when seen.Add name ->
            Map.tryFind name inputs.Definitions |> Option.bind (fun definition -> find definition.Body)
        | _ -> List.tryPick find (Exprs.children item.Form)
    find root.Body

let private interpretProof request confirm (slot: Slot) =
    function
    | Established reason when not slot.Plan.Bounded -> answer slot.Owner slot.Definition Verdict.Proved None reason
    | Established _ -> bounded slot.Owner slot.Definition
    | Candidate values ->
        match slot.Attempt values with
        | Failed _ -> confirm slot values |> countReplay request
        | Unavailable reason -> answer slot.Owner slot.Definition Verdict.Unknown None reason
        | Passed
        | Discarded ->
            let reason =
                match anyResultIn request.Inputs slot.Definition with
                | Some view ->
                    let name = view.Substring(view.IndexOf("Kernel.", StringComparison.Ordinal) + 7)
                    Reason.Unsupported
                        $"it does not hold for every value {name} could give, and a proof does not know which one it is"
                | None -> Reason.ProverBug "symbolic counterexample did not reproduce in compiled code"
            incompleteAnswer slot.Owner slot.Definition reason
    | Limited(name, site, reason) ->
        let owner = Map.tryFind name.Module request.Inputs.Modules |> Option.defaultValue slot.Owner
        {
            incompleteAnswer slot.Owner slot.Definition reason with
                Diagnostic = diagnostic owner site slot.Definition.Name.Name Verdict.Unknown (Reason.text reason)
        }
    | NeedsSolver -> invalidOp "A deferred diagram must be handed to the solver before interpreting its answer."

let private withCoverage (slot: Slot) result =
    let found = result.Diagnostic.Found + coverage slot.Plan slot.Samples slot.Accepted
    { result with Samples = slot.Samples; Met = slot.Accepted; Diagnostic = { result.Diagnostic with Found = found } }

let private sampleQuick request (slot: Slot) round =
    slot.Samples <- slot.Samples + 1
    let values = ChecksInput.sample slot.Plan round slot.Random
    match slot.Attempt values with
    | Failed _ ->
        slot.Accepted <- slot.Accepted + 1
        slot.Result <- Some(confirmQuickSample request.Expired slot values |> countReplay request)
    | Unavailable reason -> slot.Result <- Some(answer slot.Owner slot.Definition Verdict.Unknown None reason)
    | Passed -> slot.Accepted <- slot.Accepted + 1
    | Discarded -> ()

let private quickDiagram request (slots: Slot array) (slot: Slot) =
    let remaining = slots |> Array.filter (fun slot -> slot.Result.IsNone && not slot.NeedsZ3) |> Array.length
    let share = max Limits.minimumDiagramShare (Limits.quickDiagramNodes / max 1 remaining)
    let outcome =
        if slot.Plan.Sizes.Length > 0 then
            let size = slot.Plan.Sizes |> Array.take (min slot.Samples slot.Plan.Sizes.Length) |> Array.fold max 0
            Limited(
                slot.Definition.Name,
                slot.Definition.Body.Site,
                Reason.Unsupported $"recursive inputs sampled through size {size}; induction is not established"
            )
        else
            solveDiagram request share slot
    match outcome with
    | NeedsSolver -> slot.NeedsZ3 <- true
    | outcome -> slot.Result <- Some(interpretProof request (confirmQuickSample request.Expired) slot outcome)

let private quickSolver request (slots: Slot array) =
    let ordered =
        slots
        |> Array.filter (fun slot -> slot.NeedsZ3 && slot.Result.IsNone)
        |> Array.sortBy (fun slot -> slot.Plan.Bits.Length)
    if ordered.Length > 0 && not (request.Expired()) then
        request.Ready()
        // Parallel queries share one deadline; none may claim the whole request budget afresh.
        let remaining =
            max Limits.minimumSolverMilliseconds (Limits.quickMilliseconds - (request.Clock() - request.Started))
        let configuration = { request.Solver with Timeout = int (min (int64 Limits.quickSolverMilliseconds) remaining) }
        let solve slot = slot, solveZ3 request configuration slot
        let outcomes = ordered |> OwnThreads.map (OwnThreads.perProcessor id) solve
        for slot, outcome in outcomes do
            if slot.Result.IsNone then
                slot.Result <- Some(interpretProof request (confirmQuickSample request.Expired) slot outcome)

let private runQuick request (workCosts: Dictionary<GlobalName, int>) (slots: Slot array) save =
    let ordered = slots |> Array.sortBy (fun slot -> slot.Plan.Bits.Length, workCosts[slot.Definition.Name])
    // Finish a small sample batch and diagram share before paying to start another replay worker.
    for slot in ordered do
        let mutable round = 0
        while round < Limits.quickSampleBatch
              && slot.Plan.Bits.Length > 0
              && slot.Result.IsNone
              && not (request.Expired()) do
            sampleQuick request slot round
            round <- round + 1
        if slot.Result.IsNone && not slot.NeedsZ3 && not (request.Expired()) then quickDiagram request slots slot
        // Closed propositions try diagrams before starting a worker, but an unknown still needs replay.
        if
            slot.Plan.Bits.Length = 0
            && (slot.Result |> Option.forall (fun result -> result.Verdict = Verdict.Unknown))
            && not (request.Expired())
        then
            sampleQuick request slot 0
    quickSolver request slots
    for slot in slots do
        let result =
            match slot.Result with
            | Some result -> result
            | None ->
                let result = incompleteAnswer slot.Owner slot.Definition Reason.QuickTimeBudget
                {
                    result with
                        Diagnostic = { result.Diagnostic with Hint = "Run a full check to settle this property." }
                }
        save slot (withCoverage slot result)

/// Whether a property has had its time. What counts is the time worked for it, by this thread or in a process of its
/// own, so that neither a busy computer nor other work in this process changes the answer.
let private samplingTime request (slot: Slot) =
    let worked () = (Elapsed.worked () + slot.Worked()).TotalMilliseconds
    let started, before = request.Clock(), worked ()
    let budget = float Limits.fullSamplingMilliseconds
    fun () ->
        let passed = float (request.Clock() - started)
        passed >= budget && (worked () - before >= budget || passed >= budget * Used.patience)

let private outOfTime = "per-property sampling time budget exhausted (2000 ms)"

let private sampleFull request (slot: Slot) =
    let limit =
        if slot.Plan.Sizes.Length = 0 then
            Limits.fullScalarSamples
        else
            min Limits.fullRecursiveSamples (slot.Plan.Sizes.Length * Limits.samplesPerShape)
    let expired = samplingTime request slot
    let mutable found = None
    let mutable unavailable = None
    // Few at first: a rule that is broken, or hangs, mostly is or does at once.
    let mutable together = 1
    // Those that a message had no time for come next, so that the cases don't depend on how busy the computer is.
    let mutable left = [||]
    while slot.Samples < limit && found.IsNone && unavailable.IsNone && not (expired ()) do
        let cases =
            if left.Length > 0 then
                left
            else
                Array.init (min together (limit - slot.Samples)) (fun index ->
                    ChecksInput.sample slot.Plan (slot.Samples + index) slot.Random)
        match slot.AttemptMany cases with
        | Error reason ->
            unavailable <- Some reason
            slot.Samples <- slot.Samples + 1
        | Ok batch ->
            if batch.Failure.IsSome then found <- Some cases[batch.Ran - 1]
            slot.Accepted <- slot.Accepted + batch.Met
            slot.Samples <- slot.Samples + batch.Ran
            left <- Array.skip batch.Ran cases
            together <- min Limits.sampleBatch (together * 2)
    if slot.Samples < limit && found.IsNone && unavailable.IsNone then unavailable <- Some outOfTime
    found, unavailable, expired

/// The answer about one property, and whether its time ran out before all its cases had run.
let private proveFull request (slot: Slot) =
    try
        let found, unavailable, samplingExpired = sampleFull request slot
        let result =
            match found, unavailable with
            | Some values, _ -> confirmFullSample samplingExpired slot values |> countReplay request
            | None, Some reason -> answer slot.Owner slot.Definition Verdict.Unknown None reason
            | None, None when slot.Plan.Sizes.Length > 0 ->
                let size = Array.max slot.Plan.Sizes
                let reason = $"recursive inputs sampled through size {size}; induction is not established"
                { answer slot.Owner slot.Definition Verdict.Unknown None reason with Bound = Some size }
            | None, None ->
                let outcome =
                    match solveDiagram request Limits.fullDiagramNodes slot with
                    | NeedsSolver -> solveZ3 request request.Solver slot
                    | outcome -> outcome
                interpretProof request (confirmFullSample samplingExpired) slot outcome
        withCoverage slot result, (unavailable = Some outOfTime || (found.IsSome && samplingExpired ()))
    finally
        slot.Stop()

/// Properties don't depend on each other, so several are proved at a time. They then take time from each other. One
/// that ran out of it starts again alone, so that the answers are those of proving them in turn.
let private runFull request (slots: Slot array) save =
    let prove (slot: Slot) =
        let again = { slot with Slot.Random = Axial.Random.seeded 0 }
        let result, hurried = proveFull request slot
        again, result, hurried
    for again, result, hurried in slots |> OwnThreads.map (OwnThreads.perProcessor id) prove do
        save again (if hurried && slots.Length > 1 then proveFull request again |> fst else result)

type private PendingProperty = { Owner: Module; Definition: Definition; Plan: Plan; Reached: Set<GlobalName> }

type private ReplayProgram = {
    Bridge: ModuleId
    Readers: ChecksReading.Readers
    Wrappers: Definition array
    Adapter: Module
    Modules: Map<ModuleId, Module>
}

let private replayExternals =
    let variable = Type.Variable 0
    let list =
        match listType with
        | Type.Named(name, _) -> Type.Named(name, [ variable ])
        | _ -> invalidOp "The input word list must be a named type."
    let scheme body = { Variables = [ { Id = 0; Constraint = Constraint.Any; RecordOnly = false } ]; Body = body }
    Map.ofList [
        "Elm.Kernel.Utils.equal", scheme (Type.Function(variable, Type.Function(variable, boolType)))
        "Elm.Kernel.List.cons", scheme (Type.Function(variable, Type.Function(list, list)))
    ]

let private replayAdapter bridge (pending: PendingProperty array) (readers: Definition list) adapters : Module = {
    Id = bridge
    Path = "checks"
    SourceText = ""
    Annotations = Map.empty
    Conditions = []
    Invariants = []
    Document = "checks"
    SourceHash = [||]
    Sites = pending |> Array.map (fun property -> property.Owner.Sites[property.Definition.Body.Site])
    Types = []
    Definitions = [
        if not readers.IsEmpty then true, readers
        false, adapters
    ]
    Exports = adapters |> List.map (fun definition -> definition.Name.Name) |> Set.ofList
    Externals = replayExternals
}

let private sliceModules reached (modules: Map<ModuleId, Module>) =
    // Unrelated eager values must not execute during a check, especially unknown foreign code.
    modules
    |> Map.map (fun _ owner -> {
        owner with
            Definitions =
                owner.Definitions
                |> List.choose (fun (recursive, members) ->
                    let members = members |> List.filter (fun definition -> Set.contains definition.Name reached)
                    if members.IsEmpty then None else Some(recursive, members))
    })

let private prepareReplay (preparation: PropertyPreparation) (pending: PendingProperty array) =
    let rec unusedBridge bridge =
        if preparation.Inputs.Modules.ContainsKey bridge then
            unusedBridge { bridge with Name = [ bridge.Name.Head + "_" ] }
        else
            bridge
    let bridge = unusedBridge { Package = "app"; Name = [ "DotElmChecks" ] }
    let readers = ChecksReading.Readers(bridge, pending |> Seq.map _.Plan)
    let wrappers =
        pending |> Array.mapi (fun index property -> wrapper readers bridge index property.Definition property.Plan)
    let guards =
        pending
        |> Array.mapi (fun index property ->
            let premise = Map.tryFind property.Definition.Name preparation.Assumptions
            if premise.IsNone && (ChecksInput.functionRuleOutputs preparation.Inputs.Rules property.Plan).IsEmpty then
                None
            else
                Some(eligibility readers wrappers[index] property.Plan premise preparation.Inputs.Rules))
        |> Array.choose id
        |> List.ofArray
    let reached = pending |> Seq.map _.Reached |> Set.unionMany
    {
        Bridge = bridge
        Readers = readers
        Wrappers = wrappers
        Adapter = replayAdapter bridge pending readers.Definitions (List.ofArray wrappers @ guards)
        Modules = sliceModules reached preparation.Inputs.Modules
    }

let private compileReplay library contents name (program: ReplayProgram) =
    let roots = [ for name in program.Adapter.Exports -> { Module = program.Bridge; Name = name } ]
    Emit.run name library contents (program.Modules.Add(program.Bridge, program.Adapter)) roots None

let private replayTrial =
    function
    | Some text when text = ChecksReplay.discarded -> Discarded
    | Some text -> Failed text
    | None -> Passed

let private invokeReplay (run: Func<ElmList<int64>, bool>) (guard: Func<ElmList<int64>, bool> option) values =
    try
        let values = inputs values
        let admissible =
            try
                guard |> Option.forall (fun guard -> guard.Invoke values)
            with :? ElmFault ->
                false
        match admissible with
        | false -> Discarded
        | true when run.Invoke values -> Passed
        | true -> Failed "returned False in compiled code"
    with :? ElmFault as fault ->
        Failed(faultText fault)

type private ReplayBatch = {
    Preparation: PropertyPreparation
    Program: ReplayProgram
    Pending: PendingProperty array
    WorkCosts: Dictionary<GlobalName, int>
    Compile: string -> ReplayProgram -> Result<byte array, string list>
    Surroundings: Surroundings
}

let private replayTime batch =
    if batch.Preparation.Quick then Limits.quickReplayMilliseconds else Limits.fullReplayMilliseconds

let private startWorker batch image =
    ChecksReplay.startWorker image batch.Program.Bridge.Name.Head (replayTime batch) batch.Surroundings

type private ReplayAttempt
    (batch: ReplayBatch, workers: ChecksReplay.Workers, safe, assembly: Assembly, initializationFailed, index, run) =
    let program = batch.Program
    let methodName = program.Wrappers[index].Name.Name
    let methodHere = if initializationFailed then "check0" else methodName
    let plan = batch.Pending[index].Plan
    let guard = assembly.GetType(program.Bridge.Name.Head).GetMethod($"check{index}_eligible")
    let guard = if isNull guard then None else Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())
    let reached = batch.Pending[index].Reached
    let needsWorker = not (safe reached)
    /// A program that has only this rule, and no other values to start.
    let alone = lazy (prepareReplay batch.Preparation [| batch.Pending[index] |])
    let isolated = lazy (alone.Value |> batch.Compile "PropertyReplay")
    let numbers values =
        let read = if initializationFailed then alone.Value else program
        read.Readers.Numbers plan values
    // Only where a value of the program itself fails does a rule need a process, and a program, of its own.
    let mutable own: ChecksReplay.Worker option = None
    let mutable failed: string option = None
    let mutable worked = TimeSpan.Zero
    let isolatedTrial attempt =
        match isolated.Value with
        | Error problems -> Unavailable(String.Join("; ", problems))
        | Ok image -> attempt image
    let taken () =
        match own with
        | Some worker -> Ok worker
        | None when not initializationFailed -> Ok(workers.Take())
        | None ->
            isolated.Value
            |> Result.map (fun image ->
                let worker = startWorker batch image
                own <- Some worker
                worker)
            |> Result.mapError (String.concat "; ")
    let asked (question: ChecksReplay.Client -> Result<'answer, string>) =
        match failed with
        | Some reason -> Error reason
        | None ->
            taken ()
            |> Result.bind (fun worker ->
                let before = worker.Worked
                let answer = question (ChecksReplay.Client(worker, methodHere, replayTime batch))
                worked <- worked + max TimeSpan.Zero (worker.Worked - before)
                if own.IsNone then workers.Give worker
                match answer with
                | Error reason -> failed <- Some reason
                | Ok _ -> ()
                answer)
    member _.Run values =
        match needsWorker, initializationFailed with
        | true, _ ->
            match asked _.Attempt(numbers values) with
            | Ok failure -> replayTrial failure
            | Error reason -> Unavailable reason
        | false, true ->
            isolatedTrial (fun image ->
                replayImage image program.Bridge.Name.Head methodHere (numbers values) |> replayTrial)
        | false, false -> invokeReplay run guard (numbers values)
    member this.RunMany cases =
        if needsWorker then
            asked _.AttemptMany(Array.map numbers cases)
        else
            let mutable unavailable = None
            let attempt values =
                match this.Run values with
                | Passed -> None
                | Discarded -> Some ChecksReplay.discarded
                | Failed reason -> Some reason
                | Unavailable reason ->
                    unavailable <- Some reason
                    Some reason
            let batch = ChecksReplay.runBatch batch.Preparation.Clock attempt cases
            match unavailable with
            | Some reason -> Error reason
            | None -> Ok batch
    member _.Worked = worked
    member _.Stop() =
        own |> Option.iter (fun worker -> (worker :> IDisposable).Dispose())
        own <- None
    interface IDisposable with
        member this.Dispose() = this.Stop()

let private startReplay (assembly: Assembly) =
    try
        let program = assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage
        program.Start()
        false
    with :? ElmFault ->
        true

let private replaySlots (pending: PendingProperty array) (attempts: ResizeArray<ReplayAttempt>) =
    pending
    |> Array.mapi (fun index property -> {
        Owner = property.Owner
        Definition = property.Definition
        Plan = property.Plan
        Reached = property.Reached
        Samples = 0
        Accepted = 0
        Result = None
        NeedsZ3 = false
        Attempt = attempts[index].Run
        AttemptMany = attempts[index].RunMany
        Worked = fun () -> attempts[index].Worked
        Stop = fun () -> attempts[index].Stop()
        Random = Axial.Random.seeded 0
    })

let private runReplay request batch (image: byte array) save =
    let context = new AssemblyLoadContext("checks", true)
    use unload =
        { new IDisposable with
            member _.Dispose() = context.Unload()
        }
    use stream = new MemoryStream(image)
    let assembly = context.LoadFromStream stream
    let runs =
        Array.init batch.Pending.Length (fun index ->
            assembly
                .GetType(batch.Program.Bridge.Name.Head)
                .GetMethod($"check{index}")
                .CreateDelegate<Func<ElmList<int64>, bool>>())
    let initializationFailed = startReplay assembly
    let attempts = ResizeArray<ReplayAttempt>()
    use workers = new ChecksReplay.Workers(fun () -> startWorker batch image)
    use stopWorkers =
        { new IDisposable with
            member _.Dispose() =
                for attempt in attempts do
                    (attempt :> IDisposable).Dispose()
        }
    // Worker startup is expensive; the scheduler finishes cheap properties before sharing solver time.
    let safe = ChecksBound.safeToSample batch.Preparation.Inputs.Types batch.Preparation.Inputs.Definitions
    for index in 0 .. batch.Pending.Length - 1 do
        attempts.Add(new ReplayAttempt(batch, workers, safe, assembly, initializationFailed, index, runs[index]))
    let slots = replaySlots batch.Pending attempts
    if batch.Preparation.Quick then runQuick request batch.WorkCosts slots save else runFull request slots save

let private executeReplay request batch save =
    let unavailable reason =
        for property in batch.Pending do
            save property.Reached (answer property.Owner property.Definition Verdict.Unknown None reason)
    match batch.Compile "PropertyChecks" batch.Program with
    | Error problems -> unavailable ("compiled replay could not link: " + String.Join("; ", problems))
    | Ok image ->
        try
            runReplay request batch image (fun slot result -> save slot.Reached result)
        with error ->
            unavailable ("compiled check unavailable: " + error.Message)

type private ProofLibrary = {
    Library: Library.Library
    Trusted: Set<string>
    Runnable: Set<string>
    Reviewed: Set<string>
    ForeignTypes: Set<GlobalName>
}

let private definitionsIn (modules: Map<ModuleId, Module>) =
    modules
    |> Map.values
    |> Seq.collect Definitions.ofModule
    |> Seq.map (fun definition -> definition.Name, definition)
    |> Map.ofSeq

let private inputTypes foreignTypes (modules: Map<ModuleId, Module>) =
    modules
    |> Map.values
    |> Seq.collect _.Types
    |> Seq.filter (fun definition -> not (Set.contains definition.Name foreignTypes))
    |> Seq.map (fun definition -> definition.Name, definition)
    |> Map.ofSeq

let private isPrimitive (name: GlobalName) =
    Language.primitive name |> Option.exists ((<>) Primitive.List)
    || (Language.isCorePackage name.Module.Package && name.Module.Name = [ "Basics" ] && name.Name = "Never")

let private proofInputs environment (modules: Map<ModuleId, Module>) rules =
    // Hidden constructors make data opaque, except for language primitives, which elm/core also hides.
    let opaque =
        [
            for KeyValue(_, owner) in modules do
                for definition in owner.Types do
                    let hidden =
                        definition.Cases
                        |> List.forall (fun (constructor, _) -> not (owner.Exports.Contains constructor.Name))
                    if
                        hidden
                        && not (isPrimitive definition.Name)
                        && (not definition.Cases.IsEmpty
                            || environment.Library.Types.ContainsKey definition.Name
                            || environment.ForeignTypes.Contains definition.Name)
                    then
                        definition.Name
        ]
        |> Set.ofList
        |> Set.union environment.ForeignTypes
    {
        Modules = modules
        Definitions = definitionsIn modules
        Types = inputTypes environment.ForeignTypes modules
        Rules = rules
        Trusted = environment.Trusted
        Runnable = environment.Runnable
        Reviewed = environment.Reviewed
        Opaque = opaque
    }

let private memoizedComparison compare =
    let matches = Dictionary<obj, bool>(ReferenceEqualityComparer.Instance)
    fun value ->
        match matches.TryGetValue value with
        | true, same -> same
        | _ ->
            let same = compare value
            matches[value] <- same
            same

type private CachedAnswer = {
    Modules: Module list
    Types: Map<ModuleId, TypeDefinition list>
    Premise: Expr option
    Rules: Map<Type, Expr list>
    Quick: bool
    Answer: Answer
    /// Whether everything has been tried, also what comes after the solvers.
    Settled: bool
}

/// A proof, or an example that shows that a `requires` can be met, and what it holds for. `Quick` says with which
/// inputs it was made.
type internal KeptProof = { Basis: Fingerprints.Fingerprint; Quick: bool; Proof: Answer }

type private AnswerBatch
    (
        preparation: PropertyPreparation,
        cache: Dictionary<GlobalName, CachedAnswer>,
        kept: Dictionary<GlobalName, KeptProof>
    ) =
    let modules = preparation.Inputs.Modules
    let types = modules |> Map.map (fun _ owner -> owner.Types) |> Map.filter (fun _ types -> not types.IsEmpty)
    let sameTypes = memoizedComparison (fun before -> unbox<Map<ModuleId, TypeDefinition list>> before = types)
    let sameModule =
        memoizedComparison (fun before ->
            let owner = unbox<Module> before
            match Map.tryFind owner.Id modules with
            | Some current -> obj.ReferenceEquals(owner, current) || owner = current
            | None -> false)
    let answers = SortedDictionary<GlobalName, Answer>()
    let pending = ResizeArray<PendingProperty>()
    let workCosts = Dictionary<GlobalName, int>()
    let mutable reused = 0
    let save homes result =
        cache[result.Property] <- {
            Modules = homes
            Types = types
            Premise = Map.tryFind result.Property preparation.Assumptions
            Rules = preparation.Inputs.Rules
            Quick = preparation.Quick
            Answer = result
            Settled = false
        }
        answers[result.Property] <- result
    let functions = Functions.Graph preparation.Inputs.Definitions
    let bases =
        ChecksKept.Bases {
            Rules = preparation.Inputs.Rules
            Types = preparation.Inputs.Types
            Opaque = preparation.Inputs.Opaque
            Functions = functions
        }
    let basis quick (definition: Definition) =
        try
            let plan = sampledPlan { preparation with Quick = quick } definition (fst (arrows definition.Body.Type))
            let premise = Map.tryFind definition.Name preparation.Assumptions
            let roots = Set.add definition.Name (globals plan)
            Some(bases.Of premise plan roots, roots)
        with Unsupported _ ->
            None
    /// The proof from before, when all that it rests on is the same. Its place in the source may be another.
    let stillProved (owner: Module) (definition: Definition) =
        match kept.TryGetValue definition.Name with
        | true, before ->
            match basis before.Quick definition with
            | Some(now, roots) when now = before.Basis ->
                let place = diagnostic owner definition.Body.Site definition.Name.Name before.Proof.Verdict ""
                Some(
                    functions.Reached roots,
                    { before.Proof with Diagnostic = { place with Found = before.Proof.Diagnostic.Found } }
                )
            | _ -> None
        | _ -> None
    let saveReached reached result =
        let homes =
            reached
            |> Seq.map (fun (name: GlobalName) -> name.Module)
            |> Seq.distinct
            |> Seq.map (fun identifier -> modules[identifier])
            |> List.ofSeq
        save homes result
    let mutable pendingCost = 0
    let prepare owner definition arguments =
        let prepared = prepareProperty preparation pendingCost definition arguments
        pendingCost <- pendingCost + prepared.CompilationCharge
        pending.Add { Owner = owner; Definition = definition; Plan = prepared.Plan; Reached = prepared.Reached }
        workCosts[definition.Name] <- prepared.Work.Compilation
    member _.Pending = pending.ToArray()
    /// Takes in what is proved already, with what each proof rests on. No cases have to run for those.
    member _.Accept(proofs: Map<GlobalName, string>) =
        for item in pending.ToArray() do
            match Map.tryFind item.Definition.Name proofs with
            | Some basis ->
                saveReached item.Reached (standingAlone item.Owner item.Definition basis)
                pending.Remove item |> ignore
            | None -> ()
    member _.WorkCosts = workCosts
    member _.Reused = reused
    member _.SaveReached reached result = saveReached reached result
    /// The last word on every rule in this run, which is kept if it is a proof. Where it isn't known yet, `complete`
    /// finds it, for several rules at a time.
    member this.SettleAll(complete: Answer -> Answer) =
        let isSettled (result: Answer) = cache[result.Property].Settled
        let settle (result: Answer) =
            cache[result.Property] <- {
                cache[result.Property] with
                    Answer = result
                    Settled = not preparation.Quick || result.Verdict <> Verdict.Unknown
            }
            // An example that shows that `requires` can be met is as good as a proof: it stays one for the same code.
            let isExample = result.Verdict = Verdict.Refuted && preparation.Witnesses.Contains result.Property
            if result.Verdict = Verdict.Proved || isExample then
                match basis preparation.Quick preparation.Inputs.Definitions[result.Property] with
                | Some(basis, _) ->
                    kept[result.Property] <- { Basis = basis; Quick = preparation.Quick; Proof = result }
                | None -> ()
        let results =
            Seq.toArray this.RetainAnswers
            |> OwnThreads.map (OwnThreads.perProcessor id) (fun result ->
                if isSettled result then result else complete result)
        for result in results do
            if not (isSettled result) then settle result
        List.ofArray results
    member _.Prepare forced =
        for owner, definition, arguments in selectedProperties modules forced do
            match cache.TryGetValue definition.Name with
            | true, before when
                (preparation.Quick || not before.Quick || before.Answer.Verdict <> Verdict.Unknown)
                && sameTypes before.Types
                && before.Premise = Map.tryFind definition.Name preparation.Assumptions
                && before.Rules = preparation.Inputs.Rules
                && before.Modules |> List.forall (box >> sameModule)
                ->
                reused <- reused + 1
                answers[definition.Name] <- before.Answer
            | _ ->
                try
                    match stillProved owner definition with
                    | Some(reached, result) ->
                        reused <- reused + 1
                        saveReached reached result
                        cache[definition.Name] <- { cache[definition.Name] with Settled = true }
                    | None -> prepare owner definition arguments
                with Unsupported(at, site, reason) ->
                    // A line in somebody else's package helps nobody: show the rule or the call that led there.
                    let at, site = if at.Id.Package = owner.Id.Package then at, site else owner, definition.Body.Site
                    let result = {
                        incompleteAnswer owner definition reason with
                            Diagnostic = diagnostic at site definition.Name.Name Verdict.Unknown (Reason.text reason)
                    }
                    save (modules |> Map.values |> List.ofSeq) result
    member private _.RetainAnswers =
        for key in cache.Keys |> Array.ofSeq do
            if not (answers.ContainsKey key) then cache.Remove key |> ignore
        answers.Values

let private completeCoverage (inputs: ProofInputs) result =
    if result.Verdict <> Verdict.Unknown || result.Diagnostic.Found.Contains "generated cases ran" then
        result
    else
        match make inputs.Types (fst (arrows inputs.Definitions[result.Property].Body.Type)) with
        | Error reason when reason.Contains "recursive input" -> {
            result with
                Diagnostic = {
                    result.Diagnostic with
                        Found =
                            result.Diagnostic.Found
                            + "; 0 generated cases ran; none met the assumptions; size reached 0"
                }
          }
        | _ -> result

let private qualified (name: GlobalName) = String.concat "." (name.Module.Name @ [ name.Name ])

let private tryInduction (preparation: PropertyPreparation) solver lemmas result =
    if preparation.Quick || result.Verdict <> Verdict.Unknown || result.Samples = 0 then
        result
    else
        let inputs = preparation.Inputs
        let definition = inputs.Definitions[result.Property]
        let context = { translationContext preparation.Clock inputs with Lemmas = lemmas }
        let premise = Map.tryFind result.Property preparation.Assumptions
        let recursive = lazy (ChecksInduction.proveRecursive context solver premise definition)
        let proved =
            ChecksInduction.prove context solver premise definition
            |> Option.orElseWith (fun () ->
                match recursive.Value with
                | Some(ChecksInduction.Induction.Proved basis) -> Some basis
                | _ -> None)
            |> Option.orElseWith (fun () -> ChecksInduction.proveByCases context solver definition)
        let used = lemmas |> Map.toList |> List.collect (snd >> List.map _.Name)
        let basis =
            match used with
            | [] -> proved
            | _ ->
                proved
                |> Option.map (fun basis ->
                    basis + "; using the proved checks " + String.concat ", " (List.map qualified used))
        match basis with
        | Some basis -> {
            result with
                Verdict = Verdict.Proved
                Bound = None
                Reason = None
                Lemmas = used
                Diagnostic =
                    diagnostic
                        inputs.Modules[result.Property.Module]
                        definition.Body.Site
                        result.Property.Name
                        Verdict.Proved
                        basis
          }
        | None ->
            let result =
                match recursive.Value with
                | Some(ChecksInduction.Induction.Breaks note) ->
                    let found = result.Diagnostic.Found
                    let found =
                        if found.Contains "induction is not established" then
                            found.Replace("induction is not established", note)
                        else
                            found + "; " + note
                    { result with Diagnostic = { result.Diagnostic with Found = found } }
                | _ -> result
            match ChecksInduction.suggestLemmas inputs.Definitions definition with
            | Some hint when not (selected inputs.Modules[result.Property.Module]) -> {
                result with
                    Diagnostic = { result.Diagnostic with Hint = hint }
              }
            | _ -> result

/// A second attempt at the rules of recursive functions, with every proved check that reads as a lemma about a
/// function (ChecksInduction.lemma). Lemmas come only from this run's proved checks, and checks are never proved
/// with lemmas, so no proof rests on itself.
let private withLemmas (preparation: PropertyPreparation) solver (answers: Answer list) =
    let inputs = preparation.Inputs
    let isOpen (result: Answer) =
        result.Verdict = Verdict.Unknown && result.Samples > 0 && not (selected inputs.Modules[result.Property.Module])
    let lemmas () =
        let known = ChecksInduction.facts inputs.Definitions
        answers
        |> List.filter (fun result ->
            result.Verdict = Verdict.Proved && selected inputs.Modules[result.Property.Module])
        |> List.choose (fun result ->
            let premise = Map.tryFind result.Property preparation.Assumptions
            ChecksInduction.lemma inputs.Definitions known premise inputs.Definitions[result.Property])
        |> List.groupBy fst
        |> List.map (fun (target, found) -> target, List.map snd found)
        |> Map.ofList
    let lemmas = if preparation.Quick || not (List.exists isOpen answers) then Map.empty else lemmas ()
    if lemmas.IsEmpty then
        answers
    else
        answers
        |> List.map (fun result ->
            if not (isOpen result) then
                result
            else
                let reached = (inputs.Definitions[result.Property].Body |> ChecksInduction.references)
                let relevant = lemmas |> Map.filter (fun target _ -> reached.Contains target)
                if relevant.IsEmpty then
                    result
                else
                    let retried = tryInduction preparation solver relevant result
                    if retried.Verdict = Verdict.Proved then retried else result)

let private problemAnswers (modules: Map<ModuleId, Module>) (problems: ChecksRules.Problem list) =
    problems
    |> List.map (fun problem ->
        let result =
            answer modules[problem.Definition.Name.Module] problem.Definition Verdict.Unknown None problem.Reason
        { result with Diagnostic = { result.Diagnostic with Hint = problem.Hint } })

module internal RuleAnswers =
    type Context = {
        Prepared: ChecksRules.Prepared
        Definitions: Map<GlobalName, Definition>
        Types: Map<GlobalName, TypeDefinition>
        Consistency: Map<Type, Answer>
        Contradictory: Set<Type>
        Uncertain: Set<Type>
    }

    let inputs (rules: ChecksRules.Rule list) =
        rules
        |> List.groupBy _.Target
        |> List.map (fun (kind, rules) ->
            kind,
            rules
            |> List.map (fun rule -> {
                Type = rule.Definition.Body.Type
                Site = rule.Definition.Body.Site
                Form = Core.Form.Global(rule.Definition.Name, [])
            }))
        |> Map.ofList

    let context (modules: Map<ModuleId, Module>) (prepared: ChecksRules.Prepared) report =
        let consistency =
            report.Answers
            |> List.choose (fun result ->
                prepared.Consistency
                |> Map.tryFind result.Property
                |> Option.map (fun target ->
                    let status =
                        if
                            result.Verdict = Verdict.Refuted
                            && not (result.Diagnostic.Found.Contains "returned False in compiled code")
                        then
                            { result with Verdict = Verdict.Unknown }
                        else
                            result
                    target, status))
            |> Map.ofList
        let withVerdict verdict =
            consistency
            |> Map.toSeq
            |> Seq.choose (fun (target, result) -> if result.Verdict = verdict then Some target else None)
            |> Set.ofSeq
        {
            Prepared = prepared
            Definitions = definitionsIn prepared.Modules
            Types =
                modules
                |> Map.values
                |> Seq.collect _.Types
                |> Seq.map (fun definition -> definition.Name, definition)
                |> Map.ofSeq
            Consistency = consistency
            Contradictory = withVerdict Verdict.Proved
            Uncertain = withVerdict Verdict.Unknown
        }

    let rec involves context targets active kind =
        if Set.contains kind targets then
            true
        elif Set.contains kind active then
            false
        else
            let active = Set.add kind active
            match kind with
            | Type.Function(argument, result) ->
                involves context targets active argument || involves context targets active result
            | Type.Tuple items -> items |> List.exists (involves context targets active)
            | Type.Record(fields, _) -> fields |> Map.exists (fun _ field -> involves context targets active field)
            | Type.Named(name, given) ->
                match Map.tryFind name context.Types with
                | Some definition ->
                    definition.Cases
                    |> List.exists (fun (_, fields) ->
                        fields
                        |> List.exists (
                            Types.instantiate definition.Parameters given >> involves context targets active
                        ))
                | None -> given |> List.exists (involves context targets active)
            | _ -> false

    let private unknown reason hint result = {
        result with
            Verdict = Verdict.Unknown
            Counterexample = None
            Diagnostic = { result.Diagnostic with Code = "Q003"; Found = "unknown: " + reason; Hint = hint }
    }

    let private normalizeObligation context target bounded result =
        match Map.tryFind target context.Consistency with
        | Some status when status.Verdict <> Verdict.Refuted ->
            let reason =
                if status.Verdict = Verdict.Proved then
                    "the type has no values: its rules are contradictory"
                else
                    "rule consistency is unknown: " + status.Diagnostic.Found
            unknown
                (reason + "; " + result.Diagnostic.Found)
                "Make the rules jointly satisfiable before relying on them."
                result
        | _ when bounded && result.Verdict = Verdict.Proved -> {
            result with
                Verdict = Verdict.Unknown
                Diagnostic = {
                    result.Diagnostic with
                        Code = "Q003"
                        Found =
                            "unknown: contract coverage contains bounded lists, recursion or function-valued escapes; no complete result contract is established"
                        Hint = "Use a closed nonrecursive data result, or check a bounded step property."
                }
          }
        | _ -> result

    let private normalizeArguments context result =
        let hasArgument targets (definition: Definition) =
            not (Set.isEmpty targets)
            && (fst (arrows definition.Body.Type) |> List.exists (involves context targets Set.empty))
        match Map.tryFind result.Property context.Definitions with
        | Some definition when hasArgument context.Contradictory definition ->
            unknown
                "an argument type has no values (its rules are contradictory)"
                "Make the rules jointly satisfiable before relying on them."
                { result with Reason = None }
        | Some definition when hasArgument context.Uncertain definition ->
            unknown
                ("argument type rule consistency has no safe compiled witness; " + result.Diagnostic.Found)
                "Make the type rules jointly satisfiable without faulting before relying on their assumptions."
                result
        | _ -> result

    let normalize context result =
        if context.Prepared.Consistency.ContainsKey result.Property then
            None
        else
            match Map.tryFind result.Property context.Prepared.Obligations with
            | Some(target, bounded) -> Some(normalizeObligation context target bounded result)
            | None -> Some(normalizeArguments context result)

    let private isForwarding context guarded (property: GlobalName) providers =
        let original = { property with Name = property.Name.Split('/')[0] }
        let functionType =
            function
            | Type.Function _ -> true
            | _ -> false
        let rec safe locals (value: Expr) =
            let all items = List.forall (safe locals) items
            match value.Form with
            | Core.Form.Local(local, _) -> Set.contains local locals && not (functionType value.Type)
            | Core.Form.Constant _ -> true
            | Core.Form.Global(name, _) -> Set.contains name providers && not (functionType value.Type)
            | Core.Form.Constructor(constructor, _) ->
                constructor.Arity = 0 && not (Set.contains constructor.Type guarded)
            | Core.Form.Apply({ Form = Core.Form.Global(name, _) }, arguments) ->
                Set.contains name providers && not (functionType value.Type) && all arguments
            | Core.Form.Apply({ Form = Core.Form.Constructor(constructor, _) }, arguments) ->
                constructor.Arity = arguments.Length && not (Set.contains constructor.Type guarded) && all arguments
            | Core.Form.Tuple items
            | Core.Form.List items -> all items
            | Core.Form.Record fields -> fields |> List.map snd |> all
            | Core.Form.If(condition, whenTrue, whenFalse) -> all [ condition; whenTrue; whenFalse ]
            | _ -> false
        match Map.tryFind original context.Definitions with
        | Some { Quantified = []; Body = { Form = Core.Form.Lambda(parameters, body) } } ->
            safe (parameters |> List.map _.Local |> Set.ofList) body
        | Some { Quantified = []; Body = body } -> safe Set.empty body
        | _ -> false

    /// True when values of type `target` can sit inside a value of this type, through fields and type arguments.
    let rec private holds (types: Map<GlobalName, TypeDefinition>) target active kind =
        kind = target
        || (not (Set.contains kind active)
            && (let active = Set.add kind active
                match kind with
                | Type.Function(_, result) -> holds types target active result
                | Type.Tuple items -> List.exists (holds types target active) items
                | Type.Record(fields, _) -> fields |> Map.exists (fun _ field -> holds types target active field)
                | Type.Named(name, given) ->
                    match Map.tryFind name types with
                    | Some definition ->
                        definition.Cases
                        |> List.exists (fun (_, fields) ->
                            List.exists
                                (Types.instantiate definition.Parameters given >> holds types target active)
                                fields)
                    | None -> List.exists (holds types target active) given
                | _ -> false))

    /// The functions that a type-rule obligation's values of `target` come from, when every such value comes from the
    /// function's own inputs (assumed valid) or from a call to a function with its own obligation for `target`: it
    /// never builds one, and never gets one from a function value it did not define. Polymorphic library functions
    /// only move the values they are given. None when a value of `target` may come from anywhere else.
    let private builtOnlyBy (context: Context) (property: GlobalName) =
        match Map.tryFind property context.Prepared.Obligations with
        | Some(Type.Named(guarded, _) as target, _) ->
            let original = { property with Name = property.Name.Split('/')[0] }
            let holdsTarget = holds context.Types target Set.empty
            let isFunction =
                function
                | Type.Function _ -> true
                | _ -> false
            let hasObligation (name: GlobalName) =
                context.Prepared.Obligations
                |> Map.exists (fun key (kind, _) ->
                    key.Module = name.Module
                    && key.Name.StartsWith(name.Name + "/", StringComparison.Ordinal)
                    && kind = target)
            let rec scan (active: Set<GlobalName>) (providers: Set<GlobalName>) (value: Expr) : Set<GlobalName> option =
                let children () =
                    (Some providers, Exprs.children value.Form)
                    ||> List.fold (fun found child -> found |> Option.bind (fun found -> scan active found child))
                let opaqueHead (head: Expr) =
                    match head.Form with
                    | Core.Form.Global _
                    | Core.Form.External _
                    | Core.Form.Constructor _
                    | Core.Form.Lambda _ -> false
                    | _ -> true
                match value.Form with
                | Core.Form.Constructor(constructor, _) when constructor.Type = guarded -> None
                | Core.Form.Record _
                | Core.Form.Update _ when value.Type = target -> None
                | Core.Form.Apply(head, _) when opaqueHead head && holdsTarget value.Type -> None
                | Core.Form.Local _
                | Core.Form.Part _ when isFunction value.Type && holdsTarget value.Type -> None
                | Core.Form.Global(name, _) when name <> original && hasObligation name -> Some(Set.add name providers)
                | Core.Form.Global(name, _) when name = original -> None
                | Core.Form.Global(name, _) ->
                    match Map.tryFind name context.Definitions with
                    | Some definition when not (Set.contains name active) ->
                        scan (Set.add name active) providers definition.Body
                    | _ -> Some providers
                | _ -> children ()
            Map.tryFind original context.Definitions
            |> Option.bind (fun definition -> scan (Set.singleton original) Set.empty definition.Body)
        | _ -> None

    type Resolution(context: Context, current: Map<GlobalName, Answer>) =
        let resolved = Dictionary<GlobalName, Answer * (GlobalName * string * Verdict) option>()
        let guarded =
            context.Prepared.Rules
            |> List.choose (fun rule ->
                match rule.Target with
                | Type.Named(name, _) -> Some name
                | _ -> None)
            |> Set.ofList
        let canForward = isForwarding context guarded
        let unknown result reason = {
            result with
                Verdict = Verdict.Unknown
                Counterexample = None
                Diagnostic =
                    diagnostic
                        context.Prepared.Modules[result.Property.Module]
                        context.Definitions[result.Property].Body.Site
                        result.Property.Name
                        Verdict.Unknown
                        (reason + "; " + result.Diagnostic.Found)
        }
        let forwarding (actual: Answer) (property: GlobalName) providers =
            // Only pure forwarding composes contracts without inspecting implementations.
            let names = providers |> Seq.map qualified |> String.concat ", "
            let candidate = {
                answer
                    context.Prepared.Modules[property.Module]
                    context.Definitions[property]
                    Verdict.Proved
                    None
                    $"the forwarding expression keeps the type rules by the proved contracts of {names}" with
                    Samples = actual.Samples
                    Met = actual.Met
            }
            let candidate = normalize context candidate |> Option.defaultValue actual
            if candidate.Verdict = Verdict.Proved then candidate else actual
        let madeBy (actual: Answer) (property: GlobalName) (providers: Set<GlobalName>) =
            let source =
                if providers.IsEmpty then
                    "its inputs"
                else
                    "its inputs and " + (providers |> Seq.map qualified |> String.concat ", ")
            let candidate = {
                answer
                    context.Prepared.Modules[property.Module]
                    context.Definitions[property]
                    Verdict.Proved
                    None
                    $"every value it returns of this type comes from {source}, which keep the type rules" with
                    Samples = actual.Samples
                    Met = actual.Met
            }
            let candidate = normalize context candidate |> Option.defaultValue actual
            if candidate.Verdict = Verdict.Proved then candidate else actual
        let blocked actual (blocker: (GlobalName * string * Verdict) option) =
            match blocker with
            | Some(provider, rule, verdict) when actual.Verdict <> Verdict.Refuted ->
                let reason =
                    if verdict = Verdict.Refuted then
                        $"relies on {qualified provider}, which fails rule {rule}: fix that first"
                    else
                        $"holds if {qualified provider} keeps rule {rule}, which is unknown"
                unknown actual reason, blocker
            | _ -> actual, blocker
        let rec resolve active property =
            match resolved.TryGetValue property with
            | true, result -> result
            | _ ->
                let actual = current[property]
                let provenance =
                    if actual.Verdict = Verdict.Unknown && not (Set.contains property active) then
                        builtOnlyBy context property
                        |> Option.filter (fun providers ->
                            prerequisites (Set.add property active) property providers |> List.isEmpty)
                    else
                        None
                let result =
                    if Set.contains property active then
                        unknown actual "cyclic result contracts have no established proof", None
                    elif provenance.IsSome then
                        madeBy actual property provenance.Value, None
                    elif not (context.Prepared.CrossCalls.Contains property) then
                        actual, None
                    else
                        let providers =
                            context.Prepared.Delegates |> Map.tryFind property |> Option.defaultValue Set.empty
                        let blocker =
                            prerequisites (Set.add property active) property providers
                            |> List.sortBy (fun (_, _, verdict) -> if verdict = Verdict.Refuted then 0 else 1)
                            |> List.tryHead
                        match blocker with
                        | None when actual.Verdict = Verdict.Unknown && canForward property providers ->
                            forwarding actual property providers, None
                        | _ -> blocked actual blocker
                resolved[property] <- result
                result

        and prerequisites active property providers = [
            for provider in providers do
                let obligations =
                    current
                    |> Map.keys
                    |> Seq.filter (fun name ->
                        name.Module = provider.Module
                        && name.Name.StartsWith(provider.Name + "/", StringComparison.Ordinal))
                    |> Seq.toList
                if obligations.IsEmpty then
                    yield provider, property.Name.Split('/') |> Array.last, Verdict.Unknown
                else
                    for obligation in obligations do
                        let status, cause = resolve active obligation
                        if status.Verdict <> Verdict.Proved then
                            yield
                                cause
                                |> Option.defaultValue (
                                    provider,
                                    obligation.Name.Split('/') |> Array.last,
                                    status.Verdict
                                )
        ]
        member _.Answers =
            current |> Map.keys |> Seq.map (fun property -> resolve Set.empty property |> fst) |> Seq.toList

    let contradictions (modules: Map<ModuleId, Module>) context = [
        for target in context.Contradictory do
            match context.Prepared.Rules |> List.filter (fun rule -> rule.Target = target) with
            | [] -> ()
            | first :: rest ->
                let names = (first :: rest) |> List.map (fun rule -> rule.Definition.Name.Name) |> String.concat ", "
                let result =
                    answer
                        modules[first.Definition.Name.Module]
                        first.Definition
                        Verdict.Unknown
                        None
                        $"contradictory rules: {names} cannot all hold for one value"
                yield {
                    result with
                        Diagnostic = {
                            result.Diagnostic with
                                Hint = "Make the rules jointly satisfiable before relying on them."
                        }
                }
    ]

    let finish modules prepared report =
        let context = context modules prepared report
        let current =
            report.Answers
            |> List.choose (normalize context)
            |> List.map (fun result -> result.Property, result)
            |> Map.ofList
        let answers = Resolution(context, current).Answers
        let errors = problemAnswers modules prepared.Problems
        {
            report with
                Answers =
                    (contradictions modules context @ errors @ answers) |> List.map (finish >> quoteCondition modules)
        }

module private ContractAnswers =
    type Blocker = { Text: string; Reason: Reason option }
    let private blocker text = { Text = text; Reason = None }
    let private fromAnswer text (answer: Answer) = { Text = text; Reason = answer.Reason }

    let private blockers (prepared: ChecksContracts.Prepared) answers =
        let statuses = answers |> List.map (fun result -> result.Property, result) |> Map.ofList
        [
            for KeyValue(property, target) in prepared.Consistency do
                match Map.tryFind property statuses with
                | Some status when status.Verdict = Verdict.Refuted -> ()
                | Some status ->
                    yield
                        target,
                        (if status.Verdict = Verdict.Proved then
                             blocker "requires are not jointly satisfiable"
                         else
                             fromAnswer
                                 ("requires satisfiability is not established: " + status.Diagnostic.Found)
                                 status)
                | None -> yield target, blocker "requires satisfiability was not checked"
            for KeyValue(property, target) in prepared.Safety do
                match Map.tryFind property statuses with
                | Some status when status.Verdict = Verdict.Proved -> ()
                | Some status ->
                    yield
                        target,
                        fromAnswer
                            ("requires condition may fault or is not proved safe: " + status.Diagnostic.Found)
                            status
                | None -> yield target, blocker "requires safety was not checked"
        ]
        |> Map.ofList

    let private normalizeRequires (prepared: ChecksContracts.Prepared) blocked result =
        if prepared.Consistency.ContainsKey result.Property || prepared.Safety.ContainsKey result.Property then
            None
        else
            let blocker =
                prepared.Depends
                |> Map.tryFind result.Property
                |> Option.defaultValue Set.empty
                |> Seq.tryPick (fun name -> Map.tryFind name blocked |> Option.map (fun reason -> name, reason))
            match blocker with
            | None -> Some result
            | Some(_, reason) when result.Verdict = Verdict.Refuted ->
                Some {
                    result with
                        Diagnostic = { result.Diagnostic with Found = result.Diagnostic.Found + "; " + reason.Text }
                }
            | Some(target, reason) ->
                Some {
                    result with
                        Verdict = Verdict.Unknown
                        Counterexample = None
                        Reason = reason.Reason
                        Diagnostic = {
                            result.Diagnostic with
                                Code = "Q003"
                                Found = "unknown: " + qualified target + ": " + reason.Text
                                Hint =
                                    "Make requires jointly satisfiable and safe for every type-valid argument before relying on the contract."
                        }
                }

    let private dependencyClosure (definitions: Map<GlobalName, Definition>) =
        let closures = Dictionary<GlobalName, Set<GlobalName>>()
        let rec walk seen pending =
            if Set.isEmpty pending then
                seen
            else
                let current = Set.minElement pending
                let pending = Set.remove current pending
                if Set.contains current seen then
                    walk seen pending
                else
                    let next =
                        definitions
                        |> Map.tryFind current
                        |> Option.map (fun definition -> ChecksContracts.references definition.Body)
                        |> Option.defaultValue Set.empty
                    let seen = Set.add current seen
                    walk seen (pending + (next - seen))
        fun name ->
            match closures.TryGetValue name with
            | true, found -> found
            | _ ->
                let found = walk Set.empty (Set.singleton name)
                closures[name] <- found
                found

    type Use = { Dependencies: Set<GlobalName>; OwnPostcondition: GlobalName option; Blocker: Blocker option }

    type Propagation(prepared: ChecksContracts.Prepared, checkedAnswers) =
        let blocked = blockers prepared checkedAnswers
        let answers = checkedAnswers |> List.choose (normalizeRequires prepared blocked)
        let definitions = definitionsIn prepared.Modules
        let answersByName = answers |> List.map (fun result -> result.Property, result) |> Map.ofList
        let reached = dependencyClosure definitions
        let postconditions =
            prepared.Contracts
            |> List.map (fun contract -> contract.Declaration.Name, contract.Function.Name)
            |> Map.ofList
        let postconditionsOf =
            postconditions
            |> Map.toList
            |> List.groupBy snd
            |> Map.ofList
            |> Map.map (fun _ found -> List.map fst found)
        // What is said about a function, in the order of the answers. Its properties have its name before the "/".
        let owner (name: GlobalName) = { name with Name = name.Name.Split('/')[0] }
        let answersOf = answers |> List.groupBy (fun result -> owner result.Property) |> Map.ofList
        let about (name: GlobalName) (kind: string) =
            answersOf
            |> Map.tryFind (owner name)
            |> Option.defaultValue []
            |> List.filter (fun result -> result.Property.Name.StartsWith(name.Name + kind, StringComparison.Ordinal))
        let callChecks name = about name "/requires"
        let state = Dictionary<GlobalName, Blocker option>()
        let ownContractFailure target posts =
            posts
            |> List.tryPick (fun property ->
                match Map.tryFind property answersByName with
                | Some result when result.Verdict = Verdict.Proved -> None
                | Some result ->
                    let verdict = result.Verdict.Word
                    match property.Name.Split('/') |> Array.last with
                    | "$entry" -> Some(blocker $"the body of {qualified target} is {verdict}: fix that first")
                    | label -> Some(blocker $"{qualified target} contract {label} is {verdict}: fix that first")
                | None -> Some(blocker $"{qualified target} contract {property.Name} was not checked"))
        let callFailure target dependencies =
            dependencies
            |> Seq.collect callChecks
            |> Seq.tryFind (fun result -> result.Verdict <> Verdict.Proved)
            |> Option.map (fun result ->
                let dependency = $"depends on {qualified target} meeting {result.Property.Name}"
                fromAnswer $"{dependency}, which is not proved: {result.Diagnostic.Found}" result)
        let ruleFailure (target: GlobalName) =
            about target "/"
            |> List.tryFind (fun result ->
                not (result.Property.Name.Contains "/requires") && result.Verdict <> Verdict.Proved)
            |> Option.map (fun result ->
                let dependency = $"depends on {qualified target} keeping {result.Property.Name}"
                fromAnswer $"{dependency}, which is not proved: {result.Diagnostic.Found}" result)
        let rec prerequisite active target =
            match state.TryGetValue target with
            | true, found -> found
            | _ when Set.contains target active ->
                Some(blocker $"cyclic contracts for {qualified target} have no established proof")
            | _ ->
                let active = Set.add target active
                let posts = postconditionsOf |> Map.tryFind target |> Option.defaultValue []
                let dependencies = (target :: posts) |> List.map reached |> Set.unionMany
                let own = ownContractFailure target posts
                let result =
                    match Map.tryFind target blocked, own with
                    | Some reason, _ -> Some { reason with Text = qualified target + ": " + reason.Text }
                    | _, Some reason -> Some reason
                    | _ ->
                        match callFailure target dependencies with
                        | Some reason -> Some reason
                        | None ->
                            match ruleFailure target with
                            | Some reason -> Some reason
                            | None ->
                                dependencies
                                |> Set.remove target
                                |> Seq.filter prepared.Premises.ContainsKey
                                |> Seq.tryPick (prerequisite active)
                state[target] <- result
                result
        member _.Answers = answers
        member _.Summaries =
            prepared.Contracts
            |> List.groupBy (fun contract -> contract.Function.Name)
            |> List.choose (fun (name, contracts) ->
                if prerequisite Set.empty name |> Option.isNone then
                    Some(name, contracts |> List.map (fun contract -> contract.Requires, contract.Ensures))
                else
                    None)
            |> Map.ofList
        member _.Use result =
            let original = { result.Property with Name = result.Property.Name.Split('/')[0] }
            let seed = if definitions.ContainsKey result.Property then result.Property else original
            let dependencies = reached seed
            let ownPost = Map.tryFind result.Property postconditions
            // An obligation of a function is checked against its body, so it never waits on the same function's other
            // conditions: a sibling ensures is not an assumption of an invariant or of another ensures.
            let sibling name = Map.tryFind name postconditions = Some original
            let needed =
                dependencies
                |> Set.filter prepared.Premises.ContainsKey
                |> Set.filter (fun name -> Some name <> ownPost && name <> original && not (sibling name))
            let entry = if prepared.Premises.ContainsKey original then Map.tryFind original blocked else None
            let blocker =
                match entry with
                | Some reason -> Some { reason with Text = qualified original + ": " + reason.Text }
                | None ->
                    match needed |> Seq.tryPick (prerequisite Set.empty) with
                    | Some reason -> Some reason
                    | None ->
                        dependencies
                        |> Seq.collect callChecks
                        |> Seq.tryFind (fun result -> result.Verdict <> Verdict.Proved)
                        |> Option.map (fun result ->
                            fromAnswer $"first meet {qualified result.Property}: {result.Diagnostic.Found}" result)
            { Dependencies = dependencies; OwnPostcondition = ownPost; Blocker = blocker }

    type private ModularProofs = {
        Environment: ProofLibrary
        SolverPath: string
        Definitions: Lazy<Map<GlobalName, Definition>>
        Types: Map<GlobalName, TypeDefinition>
        Opaque: Set<GlobalName>
        Summaries: Map<GlobalName, (Expr * Expr) list>
        /// What each property assumes of its arguments.
        Assumptions: Map<GlobalName, Expr>
        Quick: bool
    }

    let private opaqueTypes foreignTypes (modules: Map<ModuleId, Module>) =
        modules
        |> Map.values
        |> Seq.collect (fun owner ->
            owner.Types
            |> List.choose (fun definition ->
                if
                    not (isPrimitive definition.Name)
                    && not definition.Cases.IsEmpty
                    && definition.Cases
                       |> List.forall (fun (constructor, _) -> not (owner.Exports.Contains constructor.Name))
                then
                    Some definition.Name
                else
                    None))
        |> Set.ofSeq
        |> Set.union foreignTypes

    /// How a rule is proved from what the functions it calls promise, for every argument or by induction.
    let private basisUsing proofs known (property: GlobalName) (definition: Definition) =
        let context = {
            ChecksTranslate.context proofs.Definitions.Value with
                Types = proofs.Types
                Trusted = proofs.Environment.Trusted
                Reviewed = proofs.Environment.Reviewed
                Opaque = proofs.Opaque
                Contracts = known
        }
        let solver = solverFor proofs.SolverPath Used.patience false
        let isProvedForAll () =
            match ChecksInput.make proofs.Types (fst (arrows definition.Body.Type)) with
            | Ok plan when not plan.Bounded -> ChecksZ3.solve context solver definition plan = ChecksOutcome.Valid
            | _ -> false
        let premise = Map.tryFind property proofs.Assumptions
        if isProvedForAll () then
            Some "signed 64-bit inputs and checked overflow"
        else
            match ChecksInduction.proveRecursive context solver premise definition with
            | Some(ChecksInduction.Induction.Proved basis) -> Some basis
            | _ ->
                ChecksInduction.prove context solver premise definition
                |> Option.orElseWith (fun () -> ChecksInduction.proveByCases context solver definition)

    /// Abstract outputs need not be reachable, so this never finds a failure; only compiled replay can.
    let private proveUsingSummaries proofs known result =
        match
            Map.tryFind result.Property proofs.Definitions.Value
            |> Option.bind (basisUsing proofs known result.Property)
        with
        | None -> result
        | Some basis -> {
            result with
                Verdict = Verdict.Proved
                Bound = None
                Counterexample = None
                Reason = None
                Diagnostic = {
                    result.Diagnostic with
                        Code = "Q001"
                        Found = $"proved: {basis}; caller uses proved contracts without expanding their bodies"
                }
          }

    /// A proof that used a lemma stands only while that lemma is proved in the final answers.
    let private withdrawLemmaProofs (answers: Answer list) =
        let verdicts = answers |> List.map (fun result -> result.Property, result.Verdict) |> Map.ofList
        answers
        |> List.map (fun result ->
            let failed = result.Lemmas |> List.tryFind (fun name -> Map.tryFind name verdicts <> Some Verdict.Proved)
            match failed with
            | Some name when result.Verdict = Verdict.Proved -> {
                result with
                    Verdict = Verdict.Unknown
                    Diagnostic = {
                        result.Diagnostic with
                            Code = "Q003"
                            Found = $"unknown: the proof used {qualified name}, which is not proved"
                            Hint = "Fix the check the proof relies on."
                    }
              }
            | _ -> result)

    let private propagate proofs (propagation: Propagation) result =
        if result.Verdict = Verdict.Refuted then
            result
        else
            let contractUse = propagation.Use result
            match contractUse.Blocker with
            | Some reason -> {
                result with
                    Verdict = Verdict.Unknown
                    Counterexample = None
                    Reason = reason.Reason
                    Diagnostic = {
                        result.Diagnostic with
                            Code = "Q003"
                            Found = "unknown: " + reason.Text
                            Hint = "Fix the prerequisite contract or call before relying on its promises."
                    }
              }
            | None when result.Verdict <> Verdict.Proved && not proofs.Quick && not proofs.Summaries.IsEmpty ->
                let known = proofs.Summaries |> Map.filter (fun name _ -> Some name <> contractUse.OwnPostcondition)
                if Set.intersect (known |> Map.keys |> Set.ofSeq) contractUse.Dependencies |> Set.isEmpty then
                    result
                else
                    proveUsingSummaries proofs known result
            | None -> result

    let private quoteCall (modules: Map<ModuleId, Module>) (prepared: ChecksContracts.Prepared) result =
        match Map.tryFind result.Property prepared.Locations with
        | None -> result
        | Some conditions ->
            let quoted =
                conditions
                |> List.map (fun condition ->
                    let owner = modules[condition.Function.Module]
                    "`" + condition.Text + "` at " + owner.Path + ":" + string condition.Range.Start.Line)
                |> String.concat "; "
            {
                result with
                    Diagnostic = { result.Diagnostic with Found = result.Diagnostic.Found + "; condition " + quoted }
            }

    /// A promise that is proved from others can be what another rule waits for, so all are looked at again after each
    /// new proof. A proof only uses promises of an earlier round, and so never itself.
    let rec private settle prepared proofs answers =
        let propagation = Propagation(prepared, answers)
        let settled =
            propagation.Answers |> List.map (propagate { proofs with Summaries = propagation.Summaries } propagation)
        let before = answers |> List.map (fun result -> result.Property, result.Verdict) |> Map.ofList
        let isNew result =
            result.Verdict = Verdict.Proved && Map.tryFind result.Property before |> Option.exists ((<>) Verdict.Proved)
        match settled |> List.filter isNew |> List.map (fun result -> result.Property, result) |> Map.ofList with
        | found when found.IsEmpty -> settled
        | found ->
            answers
            |> List.map (fun result -> Map.tryFind result.Property found |> Option.defaultValue result)
            |> settle prepared proofs

    let finish environment solverPath modules (prepared: ChecksContracts.Prepared) quick report =
        let rules = lazy (ChecksRules.prepareWith prepared.Forced prepared.Premises prepared.Modules)
        let proofs = {
            Environment = environment
            SolverPath = solverPath
            Definitions = lazy (definitionsIn rules.Value.Modules)
            Types = inputTypes environment.ForeignTypes prepared.Modules
            Opaque = opaqueTypes environment.ForeignTypes prepared.Modules
            Summaries = Map.empty
            Assumptions = if quick then Map.empty else rules.Value.Assumptions
            Quick = quick
        }
        let answers = settle prepared proofs report.Answers |> withdrawLemmaProofs
        let errors = problemAnswers modules prepared.Problems
        {
            report with
                Answers =
                    (errors @ answers)
                    |> List.filter (fun result ->
                        not (result.Property.Name.EndsWith("/$entry", StringComparison.Ordinal)))
                    |> List.map (finish >> quoteCondition modules >> quoteCall modules prepared)
        }
        |> withNotices modules

/// Proofs that would hold whatever the code did (Q007): a check in `checks/` that reaches no function of its own
/// project outside the checks, and an `ensures` whose condition never reads `result`. The verdict stays Proved;
/// only the code and words change, so the weakness shows where the proof is reported.
module private Vacuity =
    let private definitions (modules: Map<ModuleId, Module>) =
        modules.Values
        |> Seq.collect (fun owner -> owner.Definitions |> Seq.collect snd)
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq

    let rec private usesLocal local (item: Expr) =
        match item.Form with
        | Form.Local(found, _) -> found = local
        | form -> Exprs.children form |> List.exists (usesLocal local)

    /// Whether any function reached from `start` belongs to a module of the project that is not a checks module.
    let private reachesCode (modules: Map<ModuleId, Module>) (known: Map<GlobalName, Definition>) (start: GlobalName) =
        let seen = HashSet<GlobalName>()
        let rec reaches (name: GlobalName) =
            seen.Add name
            && (name <> start
                && name.Module.Package = start.Module.Package
                && (match Map.tryFind name.Module modules with
                    | Some owner -> not (selected owner)
                    | None -> false)
                || (match Map.tryFind name known with
                    | Some definition -> globals definition.Body |> List.exists reaches
                    | None -> false))
        and globals (item: Expr) =
            match item.Form with
            | Form.Global(name, _) -> [ name ]
            | form -> Exprs.children form |> List.collect globals
        reaches start

    /// The postcondition an answer is about, when it is an `ensures` with a `result`.
    let private ensures (modules: Map<ModuleId, Module>) (property: GlobalName) =
        Map.tryFind property.Module modules
        |> Option.bind (fun owner ->
            owner.Conditions
            |> List.tryFind (fun condition ->
                condition.Kind = Ensures
                && condition.Function.Name + "/ensures" + string condition.Number = property.Name))

    let private mark (answer: Answer) (found: string) hint =
        let detail =
            match answer.Diagnostic.Found.IndexOf ": " with
            | -1 -> ""
            | colon -> " (" + answer.Diagnostic.Found.Substring(colon + 2) + ")"
        {
            answer with
                Diagnostic = {
                    answer.Diagnostic with
                        Code = "Q007"
                        Id = answer.Diagnostic.Id.Replace(":Q001:", ":Q007:")
                        Found = found + detail
                        Hint = hint
                }
        }

    let check (modules: Map<ModuleId, Module>) (report: Report) =
        let known = lazy (definitions modules)
        let classify (answer: Answer) =
            let property = answer.Property
            match Map.tryFind property.Module modules with
            | _ when answer.Diagnostic.Code <> "Q001" -> answer
            | Some owner when
                selected owner
                && not (property.Name.Contains '/')
                && known.Value.ContainsKey property
                && not (reachesCode modules known.Value property)
                ->
                mark
                    answer
                    "proved, but it uses no function from src/, so it holds whatever the code does"
                    "Make the check call the code it is about, or remove it."
            | _ ->
                match ensures modules property with
                | Some condition ->
                    match condition.Predicate.Form with
                    | Form.Lambda(parameters, body) when
                        not parameters.IsEmpty && not (usesLocal (List.last parameters).Local body)
                        ->
                        mark
                            answer
                            ("proved, but it never mentions result, so it says nothing about what "
                             + condition.Function.Name
                             + " returns")
                            "State what the function returns using result, or move the condition to requires."
                    | _ -> answer
                | None -> answer
        { report with Answers = report.Answers |> List.map classify }

/// Something to prove: whether cases can only cover a part of its inputs, and which functions it gets to.
type private Wanted = { Name: GlobalName; IsBounded: bool; Reached: Set<GlobalName> }

/// Rules and promises proved by opening calls a step at a time (ChecksOpened), before any case runs.
module private OpenedProofs =
    let private effort, private steps = 2000000, 2

    let private basis steps isInductive =
        let opened: string =
            match steps with
            | 0 -> "in place"
            | 1 -> "1 step"
            | _ -> $"{string<int> steps} steps"
        "all signed 64-bit inputs, and lists and other data of any size; "
        + (if isInductive then "by induction, with calls opened " else "calls opened ")
        + opened

    /// What is proved of the wanted ones, each with what the proof rests on. The modules are those the user wrote.
    /// Without `isLast`, rules without recursion are left to the others, which need no solver for most of them.
    let find environment solverPath (modules: Map<ModuleId, Module>) isLast (wanted: Wanted list) =
        let inputs = proofInputs environment modules Map.empty
        let owner (name: GlobalName) = { name with Name = name.Name.Split('/')[0] }
        let isPromise (name: GlobalName) = name.Name.Contains "/ensures"
        let isKnown item = isPromise item.Name || inputs.Definitions.ContainsKey item.Name
        let wanted = wanted |> List.filter isKnown
        let roots = wanted |> List.map (fun item -> owner item.Name)
        let library = ChecksOpened.library environment.Trusted environment.ForeignTypes inputs.Types modules roots
        let isOurs item = isLast || item.IsBounded || not (Set.isEmpty (Set.intersect library.Recursive item.Reached))
        match List.filter isOurs wanted with
        | [] -> Map.empty
        | ours ->
            let rules = ours |> List.choose (fun item -> Map.tryFind item.Name inputs.Definitions)
            let answers = ChecksOpened.prove solverPath effort steps library modules rules
            let proofs = [
                for item, answer in answers.Promises do
                    let name: string = item.Function.Name
                    { item.Function with Name = $"{name}/ensures{string<int> item.Number}" }, answer
                for rule, answer in answers.Rules do
                    rule.Name, answer
            ]
            proofs
            |> List.choose (fun (name, answer) ->
                match answer with
                | ChecksOpened.Proved(steps, isInductive) -> Some(name, basis steps isInductive)
                | ChecksOpened.Undecided
                | ChecksOpened.Outside _ -> None)
            |> Map.ofList

    let wantedOf (pending: PendingProperty array) = [
        for item in pending -> { Name = item.Definition.Name; IsBounded = item.Plan.Bounded; Reached = item.Reached }
    ]

    /// For a rule that the older prover left open.
    let attempt (preparation: PropertyPreparation) opened (result: Answer) =
        if preparation.Quick || result.Verdict <> Verdict.Unknown || result.Samples = 0 then
            result
        else
            let inputs = preparation.Inputs
            let wanted = { Name = result.Property; IsBounded = false; Reached = Set.empty }
            match Map.tryFind result.Property (opened true [ wanted ]) with
            | Some basis ->
                standingAlone inputs.Modules[result.Property.Module] inputs.Definitions[result.Property] basis
            | None -> result

    /// A rule proved this way rests only on promises proved the same way. So a promise that is still open can't hold it
    /// back. Where the older prover's proof was held back, this one is asked. A function's own `requires` still counts.
    let restore opened (modules: Map<ModuleId, Module>) (before: Answer list) (report: Report) =
        let proofs =
            before
            |> List.filter (fun result -> result.Verdict = Verdict.Proved && not (result.Property.Name.Contains '/'))
            |> List.map (fun result -> result.Property, result)
            |> Map.ofList
        let isHeldBack result = result.Verdict = Verdict.Unknown && proofs.ContainsKey result.Property
        let again =
            [
                for result in report.Answers do
                    if isHeldBack result && not proofs[result.Property].StandsAlone then
                        { Name = result.Property; IsBounded = false; Reached = Set.empty }
            ]
            |> opened
        let restored result =
            if not (isHeldBack result) then
                result
            elif proofs[result.Property].StandsAlone then
                proofs[result.Property]
            else
                match Map.tryFind result.Property again, Map.tryFind result.Property.Module modules with
                | Some basis, Some owner ->
                    Definitions.tryFind owner result.Property
                    |> Option.map (fun definition -> finish (standingAlone owner definition basis))
                    |> Option.defaultValue result
                | _ -> result
        { report with Answers = report.Answers |> List.map restored }

/// After an edit, the answers that it cannot reach are those from before.
module private Standing =
    /// The modules of the packages in which something changed.
    let ours (before: Map<ModuleId, Module>) (after: Map<ModuleId, Module>) =
        let isChanged id owner =
            match Map.tryFind id before with
            | Some earlier -> not (obj.ReferenceEquals(earlier, owner))
            | None -> true
        let packages = after |> Map.filter isChanged |> Map.keys |> Seq.map _.Package |> Set.ofSeq
        before.Keys |> Seq.filter (fun id -> packages.Contains id.Package) |> Set.ofSeq

    /// A thorough proof can use a check as a lemma, which says something about a function that the proved rule does not
    /// name. So thorough answers stand only when none is of that kind and none may still become one.
    let canStand quick (report: Report) =
        quick
        || report.Answers |> List.forall (fun answer -> answer.Lemmas.IsEmpty && answer.Verdict <> Verdict.Unknown)

    /// `found` has the answers about `functions` and the rules of all types. `before` has all from before the edit.
    let join (functions: HashSet<GlobalName>) (before: Report) (found: Report) =
        let renewed = found.Answers |> List.map _.Property |> HashSet
        let isAsked (property: GlobalName) =
            renewed.Contains property || functions.Contains { property with Name = property.Name.Split('/')[0] }
        let standing = before.Answers |> List.filter (fun answer -> not (isAsked answer.Property))
        {
            found with
                Answers = standing @ found.Answers |> List.sortBy _.Property
                Reused = found.Reused + standing.Length
        }

/// Owns cached answers, not generated values or live images. Dependencies are tracked conservatively per core module.
type Checker
    (
        library: Library.Library,
        contents: Map<GlobalName, GlobalName>,
        surroundings: Surroundings,
        ?clock: Elapsed.Elapsed,
        ?patience: float,
        ?after: Checker
    ) =
    let clock = defaultArg clock Elapsed.live
    let solverPath = ChecksZ3.findZ3 surroundings.Z3
    let warmup = ChecksZ3.prepare solverPath
    let trusted =
        supported
        |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)
    /// Core functions that only calculate. A proof may not know what they do, and running them shows it all the same.
    let runnable =
        library.Functions
        |> Map.filter (fun view binding ->
            Map.tryFind view native.Value.Functions = Some binding
            && binding.Needs.IsEmpty
            && binding.Effects.IsEmpty
            // It prints, once for every value that is tried.
            && view <> "Elm.Kernel.Debug.log")
        |> Map.keys
        |> Set.ofSeq
    /// Reviewed core functions that may produce opaque values; anything else that does is not modelled.
    let reviewed =
        library.Functions
        |> Map.keys
        |> Set.ofSeq
        |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)
    let foreignTypes =
        library.Types
        |> Map.toSeq
        |> Seq.choose (fun (name, kind) -> if Map.tryFind name native.Value.Types = Some kind then None else Some name)
        |> Set.ofSeq
        |> Set.union (contents |> Map.keys |> Set.ofSeq)
    let cache = Dictionary<GlobalName, CachedAnswer>()
    /// The last quick answers and the last thorough ones, each with the program they are about.
    let last = Dictionary<bool, struct (Map<ModuleId, Module> * Report)>()
    let mutable judged = 0
    /// The last proof of each rule. With `after` they start as those of another checker, which must not be at work.
    let kept: Dictionary<GlobalName, KeptProof> =
        match after with
        | Some(checker: Checker) ->
            let before: Dictionary<GlobalName, KeptProof> = checker.Kept
            Dictionary(before)
        | None -> Dictionary()
    let environment = {
        Library = library
        Trusted = trusted
        Runnable = runnable
        Reviewed = reviewed
        ForeignTypes = foreignTypes
    }
    member internal _.Kept: Dictionary<GlobalName, KeptProof> = kept
    /// Proofs from an earlier run of the tool. They hold as long as what they rest on is the same.
    member internal _.Remember(before: (GlobalName * KeptProof) list) =
        for name, proof in before do
            kept[name] <- proof
    member internal _.Clock: Elapsed.Elapsed = clock
    member private _.RunCore
        (
            modules: Map<ModuleId, Module>,
            forced: Set<GlobalName>,
            assumptions: Map<GlobalName, Expr>,
            inputRules: Map<Type, Expr list>,
            witnesses: Set<GlobalName>,
            opened: bool -> Wanted list -> Map<GlobalName, string>,
            cache: Dictionary<GlobalName, CachedAnswer>,
            ?quick: bool
        ) : Report =
        let quick, started = defaultArg quick false, clock ()
        let expired () = quick && clock () - started >= Limits.quickMilliseconds
        let solver = solverFor solverPath (defaultArg patience Used.patience) quick
        let inputs = proofInputs environment modules inputRules
        let preparation = {
            Inputs = inputs
            Quick = quick
            Clock = clock
            Expired = expired
            Producers =
                lazy (inputs.Definitions |> Map.filter (fun name _ -> modules[name.Module].Exports.Contains name.Name))
            Assumptions = assumptions
            Witnesses = witnesses
        }
        let answers = AnswerBatch(preparation, cache, kept)
        answers.Prepare forced
        if not quick && answers.Pending.Length > 0 then
            answers.Pending |> OpenedProofs.wantedOf |> opened false |> answers.Accept
        let replayed = ref 0
        let pending = answers.Pending
        if pending.Length > 0 then
            let batch = {
                Preparation = preparation
                Program = prepareReplay preparation pending
                Pending = pending
                WorkCosts = answers.WorkCosts
                Compile = compileReplay library contents
                Surroundings = surroundings
            }
            let request = {
                Inputs = inputs
                Solver = solver
                Clock = clock
                Started = started
                Expired = expired
                Replayed = fun () -> Interlocked.Increment &replayed.contents |> ignore
                Ready = fun () -> ChecksZ3.ready warmup
            }
            executeReplay request batch answers.SaveReached
        let complete =
            completeCoverage inputs
            >> OpenedProofs.attempt preparation opened
            >> tryInduction preparation solver Map.empty
        {
            Answers = answers.SettleAll complete |> withLemmas preparation solver |> List.map finish
            Replayed = replayed.Value
            Reused = answers.Reused
            Notice = ChecksZ3.missingNotice solverPath
        }

    member private this.RunRules
        (
            modules: Map<ModuleId, Module>,
            forced: Set<GlobalName>,
            preconditions: Map<GlobalName, Expr>,
            examples: Set<GlobalName>,
            opened: bool -> Wanted list -> Map<GlobalName, string>,
            cache: Dictionary<GlobalName, CachedAnswer>,
            ?quick: bool
        ) : Report =
        let prepared = ChecksRules.prepareWith forced preconditions modules
        // Replay the real implementation even for contract callers: a failing provider is most useful
        // at the caller's own inputs. Conditional contract answers are resolved afresh below.
        let inputRules = RuleAnswers.inputs prepared.Rules
        let report =
            this.RunCore(
                prepared.Modules,
                prepared.Forced + forced,
                prepared.Assumptions,
                inputRules,
                prepared.Consistency |> Map.keys |> Set.ofSeq |> Set.union examples,
                opened,
                cache,
                ?quick = quick
            )
        RuleAnswers.finish modules prepared report

    /// How many answers were found or looked up in the last run. The others stood, as no change could reach them.
    member internal _.Judged: int = judged
    member this.Run(modules: Map<ModuleId, Module>, ?quick: bool) : Report =
        let quick = defaultArg quick false
        let whole () =
            let report = this.RunAll(modules, cache, quick = quick) |> Vacuity.check modules
            judged <- report.Answers.Length
            report
        let report =
            match last.TryGetValue quick with
            | true, struct (before, report) when Standing.canStand quick report ->
                match Slices.again (Slices.whole (Standing.ours before modules) before) modules with
                | Some(part, functions) ->
                    // What the whole program's answers rest on stays in `cache`, for when all are judged again.
                    let found = this.RunAll(part, Dictionary(), quick = quick) |> Vacuity.check part
                    judged <- found.Answers.Length
                    Standing.join functions report found
                | None -> whole ()
            | _ -> whole ()
        last[quick] <- struct (modules, report)
        report

    member private this.RunAll(modules: Map<ModuleId, Module>, cache, ?quick: bool) : Report =
        let opened = OpenedProofs.find environment solverPath modules
        match modules with
        | _ when ChecksContracts.hasContracts modules ->
            let prepared = ChecksContracts.prepare modules
            let examples = prepared.Consistency |> Map.keys |> Set.ofSeq
            let report =
                this.RunRules(
                    prepared.Modules,
                    prepared.Forced,
                    prepared.Premises,
                    examples,
                    opened,
                    cache,
                    ?quick = quick
                )
            ContractAnswers.finish environment solverPath modules prepared (defaultArg quick false) report
            |> OpenedProofs.restore
                (if quick = Some true then (fun _ -> Map.empty) else opened true)
                modules
                report.Answers
        | _ when ChecksRules.hasRules modules ->
            this.RunRules(modules, Set.empty, Map.empty, Set.empty, opened, cache, ?quick = quick)
            |> withNotices modules
        | _ ->
            this.RunCore(modules, Set.empty, Map.empty, Map.empty, Set.empty, opened, cache, ?quick = quick)
            |> withNotices modules

/// The rules of a program by the names that their answers have, each with the functions of the program it gets to. That
/// a rule gets to a function does not say that it notices a mistake there; mutation testing does.
let rules (functions: Functions.Graph) (modules: Map<ModuleId, Module>) : (GlobalName * Set<GlobalName>) list =
    let found forced ignored prepared (all: Functions.Graph) = [
        for _, definition, _ in selectedProperties prepared forced do
            let name = definition.Name
            if not (Set.contains name ignored || name.Name.EndsWith("/$entry", StringComparison.Ordinal)) then
                // `fill/ensures1` is about `fill`, also where the prover takes its body apart.
                let about = { name with Name = name.Name.Split('/').[0] }
                let reached = all.Reached [ name; about ] |> List.filter functions.Definitions.ContainsKey
                name, Set.remove name (Set.ofList reached)
    ]
    if ChecksContracts.hasContracts modules || ChecksRules.hasRules modules then
        let contracts = ChecksContracts.prepare modules
        let prepared = ChecksRules.prepareWith contracts.Forced contracts.Premises contracts.Modules
        let ignored = Set.ofSeq (Seq.append contracts.Consistency.Keys prepared.Consistency.Keys)
        Functions.Graph(definitionsIn prepared.Modules)
        |> found (prepared.Forced + contracts.Forced) ignored prepared.Modules
    else
        found Set.empty Set.empty modules functions

let text (report: Report) =
    let notice = report.Notice |> Option.map (fun n -> n + "\n") |> Option.defaultValue ""
    notice + (report.Answers |> List.map _.Diagnostic |> Diagnostics.text)
let json lineAt (report: Report) =
    let notice =
        report.Notice
        |> Option.map (fun n -> ",\"notice\":" + System.Text.Json.JsonSerializer.Serialize n)
        |> Option.defaultValue ""
    $"{{\"version\":1{notice},\"diagnostics\":{Diagnostics.jsonArray lineAt (report.Answers |> List.map _.Diagnostic)}}}\n"
