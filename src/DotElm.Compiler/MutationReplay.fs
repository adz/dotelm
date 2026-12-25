/// An independent compiled oracle for proof answers and changes in observable values.
module internal DotElm.Compiler.MutationReplay

open System
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate

open DotElm.Compiler.Mutations
open DotElm.Programs

let prepare modules =
    let contracts = ChecksContracts.prepare modules
    let rules = ChecksRules.prepareWith contracts.Forced contracts.Premises contracts.Modules
    contracts, rules

let private fitsWord (number: bigint) = number >= bigint Int64.MinValue && number <= bigint Int64.MaxValue

/// The whole numbers in the code that a definition reaches, nearest first. Behaviour changes at them.
let private numbersIn (definitions: Map<GlobalName, Definition>) (root: Definition) =
    let seen = System.Collections.Generic.HashSet<GlobalName>()
    let rec find (expression: Expr) = seq {
        match expression.Form with
        | Form.Constant(Constant.Number(Integer number)) when fitsWord number -> int64 number
        | Form.Global(name, _) when seen.Add name ->
            match Map.tryFind name definitions with
            | Some definition -> yield! find definition.Body
            | None -> ()
        | form -> yield! Seq.collect find (Exprs.children form)
    }
    find root.Body |> Seq.distinct |> Seq.truncate 16 |> Array.ofSeq

let private inputs (plan: ChecksInput.Plan) numbers seed = seq {
    let edges =
        Array.append [| 0L; 1L; -1L; Int64.MinValue; Int64.MaxValue; 2L; -2L; 10L; -10L; 11L; -11L |] numbers
        |> Array.distinct
    let random = Axial.Random.seeded seed
    for round in 0..255 do
        yield ChecksInput.sample plan round random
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
            yield
                domains
                |> Array.map (fun domain ->
                    let value = domain[int (remaining % int64 domain.Length)]
                    remaining <- remaining / int64 domain.Length
                    value)
}

/// The word for a counterexample's literal value, when the shape is one input word: None when it is not such a shape.
let private literalWord (shape: ChecksInput.Shape) (syntax: Expression) : (int * int64) option option =
    match shape.Form, syntax with
    | ChecksInput.Whole index, NumberLiteral(Integer number) ->
        Some(if fitsWord number then Some(index, int64 number) else None)
    | ChecksInput.Whole index, Negation { Value = NumberLiteral(Integer number) } ->
        Some(if fitsWord -number then Some(index, int64 -number) else None)
    | ChecksInput.Bit index, Reference name when name.Value = [ "True" ] || name.Value = [ "False" ] ->
        Some(Some(index, (if name.Value = [ "True" ] then 1L else 0L)))
    | ChecksInput.Text index, StringLiteral text when Array.contains text ChecksInput.words ->
        Some(Some(index, int64 (Array.IndexOf(ChecksInput.words, text))))
    | (ChecksInput.Whole _ | ChecksInput.Bit _ | ChecksInput.Text _), _ -> Some None
    | _ -> None

let private constructorArguments name (syntax: Expression) =
    match syntax with
    | Reference reference when List.last reference.Value = name -> Some []
    | Application({ Value = Reference reference }, arguments) when List.last reference.Value = name -> Some arguments
    | _ -> None

/// Writes the input words that make the sampler produce this value; false when no words do.
let rec private encode (values: int64 array) (shape: ChecksInput.Shape) (syntax: Located<Expression>) =
    let each = encode values
    let many (shapes: ChecksInput.Shape list) expressions =
        shapes.Length = List.length expressions && List.forall2 each shapes expressions
    let attempt shape =
        let saved = Array.copy values
        each shape syntax
        || (Array.blit saved 0 values 0 values.Length
            false)
    match literalWord shape syntax.Value with
    | Some(Some(index, word)) ->
        values[index] <- word
        true
    | Some None -> false
    | None ->
        match shape.Form, syntax.Value with
        | ChecksInput.Unit, UnitExpression -> true
        | ChecksInput.Tuple shapes, TupleExpression expressions -> many shapes expressions
        | ChecksInput.Record shapes, RecordExpression fields ->
            shapes
            |> List.forall (fun (name, shape) ->
                fields
                |> List.tryFind (fun field -> field.Value.Name.Value = name)
                |> Option.exists (fun field -> each shape field.Value.Expression))
        | ChecksInput.Nil, ListExpression [] -> true
        | ChecksInput.Cons(head, tail), ListExpression(first :: rest) ->
            each head first && each tail { syntax with Value = ListExpression rest }
        | ChecksInput.Case(constructor, _, shapes), value ->
            constructorArguments constructor.Name value |> Option.exists (many shapes)
        | ChecksInput.Call(name, shapes), value -> constructorArguments name.Name value |> Option.exists (many shapes)
        | ChecksInput.Select(index, whenFalse, whenTrue), _ ->
            let chosen =
                if attempt whenFalse then Some 0L
                elif attempt whenTrue then Some 1L
                else None
            chosen |> Option.iter (fun word -> values[index] <- word)
            chosen.IsSome
        | ChecksInput.Pick(index, shapes), _ ->
            let choice = int values[index]
            choice >= 0 && choice < shapes.Length && each shapes[choice] syntax
        | ChecksInput.Function(keys, whenTrue, whenFalse),
          Lambda(_, { Value = IfExpression({ Value = OperatorChain(_, [ _, key ]) }, yes, no) }) ->
            let keyExpressions =
                match key.Value with
                | TupleExpression items -> items
                | _ -> [ key ]
            many keys keyExpressions && each whenTrue yes && each whenFalse no
        | _ -> false

/// The input words for a counterexample as the prover printed it, so it can be replayed in compiled code.
let counterexampleWords (plan: ChecksInput.Plan) text =
    let values = Array.zeroCreate plan.Bits.Length
    match Parser.parseModule ("module Replay exposing (..)\nvalue = replay " + text) with
    | Ok tree ->
        match tree.Declarations.Head.Value with
        | ValueDeclaration(_, { Value = Application(_, expressions) }) when
            List.length expressions = plan.Arguments.Length
            ->
            [ 0 .. max 0 (plan.Sizes.Length - 1) ]
            |> List.tryPick (fun variant ->
                Array.Clear values
                if plan.Sizes.Length > 0 then values[0] <- int64 variant
                if List.forall2 (encode values) plan.Arguments expressions then Some(Array.copy values) else None)
        | _ -> None
    | Error _ -> None

/// What every property may assume: its own premise (the rules of its inputs, by property) and the rules on values
/// that input functions return.
type Assumed = { Premises: Map<GlobalName, Expr>; Inputs: Map<Type, Expr list> }

let assumed (rules: ChecksRules.Prepared) = {
    Premises = rules.Assumptions
    Inputs = Checks.RuleAnswers.inputs rules.Rules
}

type private Finding = { Trials: int; Failure: string option; Reproduced: bool option; Problem: string }
let private nothing = { Trials = 0; Failure = None; Reproduced = None; Problem = "" }

/// Compiles the property with a bridge that takes input words, as the checker's own replay does.
/// Inputs that break their own assumptions, or fault while those are checked, are discarded by a guard, as the
/// checker's replay does: such an input is not a counterexample to anything.
let private compile
    library
    contents
    (assumed: Assumed)
    (prepared: Map<ModuleId, Module>)
    (definition: Definition)
    plan
    =
    let rec unused name =
        let bridge = { Package = "app"; Name = [ name ] }
        if prepared.ContainsKey bridge then unused (name + "_") else bridge
    let bridge = unused "MutationReplay"
    let template = prepared[definition.Name.Module]
    let readers = ChecksReading.Readers(bridge, [ plan ])
    let wrapper = Checks.wrapper readers bridge 0 definition plan
    let premise = Map.tryFind definition.Name assumed.Premises
    let guards =
        if premise.IsNone && (ChecksInput.functionRuleOutputs assumed.Inputs plan).IsEmpty then
            []
        else
            [ Checks.eligibility readers wrapper plan premise assumed.Inputs ]
    let adapter = {
        template with
            Id = bridge
            Path = "mutation"
            Conditions = []
            Invariants = []
            Types = []
            Definitions = [
                if not readers.Definitions.IsEmpty then true, readers.Definitions
                false, wrapper :: guards
            ]
            Exports = Set.ofList (wrapper.Name.Name :: List.map (fun (guard: Definition) -> guard.Name.Name) guards)
    }
    try
        let roots = wrapper.Name :: List.map (fun (guard: Definition) -> guard.Name) guards
        Emit.run "MutationReplay" library contents (prepared.Add(bridge, adapter)) roots None
        |> Result.mapError (String.concat "; ")
        |> Result.map (fun image -> image, bridge.Name.Head, wrapper.Name.Name, readers.Numbers plan)
    with error ->
        Error error.Message

/// Runs the reported counterexample, then searches edge and random inputs for a failure.
let private replay
    (attempt: int64 array -> Result<string option, string>)
    (answer: Checks.Answer)
    arguments
    plan
    numbers
    seed
    =
    let reproduced =
        if answer.Verdict <> Checks.Verdict.Refuted then
            Ok None
        else
            let words =
                if List.isEmpty arguments then
                    Some [||]
                else
                    answer.Counterexample |> Option.bind (counterexampleWords plan)
            match words with
            | None -> Error "counterexample encoding unavailable"
            | Some words ->
                let reproduces = Option.exists (fun reason -> reason <> ChecksReplay.discarded)
                attempt words |> Result.map (reproduces >> Some)
    let start =
        match reproduced with
        | Ok result -> { nothing with Reproduced = result }
        | Error reason -> { nothing with Problem = reason }
    use iterator = (inputs plan numbers seed |> Seq.distinct).GetEnumerator()
    let rec search (finding: Finding) =
        if not (iterator.MoveNext()) then
            finding
        else
            let finding = { finding with Trials = finding.Trials + 1 }
            match attempt iterator.Current with
            | Error reason -> { finding with Problem = reason }
            | Ok(Some reason) when reason = ChecksReplay.discarded -> search finding
            | Ok(Some reason) -> { finding with Failure = Some(ChecksInput.show plan iterator.Current + ": " + reason) }
            | Ok None -> search finding
    search start

let private examine library contents assumed prepared definitions types (answer: Checks.Answer) seed surroundings =
    match Map.tryFind answer.Property definitions with
    | None -> { nothing with Problem = "no executable obligation" }
    | Some(definition: Definition) ->
        let arguments, _ = Arrows.split definition.Body.Type
        match ChecksInput.makeSampledWithin types (fun () -> definitions) arguments 4 with
        | Error reason -> { nothing with Problem = reason }
        | Ok plan ->
            match compile library contents assumed prepared definition plan with
            | Error reason -> { nothing with Problem = reason }
            | Ok(image, home, name, numbers) ->
                use worker = ChecksReplay.startWorker image home 1000 surroundings
                replay
                    (numbers >> ChecksReplay.Client(worker, name, 1000).Attempt)
                    answer
                    arguments
                    plan
                    (numbersIn definitions definition)
                    seed

let private nameOf (answer: Checks.Answer) = String.concat "." (answer.Property.Module.Name @ [ answer.Property.Name ])

/// The same answer about the same code is given the same inputs, so what was seen of it still holds.
let seenBefore (before: Observation list) (answer: Checks.Answer) =
    before
    |> List.tryFind (fun seen ->
        seen.Property = nameOf answer
        && seen.Verdict = string answer.Verdict
        && seen.Counterexample = defaultArg answer.Counterexample "")

/// Checks every decided answer against compiled code: a proved property must not fail, a counterexample must reproduce.
let inspect library contents assumed (prepared: Map<ModuleId, Module>) (report: Checks.Report) seed tier surroundings =
    let definitions =
        prepared
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let types =
        prepared
        |> Map.values
        |> Seq.collect _.Types
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let observe (answer: Checks.Answer) =
        let finding = examine library contents assumed prepared definitions types answer seed surroundings
        {
            Tier = tier
            Property = nameOf answer
            Verdict = string answer.Verdict
            Trials = finding.Trials
            Failure = finding.Failure
            Counterexample = defaultArg answer.Counterexample ""
            Reproduced = finding.Reproduced
            Problem = finding.Problem
        }
    let decided = report.Answers |> List.filter (fun answer -> answer.Verdict <> Checks.Verdict.Unknown) |> Array.ofList
    // Each answer has a process of its own. With more of them at once, some would start too slowly.
    decided |> OwnThreads.map (OwnThreads.perProcessor (min 4)) observe |> List.ofArray

let audit library contents modules report seed tier surroundings =
    let _, rules = prepare modules
    inspect library contents (assumed rules) rules.Modules report seed tier surroundings

/// The answers without running them: the prover saw each counterexample fail in compiled code before it gave it.
let trusted (report: Checks.Report) tier = [
    for answer in report.Answers do
        if answer.Verdict <> Checks.Verdict.Unknown then
            {
                Tier = tier
                Property = nameOf answer
                Verdict = string answer.Verdict
                Trials = 0
                Failure = None
                Counterexample = defaultArg answer.Counterexample ""
                Reproduced = if answer.Verdict = Checks.Verdict.Refuted then Some true else None
                Problem = ""
            }
]
