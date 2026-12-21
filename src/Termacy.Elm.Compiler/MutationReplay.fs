/// An independent compiled oracle for proof answers and changes in observable values.
module internal Termacy.Elm.Compiler.MutationReplay

open System
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate

open Termacy.Elm.Compiler.Mutations

let prepare modules =
    let contracts = ChecksContracts.prepare modules
    let rules = ChecksRules.prepareWith contracts.Forced contracts.Premises contracts.Modules
    contracts, rules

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
            yield domains |> Array.map (fun domain ->
                let value = domain[int (remaining % int64 domain.Length)]
                remaining <- remaining / int64 domain.Length
                value)
}

let counterexampleWords (plan: ChecksInput.Plan) text =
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

let inspect library contents prepared (report: Checks.Report) seed tier =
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
                        let rec unused name =
                            let bridge = { Package = "app"; Name = [ name ] }
                            if prepared.ContainsKey bridge then unused (name + "_") else bridge
                        let bridge = unused "MutationReplay"
                        let wrapper = Checks.wrapper bridge 0 prepared[definition.Name.Module] definition plan
                        let template = prepared[definition.Name.Module]
                        let adapter = { template with Id = bridge; Path = "mutation"; Conditions = []; Invariants = []; Types = []; Definitions = [ false, [ wrapper ] ]; Exports = Set.singleton wrapper.Name.Name }
                        let image =
                            try Emit.run "MutationReplay" library contents (prepared.Add(bridge, adapter)) [ wrapper.Name ] None
                            with error -> Error [ error.Message ]
                        match image with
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
                                    failure <- Some(ChecksInput.show plan iterator.Current + ": " + reason)
                                    running <- false
                                | Ok None -> ()
                yield { Tier = tier; Property = String.concat "." (answer.Property.Module.Name @ [ answer.Property.Name ]); Verdict = string answer.Verdict; Trials = trials; Failure = failure; Counterexample = defaultArg answer.Counterexample ""; Reproduced = reproduced; Problem = problem }
    ]

let audit library contents modules report seed tier =
    let _, rules = prepare modules
    inspect library contents rules.Modules report seed tier
