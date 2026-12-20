/// Boolean-diagram scalar algebra for the shared checked-core translation.
module internal Termacy.Elm.Compiler.ChecksSymbolic

open System.Collections.Generic
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.ChecksBits

type Outcome =
    | Valid
    | Counterexample of int64 array
    | Incomplete of GlobalName * Site * string

// Diagram variables interleave the bits of each signed 64-bit Elm integer input.
let private integerWidth = 64
let private budgetReason = "Boolean diagram work or quick-time budget exhausted (30000 nodes / 120000 cached decisions)"

let private scalarAlgebra (diagram: Diagram) inputWords expired =
    let mutable assumptions = 1
    let unavailable () = raise (ChecksTranslate.Limitation "arbitrary function inputs require the extensional z3 model")
    let certainly path condition =
        if diagram.And(path, condition) = 0 then Some false
        elif diagram.And(path, diagram.Not condition) = 0 then Some true
        else None
    let algebra: ChecksTranslate.Algebra<int, int array> =
        { True = 1
          False = 0
          Integer = ChecksBits.constant
          And = fun left right -> diagram.And(left, right)
          Or = fun left right -> diagram.Or(left, right)
          Not = diagram.Not
          Xor = fun left right -> diagram.Xor(left, right)
          BooleanChoice = fun condition whenTrue whenFalse -> diagram.If(condition, whenTrue, whenFalse)
          IntegerChoice =
            fun condition whenTrue whenFalse ->
                Array.map2 (fun whenTrue whenFalse -> diagram.If(condition, whenTrue, whenFalse)) whenTrue whenFalse
          Add = ChecksBits.add diagram false
          Subtract = ChecksBits.add diagram true
          Multiply = ChecksBits.multiply diagram
          EqualInteger = ChecksBits.equal diagram
          Less = ChecksBits.less diagram
          FreshBoolean = unavailable
          FreshInteger = unavailable
          InputBoolean = diagram.Variable
          InputInteger = fun slot -> Array.init integerWidth (fun bit -> diagram.Variable(bit * inputWords + slot))
          Certainly = certainly
          Assume = fun condition -> assumptions <- diagram.And(assumptions, condition)
          Check = fun () -> if expired () then raise Limit
          LimitReason =
            function
            | Limit -> Some budgetReason
            | _ -> None }
    algebra, fun () -> assumptions

let private modelInputs (plan: ChecksInput.Plan) (model: Dictionary<int, bool>) =
    let bit index =
        match model.TryGetValue index with
        | true, true -> 1UL
        | _ -> 0UL
    plan.Bits
    |> Array.mapi (fun slot isBit ->
        if isBit then
            int64 (bit slot)
        else
            [ 0 .. integerWidth - 1 ]
            |> List.fold (fun value index -> value ||| (bit (index * plan.Bits.Length + slot) <<< index)) 0UL
            |> int64)

let private checkQuestion maximum expired context (root: Definition) (plan: ChecksInput.Plan) =
    let diagram = Diagram(maximum, expired)
    let algebra, assumptions = scalarAlgebra diagram plan.Bits.Length expired
    try
        let question = ChecksTranslate.question algebra context root plan
        match diagram.Model(diagram.And(assumptions (), question.Violation)) with
        | None -> Valid
        | Some model -> Counterexample(modelInputs plan model)
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | Limit -> Incomplete(root.Name, root.Body.Site, budgetReason)

let solveWith inputRules types maximum trusted reviewed opaque definitions root plan expired =
    let context: ChecksTranslate.Context =
        { Definitions = definitions
          Types = types
          Trusted = trusted
          Reviewed = reviewed
          Opaque = opaque
          Contracts = Map.empty
          InputRules = inputRules }
    checkQuestion maximum expired context root plan

let solve maximum trusted reviewed opaque definitions root plan expired =
    solveWith Map.empty Map.empty maximum trusted reviewed opaque definitions root plan expired
