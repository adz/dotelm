/// Boolean-diagram scalar algebra for the shared checked-core translation.
module internal Termacy.Elm.Compiler.ChecksSymbolic

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.ChecksBits

type Outcome =
    | Valid
    | Counterexample of int64 array
    | Incomplete of GlobalName * Site * string

let solveWith
    inputRules
    types
    maximum
    trusted
    reviewed
    opaque
    definitions
    (root: Definition)
    (plan: ChecksInput.Plan)
    expired
    =
    let diagram = Diagram(maximum, expired)
    let mutable assumptions = 1

    let unavailable () =
        raise (ChecksTranslate.Limitation "arbitrary function inputs require the extensional z3 model")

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
          InputInteger = fun slot -> Array.init 64 (fun bit -> diagram.Variable(bit * plan.Bits.Length + slot))
          Certainly =
            fun pathCondition condition ->
                if diagram.And(pathCondition, condition) = 0 then
                    Some false
                elif diagram.And(pathCondition, diagram.Not condition) = 0 then
                    Some true
                else
                    None
          Assume = fun condition -> assumptions <- diagram.And(assumptions, condition)
          Check =
            fun () ->
                if expired () then
                    raise Limit
          LimitReason =
            function
            | Limit ->
                Some "Boolean diagram work or quick-time budget exhausted (30000 nodes / 120000 cached decisions)"
            | _ -> None }

    let context: ChecksTranslate.Context =
        { Definitions = definitions
          Types = types
          Trusted = trusted
          Reviewed = reviewed
          Opaque = opaque
          Contracts = Map.empty
          InputRules = inputRules }

    try
        let question = ChecksTranslate.question algebra context root plan

        match diagram.Model(diagram.And(assumptions, question.Violation)) with
        | None -> Valid
        | Some model ->
            let inputs =
                plan.Bits
                |> Array.mapi (fun slot isBit ->
                    let bit index =
                        match model.TryGetValue index with
                        | true, true -> 1UL
                        | _ -> 0UL

                    if isBit then
                        int64 (bit slot)
                    else
                        [ 0..63 ]
                        |> List.fold
                            (fun value index -> value ||| (bit (index * plan.Bits.Length + slot) <<< index))
                            0UL
                        |> int64)

            Counterexample inputs
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | Limit ->
        Incomplete(
            root.Name,
            root.Body.Site,
            "Boolean diagram work or quick-time budget exhausted (30000 nodes / 120000 cached decisions)"
        )

let solve maximum trusted reviewed opaque definitions root plan expired =
    solveWith Map.empty Map.empty maximum trusted reviewed opaque definitions root plan expired
