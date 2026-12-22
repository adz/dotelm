/// Boolean-diagram scalar algebra for the shared checked-core translation.
module internal DotElm.Compiler.ChecksSymbolic

open System.Collections.Generic
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.ChecksBits

open DotElm.Compiler.ChecksOutcome

// Diagram variables interleave the bits of each signed 64-bit Elm integer input.
let private integerWidth = 64
let private budgetReason (diagram: Diagram) = Reason.DiagramBudget(diagram.MaximumNodes, diagram.MaximumDecisions)

let private scalarAlgebra (diagram: Diagram) inputWords expired =
    let mutable assumptions = 1
    let unavailable () = raise (ChecksTranslate.Limitation Reason.NeedsExtensionalModel)
    let certainly path condition =
        match diagram.And(path, condition) with
        | 0 -> Some false
        | _ ->
            match diagram.And(path, diagram.Not condition) with
            | 0 -> Some true
            | _ -> None
    let algebra: ChecksTranslate.Algebra<int, int array> = {
        True = 1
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
        // No division circuit: the diagram gives the property to z3, as for any other exhausted budget.
        Divide = fun _ _ -> raise Limit
        Remainder = fun _ _ -> raise Limit
        Modulo = fun _ _ -> raise Limit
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
            | Limit -> Some(budgetReason diagram)
            | _ -> None
    }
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

let solve context maximum (root: Definition) (plan: ChecksInput.Plan) expired =
    let diagram = Diagram(maximum, expired)
    let algebra, assumptions = scalarAlgebra diagram plan.Bits.Length expired
    try
        let question = ChecksTranslate.question algebra context root plan
        match diagram.Model(diagram.And(assumptions (), question.Violation)) with
        | None -> Valid
        | Some model -> Counterexample(modelInputs plan model)
    with
    | ChecksTranslate.Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | Limit -> Incomplete(root.Name, root.Body.Site, budgetReason diagram)
