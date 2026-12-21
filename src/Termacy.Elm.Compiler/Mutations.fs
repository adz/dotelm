/// Deterministic syntax mutations, including proof conditions rather than just executable bodies.
module Termacy.Elm.Compiler.Mutations

open System
open Termacy.Elm.Compiler

type Change = { Kind: string; Line: int; Column: int; Before: string; After: string; Source: string }
type Observation = { Tier: string; Property: string; Verdict: string; Trials: int; Failure: string option; Counterexample: string; Reproduced: bool option; Problem: string }

let rec private mapExpression transform (expression: Located<Expression>) =
    let descend = mapExpression transform
    let fields = List.map (fun field -> { field with Value = { field.Value with Expression = descend field.Value.Expression } })
    let form =
        match expression.Value with
        | TupleExpression items -> TupleExpression(List.map descend items)
        | ListExpression items -> ListExpression(List.map descend items)
        | RecordExpression items -> RecordExpression(fields items)
        | RecordUpdate(name, items) -> RecordUpdate(name, fields items)
        | FieldAccess(record, field) -> FieldAccess(descend record, field)
        | Application(head, arguments) -> Application(descend head, List.map descend arguments)
        | OperatorChain(first, rest) -> OperatorChain(descend first, rest |> List.map (fun (operator, value) -> operator, descend value))
        | Negation value -> Negation(descend value)
        | IfExpression(condition, whenTrue, whenFalse) -> IfExpression(descend condition, descend whenTrue, descend whenFalse)
        | Lambda(arguments, body) -> Lambda(arguments, descend body)
        | LetExpression(declarations, body) -> LetExpression(List.map (mapDeclaration transform) declarations, descend body)
        | CaseExpression(subject, branches) ->
            CaseExpression(descend subject, branches |> List.map (fun branch -> { branch with Value = { branch.Value with Body = descend branch.Value.Body } }))
        | unchanged -> unchanged
    transform { expression with Value = form }
and private mapDeclaration transform (declaration: Located<Declaration>) =
    let descend = mapExpression transform
    let form =
        match declaration.Value with
        | ValueDeclaration(head, body) -> ValueDeclaration(head, descend body)
        | ConditionedValue(head, conditions, body) ->
            ConditionedValue(head, conditions |> List.map (fun condition -> { condition with Value = { condition.Value with Body = descend condition.Value.Body } }), descend body)
        | InvariantDeclaration(name, argument, body) -> InvariantDeclaration(name, argument, descend body)
        | unchanged -> unchanged
    { declaration with Value = form }

let generate (source: string) =
    match Parser.parseModule source with
    | Error _ -> []
    | Ok tree ->
        let changes = ResizeArray<Change>()
        let original = Printer.printModule tree
        let difference (changed: string) =
            let mutable prefix = 0
            while prefix < min original.Length changed.Length && original[prefix] = changed[prefix] do prefix <- prefix + 1
            let mutable suffix = 0
            while suffix < min original.Length changed.Length - prefix && original[original.Length - suffix - 1] = changed[changed.Length - suffix - 1] do suffix <- suffix + 1
            original.Substring(prefix, original.Length - prefix - suffix), changed.Substring(prefix, changed.Length - prefix - suffix)
        let visit (expression: Located<Expression>) =
            let add kind replacement =
                let replace (candidate: Located<Expression>) = if candidate.Range = expression.Range then { candidate with Value = replacement } else candidate
                let changed = { tree with Declarations = List.map (mapDeclaration replace) tree.Declarations } |> Printer.printModule
                match Parser.parseModule changed with
                | Error _ -> ()
                | Ok _ ->
                    let before, after = difference changed
                    changes.Add { Kind = kind; Line = expression.Range.Start.Line; Column = expression.Range.Start.Column; Before = before; After = after; Source = changed }
            match expression.Value with
            | NumberLiteral(Integer number) ->
                for difference in [ -1I; 1I ] do add "literal-bound" (NumberLiteral(Integer(number + difference)))
            | OperatorChain(first, rest) ->
                for index in 0 .. rest.Length - 1 do
                    let operator, operand = rest[index]
                    let alternatives =
                        match operator.Value with
                        | "<" | "<=" | ">" | ">=" | "==" | "/=" -> [ "<"; "<="; ">"; ">="; "=="; "/=" ] |> List.filter ((<>) operator.Value)
                        | "&&" -> [ "||" ]
                        | "||" -> [ "&&" ]
                        | "+" -> [ "-" ]
                        | "-" -> [ "+" ]
                        | _ -> []
                    for alternative in alternatives do
                        let kind = if operator.Value = "&&" || operator.Value = "||" then "boolean-swap" elif operator.Value = "+" || operator.Value = "-" then "arithmetic-swap" else "comparison"
                        add kind (OperatorChain(first, rest |> List.mapi (fun position pair -> if position = index then { operator with Value = alternative }, operand else pair)))
                    if operator.Value = "&&" then
                        let left = if index = 0 then first.Value else OperatorChain(first, List.take index rest)
                        let right = if index = rest.Length - 1 then operand.Value else OperatorChain(operand, List.skip (index + 1) rest)
                        add "drop-conjunct" left
                        add "drop-conjunct" right
                    if operator.Value = "+" || operator.Value = "-" then
                        for difference in [ -1I; 1I ] do
                            let literal = { operand with Value = NumberLiteral(Integer difference) }
                            add "arithmetic-bound" (OperatorChain(expression, [ { operator with Value = "+" }, literal ]))
                if rest.Length = 1 && List.contains (fst rest.Head).Value [ "<"; "<="; ">"; ">="; "=="; "/=" ] then
                    add "add-conjunct" (OperatorChain(expression, [ { fst rest.Head with Value = "&&" }, { expression with Value = Reference { Range = expression.Range; Value = [ "False" ] } } ]))
            | IfExpression(_, whenTrue, whenFalse) ->
                match expression.Value with
                | IfExpression(condition, _, _) -> add "branch-swap" (IfExpression(condition, whenFalse, whenTrue))
                | _ -> ()
                add "remove-guard" whenTrue.Value
            | Application(head, arguments) ->
                for first in 0 .. arguments.Length - 1 do
                    for second in first + 1 .. arguments.Length - 1 do
                        let swapped = arguments |> List.mapi (fun index argument -> if index = first then arguments[second] elif index = second then arguments[first] else argument)
                        add "argument-swap" (Application(head, swapped))
            | CaseExpression(subject, branches) ->
                for index in 0 .. branches.Length - 1 do
                    for other in 0 .. branches.Length - 1 do
                        if index <> other then
                            let replaced = branches |> List.mapi (fun position branch -> if position = index then { branch with Value = { branch.Value with Body = branches[other].Value.Body } } else branch)
                            add "case-result" (CaseExpression(subject, replaced))
                if branches |> List.exists (fun branch -> match branch.Value.Pattern.Value with ConstructorPattern(name, _) -> List.contains (List.last name.Value) [ "Nothing"; "Err" ] | _ -> false) then
                    for branch in branches do add "remove-error-check" branch.Value.Body.Value
            | RecordUpdate(name, fields) ->
                for index in 0 .. fields.Length - 1 do
                    for other in 0 .. fields.Length - 1 do
                        if index <> other then
                            let replaced = fields |> List.mapi (fun position field -> if position = index then { field with Value = { field.Value with Expression = fields[other].Value.Expression } } else field)
                            add "record-field" (RecordUpdate(name, replaced))
            | _ -> ()
            expression
        tree.Declarations |> List.iter (mapDeclaration visit >> ignore)
        changes |> Seq.distinctBy _.Source |> List.ofSeq

let spread projectName seed maximum (items: ('project * Change) list) =
    let random = Random seed
    let groups =
        items
        |> List.groupBy (fun (_, change) -> change.Kind)
        |> List.sortBy fst
        |> List.map (fun (_, changes) ->
            let projects = changes |> List.groupBy (fst >> projectName) |> List.sortBy fst |> List.map (fun (_, changes) -> changes |> List.sortBy (fun _ -> random.Next()) |> Array.ofList)
            [|
                for round in 0 .. (projects |> List.map Array.length |> List.max) - 1 do
                    for project in projects do
                        if round < project.Length then yield project[round]
            |])
    [
        let mutable round = 0
        let mutable count = 0
        while count < maximum && (groups |> List.exists (fun group -> group.Length > round)) do
            for group in groups do
                if count < maximum && round < group.Length then
                    count <- count + 1
                    yield group[round]
            round <- round + 1
    ]
