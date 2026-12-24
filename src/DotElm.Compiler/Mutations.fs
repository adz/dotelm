/// Deterministic syntax mutations, including proof conditions rather than just executable bodies.
module DotElm.Compiler.Mutations

open System
open System.Security.Cryptography
open System.Text
open DotElm.Compiler

type Change = { Kind: string; Line: int; Column: int; Before: string; After: string; Source: string }
type Observation = {
    Tier: string
    Property: string
    Verdict: string
    Trials: int
    Failure: string option
    Counterexample: string
    Reproduced: bool option
    Problem: string
}

let rec private mapExpression transform (expression: Located<Expression>) =
    let descend = mapExpression transform
    let fields =
        List.map (fun field -> { field with Value = { field.Value with Expression = descend field.Value.Expression } })
    let form =
        match expression.Value with
        | TupleExpression items -> TupleExpression(List.map descend items)
        | ListExpression items -> ListExpression(List.map descend items)
        | RecordExpression items -> RecordExpression(fields items)
        | RecordUpdate(name, items) -> RecordUpdate(name, fields items)
        | FieldAccess(record, field) -> FieldAccess(descend record, field)
        | Application(head, arguments) -> Application(descend head, List.map descend arguments)
        | OperatorChain(first, rest) ->
            OperatorChain(descend first, rest |> List.map (fun (operator, value) -> operator, descend value))
        | Negation value -> Negation(descend value)
        | IfExpression(condition, whenTrue, whenFalse) ->
            IfExpression(descend condition, descend whenTrue, descend whenFalse)
        | Lambda(arguments, body) -> Lambda(arguments, descend body)
        | LetExpression(declarations, body) ->
            LetExpression(List.map (mapDeclaration transform) declarations, descend body)
        | CaseExpression(subject, branches) ->
            CaseExpression(
                descend subject,
                branches
                |> List.map (fun branch -> {
                    branch with
                        Value = { branch.Value with Body = descend branch.Value.Body }
                })
            )
        | unchanged -> unchanged
    transform { expression with Value = form }
and private mapDeclaration transform (declaration: Located<Declaration>) =
    let descend = mapExpression transform
    let form =
        match declaration.Value with
        | ValueDeclaration(head, body) -> ValueDeclaration(head, descend body)
        | ConditionedValue(head, conditions, body) ->
            ConditionedValue(
                head,
                conditions
                |> List.map (fun condition -> {
                    condition with
                        Value = { condition.Value with Body = descend condition.Value.Body }
                }),
                descend body
            )
        | InvariantDeclaration(name, argument, body) -> InvariantDeclaration(name, argument, descend body)
        | unchanged -> unchanged
    { declaration with Value = form }

let private comparisons = [ "<"; "<="; ">"; ">="; "=="; "/=" ]

let private literalBounds expression =
    match expression with
    | NumberLiteral(Integer number) ->
        [ -1I; 1I ] |> List.map (fun difference -> "literal-bound", NumberLiteral(Integer(number + difference)))
    | _ -> []

/// Replaces one operator of a chain by each of its alternatives.
let private operatorSwaps first (rest: (Located<string> * Located<Expression>) list) index =
    let operator, operand = rest[index]
    let kind, alternatives =
        match operator.Value with
        | "&&" -> "boolean-swap", [ "||" ]
        | "||" -> "boolean-swap", [ "&&" ]
        | "+" -> "arithmetic-swap", [ "-" ]
        | "-" -> "arithmetic-swap", [ "+" ]
        | comparison when List.contains comparison comparisons ->
            "comparison", comparisons |> List.filter ((<>) comparison)
        | _ -> "", []
    let swapped alternative =
        rest
        |> List.mapi (fun position pair ->
            if position = index then { operator with Value = alternative }, operand else pair)
    alternatives |> List.map (fun alternative -> kind, OperatorChain(first, swapped alternative))

/// Keeps one side of an `&&`, or moves a sum or difference by one.
let private operatorDrops
    (whole: Located<Expression>)
    first
    (rest: (Located<string> * Located<Expression>) list)
    index
    =
    let operator, operand = rest[index]
    match operator.Value with
    | "&&" ->
        let left = if index = 0 then first.Value else OperatorChain(first, List.take index rest)
        let right =
            if index = rest.Length - 1 then operand.Value else OperatorChain(operand, List.skip (index + 1) rest)
        [ "drop-conjunct", left; "drop-conjunct", right ]
    | "+"
    | "-" ->
        [ -1I; 1I ]
        |> List.map (fun difference ->
            let literal = { operand with Value = NumberLiteral(Integer difference) }
            "arithmetic-bound", OperatorChain(whole, [ { operator with Value = "+" }, literal ]))
    | _ -> []

let private operatorChanges (whole: Located<Expression>) =
    match whole.Value with
    | OperatorChain(first, rest) ->
        let each =
            [ 0 .. rest.Length - 1 ]
            |> List.collect (fun index -> operatorSwaps first rest index @ operatorDrops whole first rest index)
        let falseValue = { whole with Value = Reference { Range = whole.Range; Value = [ "False" ] } }
        match rest with
        | [ operator, _ ] when List.contains operator.Value comparisons ->
            each @ [ "add-conjunct", OperatorChain(whole, [ { operator with Value = "&&" }, falseValue ]) ]
        | _ -> each
    | _ -> []

let private branchChanges expression =
    match expression with
    | IfExpression(condition, whenTrue, whenFalse) -> [
        "branch-swap", IfExpression(condition, whenFalse, whenTrue)
        "remove-guard", whenTrue.Value
      ]
    | _ -> []

let private swapped (items: 'item list) first second =
    items
    |> List.mapi (fun index item ->
        if index = first then items[second]
        elif index = second then items[first]
        else item)

let private pairs count = [
    for first in 0 .. count - 1 do
        for second in 0 .. count - 1 do
            if first <> second then yield first, second
]

let private argumentSwaps expression =
    match expression with
    | Application(head, arguments) ->
        pairs arguments.Length
        |> List.filter (fun (first, second) -> first < second)
        |> List.map (fun (first, second) -> "argument-swap", Application(head, swapped arguments first second))
    | _ -> []

let private handlesFailure (branch: Located<CaseBranch>) =
    match branch.Value.Pattern.Value with
    | ConstructorPattern(name, _) -> List.contains (List.last name.Value) [ "Nothing"; "Err" ]
    | _ -> false

let private caseChanges expression =
    match expression with
    | CaseExpression(subject, branches) ->
        let replaced index other =
            branches
            |> List.mapi (fun position branch ->
                if position = index then
                    { branch with Value = { branch.Value with Body = branches[other].Value.Body } }
                else
                    branch)
        let results =
            pairs branches.Length
            |> List.map (fun (index, other) -> "case-result", CaseExpression(subject, replaced index other))
        let removed =
            if List.exists handlesFailure branches then
                branches |> List.map (fun branch -> "remove-error-check", branch.Value.Body.Value)
            else
                []
        results @ removed
    | _ -> []

let private fieldChanges expression =
    match expression with
    | RecordUpdate(name, fields) ->
        let replaced index other =
            fields
            |> List.mapi (fun position field ->
                if position = index then
                    { field with Value = { field.Value with Expression = fields[other].Value.Expression } }
                else
                    field)
        pairs fields.Length |> List.map (fun (index, other) -> "record-field", RecordUpdate(name, replaced index other))
    | _ -> []

/// Every change of one expression, as a mutation kind and the expression that replaces it.
let private changesOf (expression: Located<Expression>) =
    operatorChanges expression
    @ ([ literalBounds; branchChanges; argumentSwaps; caseChanges; fieldChanges ]
       |> List.collect (fun kind -> kind expression.Value))

/// A change that has not been written out. Doing that prints and reads the whole module, so only the ones that are
/// tried are made. Nothing comes of it when the changed module cannot be read.
type Possible = {
    Kind: string
    Range: SourceRange
    /// The part of the module that it is in, as in `Candidates.Parts`.
    Part: string
    Make: unit -> Change option
}

type Candidates = {
    /// One for each function, rule and type, which is another one as soon as its text is.
    Parts: Set<string>
    /// Every change that the module could get, apart from those in parts to pass over. Two may write the same source.
    Possible: Possible list
}

let private make (tree: Module) (expression: Located<Expression>) kind replacement () =
    let replace (candidate: Located<Expression>) =
        if candidate.Range = expression.Range then { candidate with Value = replacement } else candidate
    let changed =
        { tree with Declarations = List.map (mapDeclaration replace) tree.Declarations } |> Printer.printModule
    if Result.isOk (Parser.parseModule changed) then
        Some {
            Change.Kind = kind
            Line = expression.Range.Start.Line
            Column = expression.Range.Start.Column
            Before = Printer.printExpression expression
            After = Printer.printExpression { expression with Value = replacement }
            Source = changed
        }
    else
        None

let private partOf (path: string) (source: string) (declaration: Located<Declaration>) =
    let from, until = declaration.Range.Start.Offset, declaration.Range.End.Offset
    let text = path + "\n" + source.Substring(from, until - from)
    Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes text), 0, 16)

/// What can be changed in the module at this path, apart from the parts to pass over.
let find (path: string) (passOver: Set<string>) (source: string) : Candidates =
    match Parser.parseModule source with
    | Error _ -> { Parts = Set.empty; Possible = [] }
    | Ok tree ->
        let found = ResizeArray<Possible>()
        let parts = tree.Declarations |> List.map (partOf path source)
        for part, declaration in List.zip parts tree.Declarations do
            let visit (expression: Located<Expression>) =
                for kind, replacement in changesOf expression do
                    found.Add {
                        Kind = kind
                        Range = expression.Range
                        Part = part
                        Make = make tree expression kind replacement
                    }
                expression
            if not (passOver.Contains part) then mapDeclaration visit declaration |> ignore
        { Parts = Set.ofList parts; Possible = List.ofSeq found }

let possible (source: string) : Possible list = (find "" Set.empty source).Possible

let generate (source: string) : Change list = possible source |> List.choose _.Make() |> List.distinctBy _.Source

let spread projectName seed maximum (items: ('project * Possible) list) =
    let random = Axial.Random.seeded seed
    let groups =
        items
        |> List.groupBy (fun (_, change: Possible) -> change.Kind)
        |> List.sortBy fst
        |> List.map (fun (_, changes) ->
            let projects =
                changes
                |> List.groupBy (fst >> projectName)
                |> List.sortBy fst
                |> List.map (fun (_, changes) -> changes |> List.sortBy (fun _ -> random.Next()) |> Array.ofList)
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
