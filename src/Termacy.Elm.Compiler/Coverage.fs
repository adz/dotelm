/// Finds cases that no branch handles, and branches that can never be chosen.
module internal Termacy.Elm.Compiler.Checking.Coverage

open System
open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

[<RequireQualifiedAccess>]
type private Head =
    | Tuple of int
    | Nil
    | Cons
    | Case of typeName: GlobalName * index: int * name: string * arity: int
    | Literal of Literal

let private arity head =
    match head with
    | Head.Tuple count
    | Head.Case(_, _, _, count) -> count
    | Head.Cons -> 2
    | Head.Nil
    | Head.Literal _ -> 0

/// A part of a row: anything at all, or a pattern that is looked into only when its column is reached.
[<RequireQualifiedAccess>]
type private Part =
    | Any
    | Shape of Pattern<Type>

let rec private headOf part =
    match part with
    | Part.Any -> None
    | Part.Shape pattern ->
        match pattern.Form with
        | PatternForm.Bind _
        | PatternForm.Wildcard
        | PatternForm.Record _
        | PatternForm.Unit
        | PatternForm.Broken _ -> None
        | PatternForm.Alias(inner, _) -> headOf (Part.Shape inner)
        | PatternForm.Literal value -> Some(Head.Literal value, [])
        | PatternForm.Tuple items -> Some(Head.Tuple items.Length, List.map Part.Shape items)
        | PatternForm.Nil -> Some(Head.Nil, [])
        | PatternForm.Cons(head, tail) -> Some(Head.Cons, [ Part.Shape head; Part.Shape tail ])
        | PatternForm.Constructor(info, items) ->
            match info.Kind with
            | ValueKind.Constructor(owner, index) ->
                Some(Head.Case(owner, index, info.Name.Name, items.Length), List.map Part.Shape items)
            | kind -> invalidOp $"{kind} cannot be a pattern"

let private anything count = List.replicate count Part.Any

/// The rows that still apply once the first column is known to have this head, with its parts as new columns.
let private specialise head rows =
    rows
    |> List.choose (fun row ->
        match row with
        | first :: rest ->
            match headOf first with
            | None -> Some(anything (arity head) @ rest)
            | Some(other, parts) when other = head -> Some(parts @ rest)
            | Some _ -> None
        | [] -> None)

/// The rows that apply to a first column with none of the heads they mention.
let private otherwise rows =
    rows
    |> List.choose (fun row ->
        match row with
        | first :: rest when (headOf first).IsNone -> Some rest
        | _ -> None)

let private headsOf rows =
    rows
    |> List.choose (List.tryHead >> Option.bind headOf >> Option.map fst)
    |> List.distinct

/// Every head the type of these has, or nothing when there are too many to list.
let private siblings (cases: GlobalName -> ConstructorInfo list) head =
    match head with
    | Head.Tuple _ -> Some [ head ]
    | Head.Nil
    | Head.Cons -> Some [ Head.Nil; Head.Cons ]
    | Head.Literal _ -> None
    | Head.Case(owner, _, _, _) ->
        Some [ for case in cases owner -> Head.Case(owner, case.Index, case.Name.Name, case.Arguments.Length) ]

let private complete cases heads =
    match heads with
    | [] -> None
    | first :: _ ->
        match siblings cases first with
        | Some all when all |> List.forall (fun head -> List.contains head heads) -> Some all
        | _ -> None

/// Whether some value reaches `row` after passing every row before it.
let private useful cases rows row =
    let waiting = Stack<struct (Part list list * Part list)>()
    waiting.Push(struct (rows, row))
    let mutable found = false

    while not found && waiting.Count > 0 do
        let struct (rows, row) = waiting.Pop()

        match rows, row with
        | [], _ -> found <- true
        | _, [] -> ()
        | _, first :: rest ->
            match headOf first with
            | Some(head, parts) -> waiting.Push(struct (specialise head rows, parts @ rest))
            | None ->
                match complete cases (headsOf rows) with
                | Some all ->
                    for head in List.rev all do
                        waiting.Push(struct (specialise head rows, anything (arity head) @ rest))
                | None -> waiting.Push(struct (otherwise rows, rest))

    found

/// Up to `limit` values that no row accepts. Each is its heads in reading order, last first, with `None` for anything.
let private missing cases limit rows =
    let found = ResizeArray<Head option list>()
    let waiting = Stack<struct (Part list list * int * Head option list)>()
    waiting.Push(struct (rows, 1, []))

    while found.Count < limit && waiting.Count > 0 do
        let struct (rows, columns, seen) = waiting.Pop()

        if rows.IsEmpty then
            found.Add(List.replicate columns None @ seen)
        elif columns > 0 then
            let heads = headsOf rows

            match heads |> List.tryHead |> Option.bind (siblings cases) with
            | None -> waiting.Push(struct (otherwise rows, columns - 1, None :: seen))
            | Some all ->
                for head in List.rev all do
                    if List.contains head heads then
                        waiting.Push(struct (specialise head rows, arity head + columns - 1, Some head :: seen))
                    else
                        let parts = List.replicate (arity head) None
                        waiting.Push(struct (otherwise rows, columns - 1, parts @ Some head :: seen))

    List.ofSeq found

let private write (witness: Head option list) =
    // Read backwards, every head comes after its parts, which are then on top of the stack in reading order.
    let built = Stack<struct (string * bool)>()

    let part simple =
        let struct (text, isSimple) = built.Pop()
        if simple && not isSimple then $"({text})" else text

    for head in witness do
        match head with
        | None -> built.Push(struct ("_", true))
        | Some Head.Nil -> built.Push(struct ("[]", true))
        | Some Head.Cons ->
            let first = part true
            let rest = part false
            built.Push(struct ($"{first} :: {rest}", false))
        | Some(Head.Tuple count) ->
            let parts = [ for _ in 1..count -> part false ]
            built.Push(struct ("(" + String.Join(", ", parts) + ")", true))
        | Some(Head.Case(_, _, name, count)) ->
            let parts = [ for _ in 1..count -> part true ]
            built.Push(struct (String.Join(" ", name :: parts), count = 0))
        | Some(Head.Literal _) -> invalidOp "a literal is never listed as missing"

    part false

let check (candidate: Candidate) : Diagnostic list =
    let context = candidate.Resolved.Context
    let diagnostics = Diagnostics.Collector(context.Source.Path, [])
    let report = diagnostics.Report

    let cases (name: GlobalName) =
        let information =
            match Map.tryFind name candidate.Resolved.Types with
            | Some info -> Some info
            | None ->
                match Map.tryFind name.Module context.Dependencies with
                | Some(Dependency.Ready contract) -> Map.tryFind name.Name contract.Types
                | _ -> None

        match information with
        | Some { Shape = TypeShape.Union cases } -> cases
        | _ -> invalidOp $"a constructor of {name.Name} was used, but its type offers none"

    let int = Type.Named(context.Primitives[Primitive.Int], [])
    /// The variables that each use of a definition chooses for itself. Any other number is an `Int` in the end.
    let chosen = HashSet<int>(Seq.concat candidate.Quantifiers.Values)

    let inRange kind range sign value =
        match kind, value with
        | (Type.Named _ | Type.Variable _), Literal.Number(Integer number) ->
            let number = sign * number

            let isInt =
                match kind with
                | Type.Variable id -> not (chosen.Contains id)
                | _ -> kind = int

            if isInt && (number < IntRange.min || number > IntRange.max) then
                report "T004" range $"Int from {IntRange.min} to {IntRange.max}" (string number) []
                |> ignore
        | _ -> ()

    let numbers (pattern: Pattern<Type>) =
        let waiting = Stack<Pattern<Type>>([ pattern ])

        while waiting.Count > 0 do
            let item = waiting.Pop()

            match item.Form with
            | PatternForm.Literal value -> inRange item.Type item.Range 1I value
            | PatternForm.Tuple items
            | PatternForm.Constructor(_, items) ->
                for item in items do
                    waiting.Push item
            | PatternForm.Cons(head, tail) ->
                waiting.Push head
                waiting.Push tail
            | PatternForm.Alias(inner, _) -> waiting.Push inner
            | _ -> ()

    let healthy (pattern: Pattern<Type>) =
        let waiting = Stack<Pattern<Type>>([ pattern ])
        let mutable healthy = true

        while healthy && waiting.Count > 0 do
            let item = waiting.Pop()

            match item.Type, item.Form with
            | Type.Poison _, _
            | _, PatternForm.Broken _ -> healthy <- false
            | _, (PatternForm.Tuple items | PatternForm.Constructor(_, items)) ->
                for item in items do
                    waiting.Push item
            | _, PatternForm.Cons(head, tail) ->
                waiting.Push head
                waiting.Push tail
            | _, PatternForm.Alias(inner, _) -> waiting.Push inner
            | _ -> ()

        healthy

    let exhaustive range rows =
        match missing cases 4 rows with
        | [] -> ()
        | witnesses ->
            let shown = witnesses |> List.truncate 3 |> List.map write
            let more = if witnesses.Length > 3 then " and more" else ""

            report "C001" range "exhaustive patterns" ("missing " + String.Join(", ", shown) + more) []
            |> ignore

    /// A pattern with nowhere else to go must accept everything.
    let irrefutable (pattern: Pattern<Type>) =
        if healthy pattern then
            exhaustive pattern.Range [ [ Part.Shape pattern ] ]

    let branches (subject: Expr<Type>) (shapes: Pattern<Type> list) =
        let poisoned =
            match subject.Type with
            | Type.Poison _ -> true
            | _ -> false

        if not poisoned && List.forall healthy shapes then
            let rows = ResizeArray<Part list>()

            for shape in shapes do
                let row = [ Part.Shape shape ]

                if useful cases (List.ofSeq rows) row then
                    rows.Add row
                else
                    report "C002" shape.Range "useful pattern" "pattern already covered" []
                    |> ignore

            exhaustive subject.Range (List.ofSeq rows)

    let waiting = Stack<Expr<Type>>()

    let definitions (groups: BindingGroup<Type> list) =
        for group in groups do
            for binding in group.Bindings do
                waiting.Push binding.Body

                match binding.Head with
                | BindingHead.Function(_, arguments) -> List.iter irrefutable arguments
                | BindingHead.Destructure shape -> irrefutable shape

    definitions candidate.Groups

    while waiting.Count > 0 do
        let item = waiting.Pop()

        match item.Form with
        | ExprForm.Literal value -> inRange item.Type item.Range 1I value
        // The smallest Int can only be written with its sign.
        | ExprForm.Negate { Form = ExprForm.Literal value } -> inRange item.Type item.Range -1I value
        | ExprForm.Value _
        | ExprForm.Unit
        | ExprForm.Accessor _ -> ()
        | ExprForm.Tuple items
        | ExprForm.List items ->
            for item in items do
                waiting.Push item
        | ExprForm.Record fields
        | ExprForm.Update(_, fields) ->
            for _, item in fields do
                waiting.Push item
        | ExprForm.Access(inner, _)
        | ExprForm.Negate inner -> waiting.Push inner
        | ExprForm.Apply(head, items) ->
            waiting.Push head

            for item in items do
                waiting.Push item
        | ExprForm.Infix(_, left, right) ->
            waiting.Push left
            waiting.Push right
        | ExprForm.If(condition, yes, no) ->
            for item in [ condition; yes; no ] do
                waiting.Push item
        | ExprForm.Lambda(arguments, body) ->
            List.iter irrefutable arguments
            waiting.Push body
        | ExprForm.Let(groups, body) ->
            definitions groups
            waiting.Push body
        | ExprForm.Case(subject, items) ->
            branches subject (List.map fst items)

            for shape, _ in items do
                numbers shape

            waiting.Push subject

            for _, body in items do
                waiting.Push body

    diagnostics.All
