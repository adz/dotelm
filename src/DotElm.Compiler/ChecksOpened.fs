/// A trial of a second way to prove rules; nothing but its own measurements uses it. The solver knows the program's
/// types. A call of a function that calls itself is a name, which stands for whatever the call gives. What is known of
/// it is added a step at a time: its definition, opened once more, and what its proved promises say.
module internal DotElm.Compiler.ChecksOpened

open System
open System.Collections.Generic
open System.Text
open DotElm.Programs
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

exception NotModelled of string
let private notModelled reason = raise (NotModelled reason)

type private Given = Map<int, Type>
let private concrete (given: Given) kind =
    if given.IsEmpty then
        kind
    else
        Types.substitute (fun id -> Map.tryFind id given |> Option.defaultValue (Type.Variable id)) kind

let private isList =
    function
    | Type.Named(name, [ _ ]) -> Language.primitive name = Some Primitive.List
    | _ -> false
let private itemOf =
    function
    | Type.Named(_, [ item ]) -> item
    | _ -> notModelled "a list was expected"

type private Value = { Type: Type; Shape: Shape }
and [<RequireQualifiedAccess>] private Shape =
    /// The solver's own text for it.
    | Term of string
    | Case of Constructor * Value list
    | Nil
    | Cons of Value * Value
    | Product of Value list
    | Record of Map<string, Value>
    | Function of Closure
and [<RequireQualifiedAccess>] private Closure =
    | Lambda of Scope * Parameter list * Expr
    | Global of GlobalName * Type list
    | External of view: string
    | Constructor of Constructor
    | Partial of Value * Value list
    /// A function that a rule is about, of which nothing is known.
    | Unknown of string
and private Bound =
    | Value of Value
    /// A local function with type variables of its own.
    | Generic of Scope * Binding
and private Scope = { Locals: Map<Local, Bound>; Given: Given }

/// What a function promises, and what it needs for that.
type Promise = { Function: GlobalName; Number: int; Requires: Expr list; Ensures: Expr }

type Library = {
    Definitions: Map<GlobalName, Definition>
    Types: Map<GlobalName, TypeDefinition>
    Opaque: Set<GlobalName>
    Trusted: Set<string>
    Requires: Map<GlobalName, Expr list>
    /// Functions that call themselves only on a part of the argument at this place, so that they always end.
    Walks: Map<GlobalName, int>
    Recursive: Set<GlobalName>
}

[<RequireQualifiedAccess>]
type Goal =
    | Rule of Definition
    /// The same, where the rule may be used for each smaller part of an argument.
    | Inductive of Definition
    | Promise of Promise

/// A name that no other definition has.
let private unique (name: GlobalName) : string =
    String.concat "." (name.Module.Package :: name.Module.Name @ [ name.Name ])

let private integer (value: bigint) = if value.Sign < 0 then $"(- {bigint.Negate value})" else string value
let private lowest, private highest = integer (bigint Int64.MinValue), integer (bigint Int64.MaxValue)

// ---- the solver's types

/// The types of one question, each declared once.
type private Sorts(library: Library) =
    let names = Dictionary<Type, string>()
    let layouts = Dictionary<string, (string * (string * string) list) list>()
    let unknown = List<string>()
    let order = List<string>()
    member _.Declarations = [
        for name in unknown do
            $"(declare-sort {name} 0)"
        if order.Count > 0 then
            let heads = order |> Seq.map (fun name -> $"({name} 0)") |> String.concat " "
            let bodies =
                order
                |> Seq.map (fun name ->
                    layouts[name]
                    |> List.map (fun (maker, fields) ->
                        let fields =
                            fields |> List.map (fun (field, sort) -> $" ({field} {sort})") |> String.concat ""
                        $"({maker}{fields})")
                    |> String.concat " "
                    |> fun cases -> $"({cases})")
                |> String.concat " "
            $"(declare-datatypes ({heads}) ({bodies}))"
    ]
    /// The parts of each case of a type that has cases.
    member _.Cases(kind: Type) : Type list list option =
        match kind with
        | Type.Unit -> Some [ [] ]
        | Type.Tuple items -> Some [ items ]
        | Type.Record(fields, None) -> Some [ fields |> Map.toList |> List.map snd ]
        | Type.Named(name, [ item ]) when Language.primitive name = Some Primitive.List -> Some [ []; [ item; kind ] ]
        | Type.Named(name, arguments) when (Language.primitive name).IsNone && not (library.Opaque.Contains name) ->
            match Map.tryFind name library.Types with
            | Some definition when not definition.Cases.IsEmpty ->
                Some [
                    for _, parts in definition.Cases ->
                        parts |> List.map (Types.instantiate definition.Parameters arguments)
                ]
            | _ -> None
        | _ -> None
    member this.Of(kind: Type) : string =
        match names.TryGetValue kind with
        | true, name -> name
        | _ ->
            let primitive =
                match kind with
                | Type.Named(name, []) -> Language.primitive name
                | _ -> None
            match primitive, this.Cases kind with
            | Some(Primitive.Int | Primitive.Char), _ -> "Int"
            | Some Primitive.Bool, _ -> "Bool"
            | _, Some cases ->
                let name = $"D{names.Count}"
                names[kind] <- name
                let layout =
                    cases
                    |> List.mapi (fun index parts ->
                        $"{name}c{index}", parts |> List.mapi (fun at part -> $"{name}s{index}_{at}", this.Of part))
                layouts[name] <- layout
                order.Add name
                name
            | _ ->
                let name = $"U{names.Count}"
                names[kind] <- name
                unknown.Add name
                name
    member this.Maker(kind: Type, index: int) : string = $"{this.Of kind}c{index}"
    member this.Selector(kind: Type, index: int, at: int) : string = $"{this.Of kind}s{index}_{at}"
    /// Whether two values of a type are equal exactly when the solver says so.
    member this.HasEquality(kind: Type) =
        let seen = HashSet<Type>()
        let rec holds kind =
            not (seen.Add kind)
            || match kind with
               | Type.Named(name, []) when Language.primitive name = Some Primitive.Float -> false
               | Type.Named(name, []) when (Language.primitive name).IsSome -> true
               | _ ->
                   match this.Cases kind with
                   | Some cases -> List.forall (List.forall holds) cases
                   | None -> false
        holds kind

// ---- one question

/// A call that is only a name so far.
type private Pending = {
    Function: GlobalName
    Given: Type list
    Arguments: Value list
    Result: Value
    /// Whether it ends without a fault.
    Ends: string
    Depth: int
    /// Whether it is about a smaller part than the call that the goal is about.
    mutable IsSmaller: bool
    mutable IsOpened: bool
}

let private maximumWork = 40000
let private maximumCalls = 400

type private Question(library: Library, proved: Promise list, goal: Goal) =
    let sorts = Sorts library
    let lines = List<string>()
    let shared = Dictionary<string, string>()
    let conjuncts = Dictionary<string, string * string>()
    let negations = Dictionary<string, string>()
    let testers = Dictionary<string, string * int * int>()
    let ranged = HashSet<string>()
    let declared = HashSet<string>()
    let texts = Dictionary<string, string>()
    let instances = Dictionary<string, string>()
    let ending = Dictionary<string, bool>()
    let calls = Dictionary<string, Pending>()
    let order = List<Pending>()
    let probed = HashSet<string>()
    let mutable known: Map<string, bool> = Map.empty
    let mutable cases: Map<string, int> = Map.empty
    let mutable count = 0
    let mutable work = 0
    let mutable depth = 0
    let mutable nesting = 0
    let mutable smallerCallsOf: GlobalName option = None
    let fresh (prefix: string) : string =
        count <- count + 1
        $"{prefix}{string<int> count}"
    let add line = lines.Add line
    /// Values share their parts, so writing out or comparing a small one can take very many steps.
    let countWork () =
        work <- work + 1
        if work > maximumWork then notModelled "the rule takes too many steps to write out"
    let share (sort: string) (text: string) : string =
        if text.Length < 48 then
            text
        else
            match shared.TryGetValue text with
            | true, name -> name
            | _ ->
                let name = fresh "t"
                add $"(define-fun {name} () {sort} {text})"
                shared[text] <- name
                name

    // ---- true, false and what is known on the way

    let rec truth text =
        match text with
        | "true" -> Some true
        | "false" -> Some false
        | _ -> Map.tryFind text known
    let settled text =
        match truth text with
        | Some true -> "true"
        | Some false -> "false"
        | None -> text
    let negate text =
        match settled text with
        | "true" -> "false"
        | "false" -> "true"
        | text ->
            match negations.TryGetValue text with
            | true, other -> other
            | _ ->
                let other = share "Bool" $"(not {text})"
                negations[text] <- other
                negations[other] <- text
                other
    let both left right =
        match settled left, settled right with
        | "false", _
        | _, "false" -> "false"
        | "true", other
        | other, "true" -> other
        | left, right when left = right -> left
        | left, right ->
            let text = share "Bool" $"(and {left} {right})"
            conjuncts[text] <- (left, right)
            text
    let either left right = negate (both (negate left) (negate right))
    let choose (sort: string) (condition: string) (yes: string) (no: string) : string =
        match settled condition with
        | "true" -> yes
        | "false" -> no
        | _ when yes = no -> yes
        | condition when sort = "Bool" ->
            match yes, no with
            | "true", _ -> either condition no
            | "false", _ -> both (negate condition) no
            | _, "true" -> either (negate condition) yes
            | _, "false" -> both condition yes
            | _ -> share sort $"(ite {condition} {yes} {no})"
        | condition -> share sort $"(ite {condition} {yes} {no})"
    let rec assume text holds =
        if not (known.ContainsKey text) then
            known <- known.Add(text, holds)
            match negations.TryGetValue text with
            | true, other -> assume other (not holds)
            | _ -> ()
            match conjuncts.TryGetValue text with
            | true, (left, right) when holds ->
                assume left true
                assume right true
            | true, (left, right) ->
                if truth left = Some true then assume right false
                if truth right = Some true then assume left false
            | _ -> ()
            match testers.TryGetValue text with
            | true, (term, index, _) when holds -> cases <- cases.Add(term, index)
            | true, (term, index, 2) -> cases <- cases.Add(term, 1 - index)
            | _ -> ()
    /// Works something out where a condition holds. What becomes known there is forgotten afterwards.
    let under condition holds (action: unit -> 'result) =
        let before = known, cases
        assume condition holds
        try
            action ()
        finally
            known <- fst before
            cases <- snd before
    let nowhere (action: unit -> 'result) =
        let before = known, cases
        known <- Map.empty
        cases <- Map.empty
        try
            action ()
        finally
            known <- fst before
            cases <- snd before
    let claim text = if text <> "true" then add $"(assert {text})"

    // ---- values

    let term kind text =
        let isWhole = kind = ChecksInput.intType
        if isWhole && ranged.Add text then add $"(assert (and (<= {lowest} {text}) (<= {text} {highest})))"
        { Type = kind; Shape = Shape.Term text }
    let boolean text = { Type = ChecksInput.boolType; Shape = Shape.Term text }
    let whole text = { Type = ChecksInput.intType; Shape = Shape.Term text }
    let constant kind prefix =
        let name = fresh prefix
        add $"(declare-const {name} {sorts.Of kind})"
        term kind name
    let rec text (value: Value) : string =
        countWork ()
        let make index items =
            let maker = sorts.Maker(value.Type, index)
            match items with
            | [] -> maker
            | items -> share (sorts.Of value.Type) $"""({maker} {items |> List.map text |> String.concat " "})"""
        match value.Shape with
        | Shape.Term text -> text
        | Shape.Case(constructor, items) -> make constructor.Index items
        | Shape.Nil -> make 0 []
        | Shape.Cons(first, rest) -> make 1 [ first; rest ]
        | Shape.Product items -> make 0 items
        | Shape.Record fields -> make 0 (fields |> Map.toList |> List.map snd)
        | Shape.Function _ -> notModelled "a function inside data"
    let part (value: Value) (name: string) (index: int) (at: int) kind =
        term kind (share (sorts.Of kind) $"({sorts.Selector(value.Type, index, at)} {name})")
    let field (value: Value) (label: string) =
        match value.Shape, value.Type with
        | Shape.Record fields, _ -> fields[label]
        | Shape.Term name, Type.Record(fields, None) ->
            let at = fields |> Map.toList |> List.findIndex (fst >> (=) label)
            part value name 0 at fields[label]
        | _ -> notModelled "a record of which the fields are not all known"
    let select (value: Value) (step: Step) kind =
        match step, value.Shape with
        | Step.Item index, Shape.Product items -> items[index]
        | Step.Head, Shape.Cons(first, _) -> first
        | Step.Tail, Shape.Cons(_, rest) -> rest
        | Step.Argument(_, index), Shape.Case(_, items) -> items[index]
        | Step.Label label, _ -> field value label
        | Step.Item index, Shape.Term name -> part value name 0 index kind
        | Step.Head, Shape.Term name -> part value name 1 0 kind
        | Step.Tail, Shape.Term name -> part value name 1 1 kind
        | Step.Argument(constructor, index), Shape.Term name -> part value name constructor.Index index kind
        | _ -> notModelled "a part of a value that has no such part"
    let isCase (value: Value) index =
        match value.Shape with
        | Shape.Case(constructor, _) -> if constructor.Index = index then "true" else "false"
        | Shape.Nil -> if index = 0 then "true" else "false"
        | Shape.Cons _ -> if index = 1 then "true" else "false"
        | Shape.Term name ->
            match Map.tryFind name cases, sorts.Cases value.Type with
            | Some found, _ -> if found = index then "true" else "false"
            | None, Some [ _ ] -> "true"
            | None, Some all ->
                let text = share "Bool" $"((_ is {sorts.Maker(value.Type, index)}) {name})"
                testers[text] <- (name, index, all.Length)
                text
            | None, None -> notModelled "a match on a type of which the cases are not known"
        | _ -> notModelled "a match on a value without cases"
    let rec equal (left: Value) (right: Value) =
        countWork ()
        let all = List.fold2 (fun found left right -> both found (equal left right)) "true"
        match left.Shape, right.Shape with
        | Shape.Case(one, first), Shape.Case(other, second) ->
            if one.Index = other.Index then all first second else "false"
        | Shape.Nil, Shape.Nil -> "true"
        | Shape.Nil, Shape.Cons _
        | Shape.Cons _, Shape.Nil -> "false"
        | Shape.Cons(first, rest), Shape.Cons(other, others) -> both (equal first other) (equal rest others)
        | Shape.Product first, Shape.Product second -> all first second
        | Shape.Record first, Shape.Record second -> all (List.ofSeq first.Values) (List.ofSeq second.Values)
        | Shape.Case(one, []), Shape.Term _ -> isCase right one.Index
        | Shape.Term _, Shape.Case(one, []) -> isCase left one.Index
        | Shape.Nil, Shape.Term _ -> isCase right 0
        | Shape.Term _, Shape.Nil -> isCase left 0
        | _ ->
            match text left, text right with
            | one, other when one = other -> "true"
            | "true", other
            | other, "true" -> settled other
            | "false", other
            | other, "false" -> negate other
            | one, other ->
                let one, other = if String.CompareOrdinal(one, other) <= 0 then one, other else other, one
                share "Bool" $"(= {one} {other})"
    /// A definition with the types it is used at.
    let instance (name: GlobalName) (types: Type list) : string =
        let types: string = types |> List.map sorts.Of |> String.concat " "
        $"{unique name}<{types}>"
    /// What tells one function value from another, and the values it holds.
    let rec describe (value: Value) : string * Value list =
        match value.Shape with
        | Shape.Function closure ->
            match closure with
            | Closure.Global(name, types) -> instance name types, []
            | Closure.External view -> view, []
            | Closure.Constructor constructor -> $"{unique constructor.Type}#{string<int> constructor.Index}", []
            | Closure.Unknown name -> name, []
            | Closure.Partial(head, items) ->
                let key, held = describe head
                let keys, others = items |> List.map describe |> List.unzip
                $"""{key}({String.concat "," keys})""", held @ List.concat others
            | Closure.Lambda _ -> notModelled "a function written in place, given to a function that calls itself"
        | _ -> "_", [ value ]
    let rec merge condition (yes: Value) (no: Value) : Value =
        countWork ()
        let all = List.map2 (merge condition)
        match settled condition, yes.Shape, no.Shape with
        | "true", _, _ -> yes
        | "false", _, _ -> no
        | _, Shape.Case(one, first), Shape.Case(other, second) when one.Index = other.Index -> {
            yes with
                Shape = Shape.Case(one, all first second)
          }
        | _, Shape.Nil, Shape.Nil -> yes
        | _, Shape.Cons(first, rest), Shape.Cons(other, others) -> {
            yes with
                Shape = Shape.Cons(merge condition first other, merge condition rest others)
          }
        | _, Shape.Product first, Shape.Product second -> { yes with Shape = Shape.Product(all first second) }
        | _, Shape.Record first, Shape.Record second -> {
            yes with
                Shape = Shape.Record(first |> Map.map (fun label value -> merge condition value second[label]))
          }
        | _, Shape.Record first, Shape.Term _ -> {
            yes with
                Shape = Shape.Record(first |> Map.map (fun label value -> merge condition value (field no label)))
          }
        | _, Shape.Term _, Shape.Record second -> {
            yes with
                Shape = Shape.Record(second |> Map.map (fun label value -> merge condition (field yes label) value))
          }
        | _, Shape.Function _, Shape.Function _ ->
            if describe yes = describe no then yes else notModelled "a choice between functions"
        | _ -> { yes with Shape = Shape.Term(choose (sorts.Of yes.Type) condition (text yes) (text no)) }

    /// A value of which nothing is known but its type.
    let rec any prefix kind : Value =
        match kind with
        | Type.Function _ -> { Type = kind; Shape = Shape.Function(Closure.Unknown(fresh "f")) }
        | Type.Record(fields, None) -> { Type = kind; Shape = Shape.Record(fields |> Map.map (fun _ -> any prefix)) }
        | Type.Tuple items -> { Type = kind; Shape = Shape.Product(items |> List.map (any prefix)) }
        | _ -> constant kind prefix

    // ---- numbers

    let within (text: string) = share "Bool" $"(and (<= {lowest} {text}) (<= {text} {highest}))"
    /// Every number fits an Int, also where working it out is a fault: there it is 0. So all that is said of numbers
    /// can hold at once. Whether there was a fault is always said apart.
    let fitted (value: string) =
        let fits = within value
        whole (choose "Int" fits value "0"), fits
    let literal (text: string) =
        match Int64.TryParse text with
        | true, value -> Some(bigint value)
        | _ when text.StartsWith "(- " && text.IndexOf(' ', 3) < 0 ->
            match bigint.TryParse(text.Substring(3, text.Length - 4)) with
            | true, value -> Some(bigint.Negate value)
            | _ -> None
        | _ -> None
    let calculate (operation: string) (exact: bigint -> bigint -> bigint) left right =
        match literal left, literal right with
        | Some one, Some other ->
            let value = exact one other
            let fits = value >= bigint Int64.MinValue && value <= bigint Int64.MaxValue
            if fits then whole (integer value), "true" else whole "0", "false"
        | _ -> fitted (share "Int" $"({operation} {left} {right})")
    let compare (operation: string) (exact: bigint -> bigint -> bool) (left: string) (right: string) =
        match literal left, literal right with
        | Some one, Some other -> if exact one other then "true" else "false"
        | _ when left = right -> if exact 0I 0I then "true" else "false"
        | _ -> settled (share "Bool" $"({operation} {left} {right})")
    /// Elm's division goes toward 0; the solver's goes down for a divisor above 0.
    let divide (left: string) (right: string) =
        let size = share "Int" $"(ite (< {right} 0) (- {right}) {right})"
        let amount = share "Int" $"(ite (< {left} 0) (- {left}) {left})"
        let positive = share "Int" $"(div {amount} {size})"
        fitted (share "Int" $"(ite (= {right} 0) 0 (ite (= (< {left} 0) (< {right} 0)) {positive} (- {positive})))")
    let leftover isModulo (divisor: string) (number: string) =
        let value =
            if isModulo then
                $"(ite (< {divisor} 0) (- (mod (- {number}) {divisor})) (mod {number} {divisor}))"
            else
                $"(ite (< {number} 0) (- (mod (- {number}) {divisor})) (mod {number} {divisor}))"
        let isZero = share "Bool" $"(= {divisor} 0)"
        whole (choose "Int" isZero "0" (share "Int" value)), negate isZero
    let anyResult (view: string) (arguments: Value list) kind =
        let result = snd (Arrows.split kind)
        let inputs = arguments |> List.map (fun item -> sorts.Of item.Type) |> String.concat " "
        let key = $"{view} {inputs}"
        let name =
            match instances.TryGetValue key with
            | true, name -> name
            | _ ->
                let name = fresh "p"
                add $"(declare-fun {name} ({inputs}) {sorts.Of result})"
                instances[key] <- name
                name
        let given = arguments |> List.map text |> String.concat " "
        term result (share (sorts.Of result) $"({name} {given})"), "true"
    let primitive view (arguments: Value list) kind : Value * string =
        if not (library.Trusted.Contains view) then notModelled $"foreign function {view}"
        let isWhole = arguments |> List.forall (fun item -> item.Type = ChecksInput.intType)
        let number (value: Value) = if isWhole then text value else notModelled "arithmetic on something else than Int"
        match Map.tryFind view ChecksPrimitives.byView, arguments with
        | Some ChecksPrimitives.Operation.Add, [ left; right ] -> calculate "+" (+) (number left) (number right)
        | Some ChecksPrimitives.Operation.Subtract, [ left; right ] -> calculate "-" (-) (number left) (number right)
        | Some ChecksPrimitives.Operation.Multiply, [ left; right ] -> calculate "*" (*) (number left) (number right)
        | Some ChecksPrimitives.Operation.Divide, [ left; right ] -> divide (number left) (number right)
        | Some ChecksPrimitives.Operation.Remainder, [ divisor; item ] -> leftover false (number divisor) (number item)
        | Some ChecksPrimitives.Operation.Modulo, [ divisor; item ] -> leftover true (number divisor) (number item)
        | Some ChecksPrimitives.Operation.Not, [ item ] -> boolean (negate (text item)), "true"
        | Some ChecksPrimitives.Operation.And, [ left; right ] -> boolean (both (text left) (text right)), "true"
        | Some ChecksPrimitives.Operation.Or, [ left; right ] -> boolean (either (text left) (text right)), "true"
        | Some ChecksPrimitives.Operation.Xor, [ left; right ] -> boolean (negate (equal left right)), "true"
        | Some(ChecksPrimitives.Operation.Equal | ChecksPrimitives.Operation.NotEqual as operation), [ left; right ] ->
            if not (sorts.HasEquality left.Type) then notModelled "equality of a type that can hold functions or Float"
            let same = equal left right
            boolean (if operation = ChecksPrimitives.Operation.Equal then same else negate same), "true"
        | Some(ChecksPrimitives.Operation.Compare(reverse, inclusive)), [ left; right ] ->
            let left, right = if reverse then right, left else left, right
            // The table gives an inclusive comparison as the opposite of the other one.
            if inclusive then
                boolean (compare "<=" (<=) (number right) (number left)), "true"
            else
                boolean (compare "<" (<) (number left) (number right)), "true"
        | Some ChecksPrimitives.Operation.Cons, [ first; rest ] -> { rest with Shape = Shape.Cons(first, rest) }, "true"
        | Some ChecksPrimitives.Operation.AnyResult, _ -> anyResult view arguments kind
        | _ -> notModelled $"foreign function {view}"

    // ---- expressions

    let written kind (item: Constant) =
        let shape =
            match item with
            | Constant.Bool value -> Shape.Term(if value then "true" else "false")
            | Constant.Number(NumericLiteral.Integer value) when kind = ChecksInput.intType -> Shape.Term(integer value)
            | Constant.Number _ -> notModelled "a number that is no Int"
            | Constant.Char value -> Shape.Term(string value.Value)
            | Constant.Unit -> Shape.Product []
            | Constant.String value ->
                match texts.TryGetValue value with
                | true, name -> Shape.Term name
                | _ ->
                    let name = fresh "w"
                    add $"(declare-const {name} {sorts.Of kind})"
                    for other in texts.Values do
                        add $"(assert (not (= {name} {other})))"
                    texts[value] <- name
                    Shape.Term name
        { Type = kind; Shape = shape }
    let rec arity (closure: Closure) kind =
        match closure with
        | Closure.Lambda(_, parameters, _) -> parameters.Length
        | Closure.Constructor constructor -> constructor.Arity
        | Closure.Partial({ Shape = Shape.Function head; Type = kind }, items) -> arity head kind - items.Length
        | Closure.Global(name, _) ->
            match library.Definitions[name].Body.Form with
            | Form.Lambda(parameters, _) -> parameters.Length
            | _ -> (fst (Arrows.split kind)).Length
        | Closure.External _
        | Closure.Unknown _
        | Closure.Partial _ -> (fst (Arrows.split kind)).Length
    let bind (scope: Scope) (parameters: Parameter list) values =
        let locals =
            List.fold2
                (fun locals (p: Parameter) value -> Map.add p.Local (Value value) locals)
                scope.Locals
                parameters
                values
        { scope with Locals = locals }
    let after items kind =
        let arguments, result = Arrows.split kind
        Arrows.make (List.skip (min (List.length items) arguments.Length) arguments) result

    let rec evaluate (scope: Scope) (item: Expr) : Value * string =
        countWork ()
        let kind = concrete scope.Given item.Type
        let ok shape = { Type = kind; Shape = shape }, "true"
        match item.Form with
        | Form.Constant value -> written kind value, "true"
        | Form.Local(local, types) -> evaluateLocal scope.Locals[local] (types |> List.map (concrete scope.Given))
        | Form.Global(name, types) -> refer name (types |> List.map (concrete scope.Given)) kind
        | Form.External(view, _) ->
            if (fst (Arrows.split kind)).IsEmpty then
                primitive view [] kind
            else
                ok (Shape.Function(Closure.External view))
        | Form.Constructor(constructor, _) ->
            if constructor.Arity = 0 then
                ok (Shape.Case(constructor, []))
            else
                ok (Shape.Function(Closure.Constructor constructor))
        | Form.Tuple items ->
            let values, fine = evaluateAll scope items in { Type = kind; Shape = Shape.Product values }, fine
        | Form.List items ->
            let values, fine = evaluateAll scope items
            let nil = { Type = kind; Shape = Shape.Nil }
            List.foldBack (fun item rest -> { Type = kind; Shape = Shape.Cons(item, rest) }) values nil, fine
        | Form.Record fields ->
            let values, fine = evaluateAll scope (List.map snd fields)
            { Type = kind; Shape = Shape.Record(Map.ofList (List.zip (List.map fst fields) values)) }, fine
        | Form.Update(target, fields) -> update scope target fields
        | Form.Part(target, step) -> let value, fine = evaluate scope target in select value step kind, fine
        | Form.Lambda(parameters, body) -> ok (Shape.Function(Closure.Lambda(scope, parameters, body)))
        | Form.Apply(head, items) ->
            let head, headFine = evaluate scope head
            let items, itemsFine = evaluateAll scope items
            let value, fine = apply head items
            value, both headFine (both itemsFine fine)
        | Form.Negate target ->
            let value, fine = evaluate scope target
            if value.Type <> ChecksInput.intType then notModelled "a number that is no Int"
            let value, fits = calculate "-" (-) "0" (text value)
            value, both fine fits
        | Form.If(condition, yes, no) ->
            let condition, fine = evaluate scope condition
            let value, rest = branch (text condition) (fun () -> evaluate scope yes) (fun () -> evaluate scope no)
            value, both fine rest
        | Form.Let({ Recursive = true }, _) -> notModelled "a function inside another one that calls itself"
        | Form.Let(group, body) ->
            let scope, fine = ((scope, "true"), group.Bindings) ||> List.fold bindLocal
            let value, rest = evaluate scope body
            value, both fine rest
        | Form.Match(subject, tree, branches) ->
            let subject, fine = evaluate scope subject
            let value, rest = decide scope subject branches tree
            value, both fine rest

    and evaluateLocal bound types =
        match bound with
        | Value value -> value, "true"
        | Generic(home, binding) ->
            let given =
                (home.Given, List.zip binding.Quantified types)
                ||> List.fold (fun given (variable, kind) -> given.Add(variable.Id, kind))
            evaluate { home with Given = given } binding.Body

    and evaluateAll scope items =
        let values = items |> List.map (evaluate scope)
        List.map fst values, values |> List.fold (fun fine (_, one) -> both fine one) "true"

    and bindLocal (scope, fine) (binding: Binding) =
        if binding.Quantified.IsEmpty then
            let value, one = evaluate scope binding.Body
            { scope with Locals = scope.Locals.Add(binding.Local, Value value) }, both fine one
        else
            match binding.Body.Form with
            | Form.Lambda _ -> { scope with Locals = scope.Locals.Add(binding.Local, Generic(scope, binding)) }, fine
            | _ -> notModelled "a local value of any type"

    and branch condition yes no =
        match settled condition with
        | "true" -> yes ()
        | "false" -> no ()
        | condition ->
            let yes, yesFine = under condition true yes
            let no, noFine = under condition false no
            merge condition yes no, choose "Bool" condition yesFine noFine

    and update scope target fields =
        let value, fine = evaluate scope target
        let values, others = evaluateAll scope (List.map snd fields)
        let old =
            match value.Shape, value.Type with
            | Shape.Record old, _ -> old
            | _, Type.Record(labels, None) -> labels |> Map.map (fun label _ -> field value label)
            | _ -> notModelled "a record of which the fields are not all known"
        let all = List.fold2 (fun all (label, _) value -> Map.add label value all) old fields values
        { value with Shape = Shape.Record all }, both fine others

    and decide scope subject (branches: Branch list) tree =
        let rec at place =
            match place with
            | Place.Subject -> subject
            | Place.Part(place, step, kind) -> select (at place) step (concrete scope.Given kind)
        let holds place =
            function
            | Test.Case constructor -> isCase (at place) constructor.Index
            | Test.Nil -> isCase (at place) 0
            | Test.Cons -> isCase (at place) 1
            | Test.Constant value -> let found = at place in equal found (written found.Type value)
        let rec follow tree =
            match tree with
            | Tree.Leaf(index, places) ->
                let chosen = branches[index]
                evaluate (bind scope chosen.Parameters (List.map at places)) chosen.Body
            | Tree.Switch(_, [ _, last ], None) -> follow last
            | Tree.Switch(_, [], Some otherwise) -> follow otherwise
            | Tree.Switch(_, [], None) -> notModelled "a match without cases"
            | Tree.Switch(place, (test, chosen) :: others, otherwise) ->
                branch (holds place test) (fun () -> follow chosen) (fun () ->
                    follow (Tree.Switch(place, others, otherwise)))
        follow tree

    // ---- calls

    and refer name types kind =
        match library.Definitions[name].Body.Form with
        | Form.Lambda _ -> { Type = kind; Shape = Shape.Function(Closure.Global(name, types)) }, "true"
        | _ when library.Recursive.Contains name -> notModelled "a value that needs itself"
        | _ -> evaluate (scopeOf name types) library.Definitions[name].Body

    and scopeOf name types =
        let quantified = library.Definitions[name].Quantified
        { Locals = Map.empty; Given = List.zip (quantified |> List.map _.Id) types |> Map.ofList }

    and apply (head: Value) (items: Value list) : Value * string =
        match head.Shape with
        | Shape.Function closure ->
            match arity closure head.Type with
            | needed when items.Length < needed ->
                { Type = after items head.Type; Shape = Shape.Function(Closure.Partial(head, items)) }, "true"
            | needed when items.Length > needed ->
                let first, rest = List.splitAt needed items
                let next, fine = apply head first
                let value, others = apply next rest
                value, both fine others
            | _ -> call closure head.Type items
        | _ -> notModelled "a call of something that is no known function"

    and call closure kind items =
        match closure with
        | Closure.Lambda(scope, parameters, body) -> evaluate (bind scope parameters items) body
        | Closure.External view -> primitive view items kind
        | Closure.Constructor constructor ->
            { Type = snd (Arrows.split kind); Shape = Shape.Case(constructor, items) }, "true"
        | Closure.Partial(head, before) -> apply head (before @ items)
        | Closure.Unknown name -> callUnknown name items (after items kind)
        | Closure.Global(name, types) -> callGlobal name types items (after items kind)

    and callUnknown (name: string) items result =
        let given = items |> List.map text |> String.concat " "
        if declared.Add name then
            let inputs = items |> List.map (fun item -> sorts.Of item.Type) |> String.concat " "
            add $"(declare-fun {name} ({inputs}) {sorts.Of result})"
            add $"(declare-fun {name}_ends ({inputs}) Bool)"
        term result (share (sorts.Of result) $"({name} {given})"), share "Bool" $"({name}_ends {given})"

    and callGlobal name types items result =
        let allowed =
            Map.tryFind name library.Requires
            |> Option.defaultValue []
            |> List.fold (fun fine predicate -> both fine (holdsFor predicate name types items)) "true"
        let value, fine =
            if not (library.Recursive.Contains name) then
                openCall name types items
            else
                match Map.tryFind name library.Walks with
                // Written out as it is. That assumes nothing: it gives an answer only when it ends on every path.
                | None -> openCall name types items
                | Some at ->
                    match items[at].Shape with
                    | Shape.Term _ -> nameCall name types items result
                    | _ -> openCall name types items
        value, both allowed fine

    and openCall name types items =
        nesting <- nesting + 1
        if nesting > 60 then notModelled $"{name.Name} calls itself without an end in sight"
        try
            match library.Definitions[name].Body.Form with
            | Form.Lambda(parameters, body) -> evaluate (bind (scopeOf name types) parameters items) body
            | _ -> notModelled "a function that is worked out first"
        finally
            nesting <- nesting - 1

    /// Whether a predicate about a call holds, without a fault of its own.
    and holdsFor predicate name types items =
        let head, headFine = evaluate { scopeOf name types with Locals = Map.empty } predicate
        let value, fine = apply head items
        both headFine (both fine (text value))

    and nameCall (name: GlobalName) types items result =
        let keys, held = items |> List.map describe |> List.unzip
        let held = List.concat held
        let inputs = held |> List.map (fun item -> sorts.Of item.Type)
        let key: string = $"""{instance name types}({String.concat "," keys}){String.concat "," inputs}"""
        let known, short =
            match instances.TryGetValue key with
            | true, short -> true, short
            | _ -> false, fresh "g"
        if not known then
            instances[key] <- short
            let inputs = String.concat " " inputs
            add $"(declare-fun {short} ({inputs}) {sorts.Of result})"
            add $"(declare-fun {short}_ends ({inputs}) Bool)"
            ending[short] <- neverFaults short name types items
        let given = held |> List.map text |> String.concat " "
        let value = term result (share (sorts.Of result) $"({short} {given})")
        // While it is being found out, a call on a smaller part is taken to end, as in any proof by induction.
        let ends = if ending[short] then "true" else share "Bool" $"({short}_ends {given})"
        if probed.Count = 0 then remember name types items value ends
        value, ends

    /// Whether a function never faults, whatever it is given.
    and neverFaults short name types items =
        ending[short] <- true
        let rec general (value: Value) =
            match value.Shape with
            | Shape.Function(Closure.Partial(head, held)) -> {
                value with
                    Shape = Shape.Function(Closure.Partial(head, List.map general held))
              }
            | Shape.Function _ -> value
            | _ -> constant value.Type "a"
        probed.Add short |> ignore
        try
            try
                let _, fine = nowhere (fun () -> openCall name types (List.map general items))
                fine = "true"
            with NotModelled _ ->
                false
        finally
            probed.Remove short |> ignore

    and remember name types items value ends =
        let isSmaller = smallerCallsOf = Some name
        match calls.TryGetValue(text value) with
        | true, found -> if isSmaller then found.IsSmaller <- true
        | _ ->
            if order.Count >= maximumCalls then notModelled "too many different calls"
            let pending = {
                Function = name
                Given = types
                Arguments = items
                Result = value
                Ends = ends
                Depth = depth
                IsSmaller = isSmaller
                IsOpened = false
            }
            calls[text value] <- pending
            order.Add pending

    // ---- a step further

    /// Says what a promise says about a call.
    let promise (pending: Pending) (item: Promise) =
        try
            nowhere (fun () ->
                let about predicate = holdsFor predicate pending.Function pending.Given
                let needed = item.Requires |> List.fold (fun all one -> both all (about one pending.Arguments)) "true"
                let holds = about item.Ensures (pending.Arguments @ [ pending.Result ])
                claim (either (negate needed) (both pending.Ends holds)))
        with NotModelled _ ->
            ()
    let openPending (pending: Pending) =
        pending.IsOpened <- true
        let before = smallerCallsOf
        try
            if pending.IsSmaller then smallerCallsOf <- Some pending.Function
            try
                nowhere (fun () ->
                    let value, fine = openCall pending.Function pending.Given pending.Arguments
                    claim (equal pending.Result value)
                    if pending.Ends <> "true" then claim (share "Bool" $"(= {pending.Ends} {fine})"))
            with NotModelled _ ->
                ()
        finally
            smallerCallsOf <- before
    let hypothesis =
        match goal with
        | Goal.Promise promise -> Some promise
        | Goal.Rule _
        | Goal.Inductive _ -> None
    let step round =
        let now = order |> Seq.filter (fun pending -> pending.Depth <= round && not pending.IsOpened) |> List.ofSeq
        depth <- round + 1
        for pending in now do
            for item in proved do
                if item.Function = pending.Function then promise pending item
            match hypothesis with
            | Some item when pending.IsSmaller && item.Function = pending.Function -> promise pending item
            | _ -> ()
            openPending pending
    /// The rule for each part of an argument that has the argument's own type.
    let smallerRules (rule: Value) (items: Value list) =
        for index, item in List.indexed items do
            match item.Shape, sorts.Cases item.Type with
            | Shape.Term name, Some all ->
                for number, parts in List.indexed all do
                    for at, kind in List.indexed parts do
                        if kind = item.Type then
                            let isThis = isCase item number
                            let smaller = part item name number at kind
                            nowhere (fun () ->
                                let holds, fine = apply rule (List.updateAt index smaller items)
                                claim (either (negate isThis) (both fine (text holds))))
            | _ -> ()
    let state isInductive (rule: Definition) =
        let head, headFine = refer rule.Name (rule.Quantified |> List.map (fun v -> Type.Variable v.Id)) rule.Body.Type
        let arguments, _ = Arrows.split rule.Body.Type
        let items = arguments |> List.map (any "x")
        let value, fine = if items.IsEmpty then head, "true" else apply head items
        claim (negate (both headFine (both fine (text value))))
        if isInductive then smallerRules head items
    let stateOf (item: Promise) =
        let definition = library.Definitions[item.Function]
        let types = definition.Quantified |> List.map (fun v -> Type.Variable v.Id)
        let arguments, result = Arrows.split definition.Body.Type
        let parameters =
            match definition.Body.Form with
            | Form.Lambda(parameters, _) -> parameters.Length
            | _ -> notModelled "a promise of a value"
        let items = List.take parameters arguments |> List.map (any "x")
        let result = Arrows.make (List.skip parameters arguments) result
        for predicate in item.Requires do
            claim (holdsFor predicate item.Function types items)
        // The call itself is opened at once, and only the calls inside it are about something smaller.
        let value, fine =
            if library.Recursive.Contains item.Function then
                let value, ends = nameCall item.Function types items result
                order.Clear()
                smallerCallsOf <- Some item.Function
                let opened, fine = openCall item.Function types items
                smallerCallsOf <- None
                claim (equal value opened)
                if ends <> "true" then claim (share "Bool" $"(= {ends} {fine})")
                value, fine
            else
                openCall item.Function types items
        claim (negate (both fine (holdsFor item.Ensures item.Function types (items @ [ value ]))))

    /// The question as text for the solver, with a check after each step.
    member _.Text(steps: int) : string =
        match goal with
        | Goal.Rule rule -> state false rule
        | Goal.Inductive rule -> state true rule
        | Goal.Promise item -> stateOf item
        add "(check-sat)"
        for round in 0 .. steps - 1 do
            step round
            add "(check-sat)"
        String.Join("\n", Seq.append sorts.Declarations lines)

// ---- many questions at once

/// What some rules and promises reach of a program, prepared once for every question about them.
let library trusted opaque (types: Map<GlobalName, TypeDefinition>) (modules: Map<ModuleId, Module>) roots : Library =
    let all =
        modules |> Map.values |> Seq.collect Definitions.ofModule |> Seq.map (fun item -> item.Name, item) |> Map.ofSeq
    let conditions =
        modules.Values
        |> Seq.collect _.Conditions
        |> Seq.groupBy _.Function
        |> Seq.map (fun (name, found) -> name, List.ofSeq found)
        |> Map.ofSeq
    let uses = Dictionary<GlobalName, Set<GlobalName>>()
    let waiting = Stack<GlobalName>(roots: GlobalName seq)
    while waiting.Count > 0 do
        let name = waiting.Pop()
        match Map.tryFind name all with
        | Some definition when not (uses.ContainsKey name) ->
            uses[name] <- ChecksContracts.references definition.Body
            Seq.iter waiting.Push uses[name]
            for condition in Map.tryFind name conditions |> Option.defaultValue [] do
                Seq.iter waiting.Push (ChecksContracts.references condition.Predicate)
        | _ -> ()
    let uses = uses |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
    let definitions = uses |> Map.map (fun name _ -> all[name])
    let reaches start =
        let seen = HashSet<GlobalName>()
        let waiting = Stack<GlobalName>(uses[start] |> Set.remove start)
        while waiting.Count > 0 do
            let name = waiting.Pop()
            if definitions.ContainsKey name && seen.Add name then
                for other in uses[name] do
                    if other <> name then waiting.Push other
        seen
    let throughOthers =
        definitions |> Map.toSeq |> Seq.map fst |> Seq.filter (fun name -> (reaches name).Contains name) |> Set.ofSeq
    let direct = uses |> Map.filter (fun name names -> names.Contains name) |> Map.keys |> Set.ofSeq
    let walks =
        ChecksInduction.walks definitions
        |> Map.filter (fun name _ -> not (throughOthers.Contains name))
        |> Map.map (fun _ (walk: ChecksTranslate.Walk) -> walk.Argument)
    let requires = [
        for owner in modules.Values do
            for item in owner.Conditions do
                if item.Kind = ConditionKind.Requires then item.Function, item.Predicate
    ]
    {
        Definitions = definitions
        Types = types
        Opaque = opaque
        Trusted = trusted
        Requires = requires |> List.groupBy fst |> List.map (fun (name, all) -> name, List.map snd all) |> Map.ofList
        Walks = walks
        Recursive = Set.union direct throughOthers
    }

let promises (library: Library) (modules: Map<ModuleId, Module>) : Promise list = [
    for owner in modules.Values do
        for item in owner.Conditions do
            if item.Kind = ConditionKind.Ensures && library.Definitions.ContainsKey item.Function then
                {
                    Function = item.Function
                    Number = item.Number
                    Requires = Map.tryFind item.Function library.Requires |> Option.defaultValue []
                    Ensures = item.Predicate
                }
]

type Outcome =
    | Proved of steps: int * isInductive: bool
    | Undecided
    | Outside of string

let question library proved goal steps =
    try
        Ok(Question(library, proved, goal).Text steps)
    with NotModelled reason ->
        Error reason

/// The answers to several questions from one run of the solver.
let private askTogether z3 (effort: int) (questions: string list) : Outcome list =
    let script = StringBuilder()
    script.Append($"(set-option :rlimit {effort})\n(set-option :smt.mbqi false)\n") |> ignore
    for index, text in List.indexed questions do
        script.Append($"(push)\n{text}\n(pop)\n(echo \"end {index}\")\n") |> ignore
    match Tools.runWithin 60000 z3 [ "-in"; "-memory:1024" ] (script.ToString()) with
    | Some(Ok reply) ->
        let parts = (Encoding.UTF8.GetString reply).Split "end "
        questions
        |> List.mapi (fun index _ ->
            let answers = parts[index].Split('\n', StringSplitOptions.RemoveEmptyEntries)
            if answers |> Array.exists _.Contains("(error") then
                Outside(answers |> Array.find _.Contains("(error"))
            else
                let found = answers |> Array.filter (fun line -> line = "unsat" || line = "sat" || line = "unknown")
                match Array.tryFindIndex ((=) "unsat") found with
                | Some at -> Proved(at, false)
                | None -> Undecided)
    | Some(Error _) -> questions |> List.map (fun _ -> Outside "the solver could not run")
    | None -> questions |> List.map (fun _ -> Outside "the solver took too long")

let ask z3 effort steps library proved (goals: Goal list) : Outcome list =
    let questions = goals |> Array.ofList |> Array.map (fun goal -> question library proved goal steps)
    let asked =
        questions |> Array.indexed |> Array.choose (fun (i, q) -> Result.toOption q |> Option.map (fun t -> i, t))
    let lanes = OwnThreads.perProcessor (fun processors -> max 1 (processors / 2))
    let answers =
        asked
        |> Array.indexed
        |> Array.groupBy (fun (at, _) -> at % lanes)
        |> Array.map (snd >> Array.map snd)
        |> OwnThreads.map lanes (fun lane ->
            Array.zip
                (Array.map fst lane)
                (askTogether z3 effort (lane |> Array.map snd |> List.ofArray) |> Array.ofList))
        |> Array.concat
        |> Map.ofArray
    questions
    |> Array.mapi (fun index question ->
        match question with
        | Ok _ -> answers[index]
        | Error reason -> Outside reason)
    |> List.ofArray

type Answers = { Promises: (Promise * Outcome) list; Rules: (Definition * Outcome) list }

/// Proves the promises first, in rounds: one can rest only on those that an earlier round has proved. Then the rules,
/// and by induction those that are still open.
let prove z3 effort steps (library: Library) (modules: Map<ModuleId, Module>) (rules: Definition list) : Answers =
    let isProved =
        function
        | Proved _ -> true
        | Undecided
        | Outside _ -> false
    let rec settle proved waiting =
        let answers = ask z3 effort steps library (List.map fst proved) (waiting |> List.map Goal.Promise)
        match List.zip waiting answers |> List.partition (snd >> isProved) with
        | [], left -> proved, left
        | found, [] -> proved @ found, []
        | found, left -> settle (proved @ found) (List.map fst left)
    let proved, left = settle [] (promises library modules)
    let known = List.map fst proved
    let first = ask z3 effort steps library known (rules |> List.map Goal.Rule) |> List.zip rules
    let still = first |> List.filter (fun (_, answer) -> answer = Undecided) |> List.map fst
    let second =
        ask z3 effort steps library known (still |> List.map Goal.Inductive)
        |> List.map (function
            | Proved(steps, _) -> Proved(steps, true)
            | other -> other)
        |> List.zip (still |> List.map _.Name)
        |> Map.ofList
    {
        Promises = proved @ left
        Rules =
            first |> List.map (fun (rule, answer) -> rule, Map.tryFind rule.Name second |> Option.defaultValue answer)
    }
