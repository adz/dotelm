/// Runs core directly, as slowly and plainly as it likes. It says what programs mean, independently of generated code.
module Termacy.Elm.Tests.Evaluator

open System
open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

[<CustomEquality; NoComparison>]
type Value =
    | Int of int64
    | Float of float
    | Bool of bool
    | Char of int
    | String of string
    | Unit
    | Tuple of Value list
    | List of Value list
    | Case of string * Value list
    | Record of Map<string, Value>
    | Function of arity: int * (Value list -> Value)

    override left.Equals right =
        match left, right with
        | Int a, (:? Value as b) ->
            (match b with
             | Int b -> a = b
             | _ -> false)
        | Float a, (:? Value as b) ->
            (match b with
             | Float b -> a.Equals b
             | _ -> false)
        | Bool a, (:? Value as b) ->
            (match b with
             | Bool b -> a = b
             | _ -> false)
        | Char a, (:? Value as b) ->
            (match b with
             | Char b -> a = b
             | _ -> false)
        | String a, (:? Value as b) ->
            (match b with
             | String b -> a = b
             | _ -> false)
        | Unit, (:? Value as b) -> b.IsUnit
        | Tuple a, (:? Value as b) ->
            (match b with
             | Tuple b -> a = b
             | _ -> false)
        | List a, (:? Value as b) ->
            (match b with
             | List b -> a = b
             | _ -> false)
        | Case(a, these), (:? Value as b) ->
            (match b with
             | Case(b, those) -> a = b && these = those
             | _ -> false)
        | Record a, (:? Value as b) ->
            (match b with
             | Record b -> Map.toList a = Map.toList b
             | _ -> false)
        | _ -> false

    override _.GetHashCode() = 0

/// As `Debug.toString` writes it.
let rec show value =
    let quoted quote (text: string) =
        let inside =
            text
            |> String.collect (fun unit ->
                match unit with
                | '\\' -> "\\\\"
                | '\n' -> "\\n"
                | '\t' -> "\\t"
                | '\r' -> "\\r"
                | _ when string unit = quote -> "\\" + quote
                | _ -> string unit)

        quote + inside + quote

    match value with
    | Int number -> string number
    | Float number -> Termacy.Elm.Display.Real number
    | Bool item -> string item
    | Char code -> quoted "'" (Char.ConvertFromUtf32 code)
    | String text -> quoted "\"" text
    | Unit -> "()"
    | Tuple items -> "(" + String.Join(",", List.map show items) + ")"
    | List items -> "[" + String.Join(",", List.map show items) + "]"
    | Case(name, items) ->
        String.Join(
            " ",
            name
            :: [ for item in items ->
                     match item with
                     | Case(_, _ :: _) -> $"({show item})"
                     | Char 32 -> "(' ')"
                     | _ -> show item ]
        )
    | Record fields when fields.IsEmpty -> "{}"
    | Record fields ->
        "{ "
        + String.Join(", ", [ for KeyValue(name, item) in fields -> $"{name} = {show item}" ])
        + " }"
    | Function _ -> "<function>"

exception Fault of string

/// Calls with however many arguments there are, as Elm's own runtime does.
let rec call head arguments =
    match head, arguments with
    | _, [] -> head
    | Function(arity, body), _ when List.length arguments >= arity ->
        call (body (List.take arity arguments)) (List.skip arity arguments)
    | Function(arity, body), _ -> Function(arity - arguments.Length, fun more -> body (arguments @ more))
    | other, _ -> failwith $"{other} is applied"

let private curried arity body = Function(arity, body)

let rec private order left right =
    match left, right with
    | Int a, Int b -> compare a b
    | Float a, Float b -> compare a b
    | Char a, Char b -> compare a b
    | String a, String b -> Math.Sign(String.CompareOrdinal(a, b))
    | (List a, List b | Tuple a, Tuple b) ->
        match a, b with
        | [], [] -> 0
        | [], _ -> -1
        | _, [] -> 1
        | a :: rest, b :: rest' ->
            match order a b with
            | 0 -> order (List rest) (List rest')
            | found -> found
    | _ -> failwith "these cannot be compared"

/// What the tests need from outside Elm. `log` hears every `Debug.log` as it happens.
let private externals (log: string -> unit) : Map<string, Value> =
    let two name work =
        name,
        curried 2 (function
            | [ a; b ] -> work a b
            | _ -> failwith name)

    let one name work =
        name,
        curried 1 (function
            | [ a ] -> work a
            | _ -> failwith name)

    let number name ints floats =
        two name (fun a b ->
            match a, b with
            | Int a, Int b ->
                (try
                    Int(ints a b)
                 with :? OverflowException ->
                     raise (Fault "overflow"))
            | Float a, Float b -> Float(floats a b)
            | _ -> failwith name)

    Map.ofList
        [ number "Elm.Kernel.Basics.add" (fun a b -> Checked.(+) a b) (+)
          number "Elm.Kernel.Basics.sub" (fun a b -> Checked.(-) a b) (-)
          number "Elm.Kernel.Basics.mul" (fun a b -> Checked.(*) a b) (*)
          two "Elm.Kernel.Basics.fdiv" (fun a b ->
              match a, b with
              | Float a, Float b -> Float(a / b)
              | _ -> failwith "fdiv")
          one "Elm.Kernel.Basics.toFloat" (function
              | Int a -> Float(float a)
              | _ -> failwith "toFloat")
          two "Elm.Kernel.Basics.and" (fun a b -> Bool(a = Bool true && b = Bool true))
          two "Elm.Kernel.Basics.or" (fun a b -> Bool(a = Bool true || b = Bool true))
          two "Elm.Kernel.Utils.equal" (fun a b -> Bool((a = b)))
          two "Elm.Kernel.Utils.notEqual" (fun a b -> Bool(a <> b))
          two "Elm.Kernel.Utils.lt" (fun a b -> Bool(order a b < 0))
          two "Elm.Kernel.Utils.gt" (fun a b -> Bool(order a b > 0))
          two "Elm.Kernel.Utils.le" (fun a b -> Bool(order a b <= 0))
          two "Elm.Kernel.Utils.ge" (fun a b -> Bool(order a b >= 0))
          two "Elm.Kernel.Utils.compare" (fun a b ->
              Case(
                  (match order a b with
                   | 0 -> "EQ"
                   | found when found < 0 -> "LT"
                   | _ -> "GT"),
                  []
              ))
          two "Elm.Kernel.Utils.append" (fun a b ->
              match a, b with
              | String a, String b -> String(a + b)
              | List a, List b -> List(a @ b)
              | _ -> failwith "append")
          two "Elm.Kernel.List.cons" (fun a b ->
              match b with
              | List b -> List(a :: b)
              | _ -> failwith "cons")
          two "Elm.Kernel.Debug.log" (fun a b ->
              (match a with
               | String a -> log a
               | _ -> ())

              b)
          one "Elm.Kernel.Debug.todo" (function
              | String a -> raise (Fault a)
              | _ -> failwith "todo")
          one "Elm.Kernel.String.length" (function
              | String a -> Int a.Length
              | _ -> failwith "length") ]

type Evaluator(modules: Module seq, log: string -> unit) =
    let definitions = Dictionary<GlobalName, Definition>()

    do
        for item in modules do
            for _, members in item.Definitions do
                for definition in members do
                    definitions[definition.Name] <- definition

    let externals = externals log
    let values = Dictionary<struct (GlobalName * Type list), Value>()

    let isFloat kind =
        match kind with
        | Type.Named(name, []) -> name.Name = "Float"
        | _ -> false

    let part value step =
        match value, step with
        | Tuple items, Step.Item index -> items[index]
        | List(first :: _), Step.Head -> first
        | List(_ :: rest), Step.Tail -> List rest
        | Case(name, items), Step.Argument(constructor, index) when name = constructor.Name -> items[index]
        | Record fields, Step.Label name -> fields[name]
        | other -> failwith $"{other} has no such part"

    let rec place subject at =
        match at with
        | Place.Subject -> subject
        | Place.Part(inner, step, _) -> part (place subject inner) step

    let constant kind value =
        match value with
        | Constant.Number(Integer number) when isFloat kind -> Float(float number)
        | Constant.Number(Integer number) -> Int(int64 number)
        | Constant.Number(FloatingPoint(significand, exponent)) ->
            Float(Double.Parse($"{significand}e{exponent}", Globalization.CultureInfo.InvariantCulture))
        | Constant.Bool value -> Bool value
        | Constant.Char rune -> Char rune.Value
        | Constant.String text -> String text
        | Constant.Unit -> Unit

    let rec run (locals: Map<Local, Type list -> Value>) (types: Map<int, Type>) (expr: Expr) : Value =
        let kind =
            Types.substitute (fun id ->
                match Map.tryFind id types with
                | Some kind -> kind
                | None -> Type.Variable id)

        let inner = run locals types

        let bind (parameters: Parameter list) values =
            (locals, List.zip parameters values)
            ||> List.fold (fun locals (parameter, value) -> locals.Add(parameter.Local, fun _ -> value))

        match expr.Form with
        | Form.Constant value -> constant (kind expr.Type) value
        | Form.Local(local, given) -> locals[local](List.map kind given)
        | Form.Global(name, given) -> top name (List.map kind given)
        | Form.External(view, _) ->
            (match Map.tryFind view externals with
             | Some found -> found
             | None -> failwith $"the tests have no {view}")
        | Form.Constructor(constructor, _) when constructor.Arity = 0 -> Case(constructor.Name, [])
        | Form.Constructor(constructor, _) -> curried constructor.Arity (fun items -> Case(constructor.Name, items))
        | Form.Tuple items -> Tuple(List.map inner items)
        | Form.List items -> List(List.map inner items)
        | Form.Record fields -> Record(fields |> List.map (fun (name, item) -> name, inner item) |> Map.ofList)
        | Form.Update(target, fields) ->
            match inner target with
            | Record known ->
                Record(
                    (known, fields)
                    ||> List.fold (fun known (name, item) ->
                        if known.ContainsKey name then
                            known.Add(name, inner item)
                        else
                            failwith name)
                )
            | other -> failwith $"{other} is updated"
        | Form.Part(target, step) -> part (inner target) step
        | Form.Lambda(parameters, body) ->
            curried parameters.Length (fun values -> run (bind parameters values) types body)
        | Form.Apply(head, items) ->
            let head = inner head
            call head (List.map inner items)
        | Form.Negate item ->
            match inner item with
            | Int number ->
                (try
                    Int(Checked.(~-) number)
                 with :? OverflowException ->
                     raise (Fault "overflow"))
            | Float number -> Float(-number)
            | other -> failwith $"{other} is negated"
        | Form.If(condition, yes, no) -> if inner condition = Bool true then inner yes else inner no
        | Form.Let(group, body) ->
            let with' (binding: Binding) given =
                (types, binding.Quantified, given)
                |||> List.fold2 (fun types variable kind -> types.Add(variable.Id, kind))

            if group.Recursive then
                let after = ref locals

                for binding in group.Bindings do
                    after.Value <-
                        after.Value.Add(binding.Local, fun given -> run after.Value (with' binding given) binding.Body)

                run after.Value types body
            else
                let after =
                    (locals, group.Bindings)
                    ||> List.fold (fun after binding ->
                        if binding.Quantified.IsEmpty then
                            let value = inner binding.Body
                            after.Add(binding.Local, fun _ -> value)
                        else
                            after.Add(binding.Local, fun given -> run locals (with' binding given) binding.Body))

                run after types body
        | Form.Match(subject, tree, branches) ->
            let subject = inner subject

            let rec decide tree =
                match tree with
                | Tree.Leaf(branch, places) ->
                    run (bind branches[branch].Parameters (List.map (place subject) places)) types branches[branch].Body
                | Tree.Switch(at, cases, otherwise) ->
                    let value = place subject at

                    let fits test =
                        match test, value with
                        | Test.Case constructor, Case(name, _) -> constructor.Name = name
                        | Test.Nil, List items -> items.IsEmpty
                        | Test.Cons, List items -> not items.IsEmpty
                        | Test.Constant item, _ ->
                            constant
                                (match value with
                                 | Float _ -> Type.Unit
                                 | _ -> Type.Unit)
                                item = value
                        | _ -> failwith "a test of another type"

                    match cases |> List.tryFind (fst >> fits), otherwise with
                    | Some(_, rest), _
                    | None, Some rest -> decide rest
                    | None, None -> failwith "no branch applies"

            decide tree

    and top name given =
        match values.TryGetValue(struct (name, given)) with
        | true, value -> value
        | _ ->
            let definition = definitions[name]
            let types = List.zip (definition.Quantified |> List.map _.Id) given |> Map.ofList
            let value = run Map.empty types definition.Body
            values[struct (name, given)] <- value
            value

    /// A definition's value. One that could be any number is an `Int`.
    member _.Value(name: GlobalName) =
        let int =
            Type.Named(
                { Module =
                    { Package = "elm/core@1.0.5"
                      Name = [ "Basics" ] }
                  Name = "Int" },
                []
            )

        Deep.run (fun () -> top name (definitions[name].Quantified |> List.map (fun _ -> int)))
