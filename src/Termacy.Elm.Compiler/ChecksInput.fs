/// Finite data encodings shared by compiled sampling, symbolic inputs and counterexample display.
module internal Termacy.Elm.Compiler.ChecksInput

open System
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private core name home = { Module = { Package = "elm/core@1.0.5"; Name = [ home ] }; Name = name }
let intType = Type.Named(core "Int" "Basics", [])
let boolType = Type.Named(core "Bool" "Basics", [])
let listType = Type.Named(core "List" "List", [ intType ])

type Shape = { Type: Type; Form: Form }
and Form =
    | Whole of int
    | Text of int
    | Bit of int
    | Unit
    | Tuple of Shape list
    | Record of (string * Shape) list
    | Case of Constructor * Type list * Shape list
    | Nil
    | Cons of Shape * Shape
    | Select of int * Shape * Shape

type Plan = { Arguments: Shape list; Bits: bool array; Bounded: bool }
exception private Unsupported of string

let private texts = [| ""; "a"; "b" |]

let make (types: Map<GlobalName, TypeDefinition>) (arguments: Type list) =
    let slots = ResizeArray<bool>()
    let mutable bounded = false
    let mutable count = 0
    let slot bit = slots.Add bit; slots.Count - 1
    let rec build active kind : Shape =
        count <- count + 1
        if count > 256 then raise (Unsupported "input shape exceeds 256 parts")
        let form =
            match kind with
            | t when t = intType -> Whole(slot false)
            | t when t = boolType -> Bit(slot true)
            | Type.Unit -> Unit
            | Type.Tuple items -> Tuple(List.map (build active) items)
            | Type.Record(fields, None) -> Record(fields |> Map.toList |> List.map (fun (name, t) -> name, build active t))
            | Type.Named(name, [ element ]) when name = core "List" "List" ->
                bounded <- true
                let rec list length =
                    let nil = { Type = kind; Form = Nil }
                    if length = 0 then nil
                    else
                        let select = slot true
                        let head = build active element
                        { Type = kind; Form = Select(select, nil, { Type = kind; Form = Cons(head, list (length - 1)) }) }
                (list 3).Form
            | Type.Named(name, _) when name = core "String" "String" -> Text(slot false)
            | Type.Named(name, _) when name.Module.Package = "elm/core@1.0.5" && List.contains name.Name [ "Float"; "Char" ] ->
                raise (Unsupported $"input type {CoreText.typeText kind} is not generated")
            | Type.Named(name, given) ->
                if Set.contains kind active then raise (Unsupported "recursive input type has no finite bound")
                match Map.tryFind name types with
                | Some definition when not definition.Cases.IsEmpty ->
                    let cases = definition.Cases |> List.map (fun (constructor, fields) ->
                        { Type = kind; Form = Case(constructor, given, List.map (Types.instantiate definition.Parameters given >> build (Set.add kind active)) fields) })
                    let rec select = function
                        | [ case ] -> case
                        | case :: rest -> { Type = kind; Form = Select(slot true, case, select rest) }
                        | [] -> raise (Unsupported "input type has no constructors")
                    (select cases).Form
                | _ -> raise (Unsupported $"input type {CoreText.typeText kind} is not generated")
            | _ -> raise (Unsupported $"input type {CoreText.typeText kind} needs a concrete, closed data annotation")
        { Type = kind; Form = form }
    try Ok { Arguments = List.map (build Set.empty) arguments; Bits = slots.ToArray(); Bounded = bounded }
    with Unsupported reason -> Error reason

let decode (input: Expr) (shape: Shape) =
    let expr kind form : Expr = { Type = kind; Site = 0; Form = form }
    let rec word index =
        if index = 0 then expr intType (Core.Form.Part(input, Step.Head))
        else wordFrom index input
    and wordFrom index target =
        if index = 0 then expr intType (Core.Form.Part(target, Step.Head))
        else wordFrom (index - 1) (expr listType (Core.Form.Part(target, Step.Tail)))
    let bit index =
        let head = expr (Type.Function(intType, Type.Function(intType, boolType))) (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
        expr boolType (Core.Form.Apply(head, [ word index; expr intType (Core.Form.Constant(Constant.Number(Integer 1I))) ]))
    let rec build shape =
        let form =
            match shape.Form with
            | Whole index -> (word index).Form
            | Text index ->
                let literal text = expr shape.Type (Core.Form.Constant(Constant.String text))
                let equal = expr (Type.Function(intType, Type.Function(intType, boolType))) (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
                let rec choose n =
                    if n = texts.Length - 1 then literal texts[n]
                    else expr shape.Type (Core.Form.If(expr boolType (Core.Form.Apply(equal, [ word index; expr intType (Core.Form.Constant(Constant.Number(Integer(bigint n)))) ])), literal texts[n], choose (n + 1)))
                (choose 0).Form
            | Bit index -> (bit index).Form
            | Unit -> Core.Form.Constant Constant.Unit
            | Tuple items -> Core.Form.Tuple(List.map build items)
            | Record fields -> Core.Form.Record(fields |> List.map (fun (name, item) -> name, build item))
            | Case(constructor, types, items) ->
                let head = expr (List.foldBack (fun (item: Shape) rest -> Type.Function(item.Type, rest)) items shape.Type) (Core.Form.Constructor(constructor, types))
                if items.IsEmpty then head.Form else Core.Form.Apply(head, List.map build items)
            | Nil -> Core.Form.List []
            | Cons(head, tail) ->
                let external' = expr (Type.Function(head.Type, Type.Function(tail.Type, tail.Type))) (Core.Form.External("Elm.Kernel.List.cons", [ head.Type ]))
                Core.Form.Apply(external', [ build head; build tail ])
            | Select(index, yes, no) -> Core.Form.If(bit index, build no, build yes)
        expr shape.Type form
    build shape

let show (plan: Plan) (values: int64 array) =
    let rec value shape =
        match shape.Form with
        | Whole index -> let n = values[index].ToString Globalization.CultureInfo.InvariantCulture in if values[index] < 0L then $"({n})" else n
        | Text index -> "\"" + (if values[index] = 0L then texts[0] elif values[index] = 1L then texts[1] else texts[2]) + "\""
        | Bit index -> if values[index] = 1L then "True" else "False"
        | Unit -> "()"
        | Tuple items -> "(" + String.Join(", ", List.map value items) + ")"
        | Record fields -> "{ " + String.Join(", ", fields |> List.map (fun (name, item) -> name + " = " + value item)) + " }"
        | Case(constructor, _, []) -> constructor.Name
        | Case(constructor, _, items) -> "(" + String.Join(" ", constructor.Name :: List.map value items) + ")"
        | Nil | Cons _ -> "[" + String.Join(", ", elements shape) + "]"
        | Select(index, yes, no) -> value (if values[index] = 1L then no else yes)
    and elements shape : string list =
        match shape.Form with
        | Nil -> []
        | Cons(head, tail) -> value head :: elements tail
        | Select(index, yes, no) -> elements (if values[index] = 1L then no else yes)
        | _ -> failwith "list encoding"
    String.Join(" ", List.map value plan.Arguments)
