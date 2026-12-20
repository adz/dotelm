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
    | Pick of int * Shape list
    | Call of GlobalName * Shape list

type Plan = { Arguments: Shape list; Bits: bool array; Bounded: bool; Sizes: int array }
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
    try Ok { Arguments = List.map (build Set.empty) arguments; Bits = slots.ToArray(); Bounded = bounded; Sizes = [||] }
    with Unsupported reason -> Error reason

/// Recursive data is enumerated by total constructor/list-cell count, not depth. A shared tag
/// chooses a complete argument tuple; scalar slots are reused between mutually exclusive shapes.
let makeSampledUsing (types: Map<GlobalName, TypeDefinition>) (producers: unit -> Map<GlobalName, Definition>) arguments maximum =
    match make types arguments with
    | Ok plan -> Ok plan
    | Error reason when reason.Contains "recursive input" ->
        try
            let mutable work = 0
            let rec finite active kind =
                if Set.contains kind active then false
                else
                    work <- work + 1
                    if work > 20000 then raise (Unsupported "recursive input productivity exceeds the 20000-part bound")
                    let active = Set.add kind active
                    match kind with
                    | t when t = intType || t = boolType || t = Type.Named(core "String" "String", []) -> true
                    | Type.Unit -> true
                    | Type.Tuple items -> List.forall (finite active) items
                    | Type.Record(fields, None) -> fields |> Map.forall (fun _ t -> finite active t)
                    | Type.Named(name, _) when name = core "List" "List" -> true
                    | Type.Named(name, given) ->
                        match Map.tryFind name types with
                        | Some d -> d.Cases |> List.exists (fun (_, fields) -> fields |> List.forall (Types.instantiate d.Parameters given >> finite active))
                        | None -> false
                    | _ -> false
            if not (List.forall (finite Set.empty) arguments) then raise (Unsupported "recursive input type has no finite value")
            let memo = System.Collections.Generic.Dictionary<Type * int, (Shape * int) list>()
            let capped items =
                work <- work + List.length items
                if work > 20000 || List.length items > 512 then raise (Unsupported "recursive shape enumeration exceeds its 512-shape / 20000-part bound")
                items
            let rec fields fuel kinds =
                match kinds with
                | [] -> [ [], 0 ]
                | first :: rest ->
                    [ for head, used in values fuel first do
                        for tail, more in fields (fuel - used) rest do
                            yield head :: tail, used + more ] |> capped
            and values fuel kind =
                match memo.TryGetValue((kind, fuel)) with
                | true, found -> found
                | _ ->
                    let shape form = { Type = kind; Form = form }
                    let result =
                        match kind with
                        | t when t = intType -> [ shape (Whole -1), 0 ]
                        | t when t = boolType -> [ shape (Bit -1), 0 ]
                        | t when t = Type.Named(core "String" "String", []) -> [ shape (Text -1), 0 ]
                        | Type.Unit -> [ shape Unit, 0 ]
                        | Type.Tuple items -> fields fuel items |> List.map (fun (items, size) -> shape (Tuple items), size)
                        | Type.Record(items, None) ->
                            let names, kinds = Map.toList items |> List.unzip
                            fields fuel kinds |> List.map (fun (items, size) -> shape (Record(List.zip names items)), size)
                        | Type.Named(name, [ element ]) when name = core "List" "List" ->
                            (shape Nil, 0) ::
                            (if fuel = 0 then [] else fields (fuel - 1) [ element; kind ] |> List.map (fun (items, size) -> shape (Cons(items[0], items[1])), size + 1))
                        | Type.Named(name, given) ->
                            match Map.tryFind name types with
                            | Some d ->
                                [ for ctor, items in d.Cases do
                                    let cost = if items.IsEmpty then 0 else 1
                                    if cost <= fuel then
                                        for items, size in fields (fuel - cost) (List.map (Types.instantiate d.Parameters given) items) do
                                            yield shape (Case(ctor, given, items)), size + cost ]
                            | None -> raise (Unsupported $"input type {CoreText.typeText kind} is not generated")
                        | _ -> raise (Unsupported $"input type {CoreText.typeText kind} needs a concrete, closed data annotation")
                    let result = capped result
                    memo[(kind, fuel)] <- result
                    result
            let arrows kind =
                let rec go args = function Type.Function(a, b) -> go (a :: args) b | result -> List.rev args, result
                go [] kind
            let producers = producers ()
            let producerMemo = System.Collections.Generic.Dictionary<Type * int, (Shape * int) list>()
            let rec produced fuel kind =
                match producerMemo.TryGetValue((kind, fuel)) with
                | true, found -> found
                | _ ->
                    let home =
                        match kind with
                        | Type.Named(name, _) when name.Module.Package = "elm/core@1.0.5" -> None
                        | Type.Named(name, _) when Map.tryFind name types |> Option.exists (fun d -> not d.Cases.IsEmpty) -> Some name.Module
                        | _ -> None
                    let result =
                        [ for KeyValue(name, definition) in producers do
                            let args, result = arrows definition.Body.Type
                            if Some name.Module = home && result = kind && definition.Quantified.IsEmpty && not (args |> List.exists (function Type.Function _ -> true | _ -> false)) then
                                let recursive = args |> List.filter ((=) kind) |> List.length
                                let cost = if args.IsEmpty then 0 else 1
                                if cost <= fuel && recursive <= 1 then
                                    let rec inputs = function
                                        | [] -> [ [], 0 ]
                                        | first :: rest ->
                                            let options = if first = kind then produced (fuel - cost) kind else values 0 first
                                            [ for item, used in options do
                                                for tail, more in inputs rest do yield item :: tail, used + more ] |> capped
                                    for items, size in inputs args do
                                        yield { Type = kind; Form = Call(name, items) }, size + cost ] |> capped
                    producerMemo[(kind, fuel)] <- result
                    result
            let rec combinations fuel = function
                | [] -> [ [], 0 ]
                | kind :: rest ->
                    [ for head, used in values fuel kind @ produced fuel kind do
                        for tail, more in combinations (fuel - used) rest do yield head :: tail, used + more ] |> capped
            let variants = combinations maximum arguments |> List.sortBy snd
            if variants.IsEmpty then raise (Unsupported $"no finite input within generated size {maximum}; increase the bound")
            let mutable width = 1
            let allocate (items, size) =
                let mutable next = 0
                let slot () = next <- next + 1; next
                let rec assign shape =
                    let form =
                        match shape.Form with
                        | Whole _ -> Whole(slot ())
                        | Bit _ -> Bit(slot ())
                        | Text _ -> Text(slot ())
                        | Tuple items -> Tuple(List.map assign items)
                        | Record items -> Record(items |> List.map (fun (name, item) -> name, assign item))
                        | Case(c, ts, items) -> Case(c, ts, List.map assign items)
                        | Call(name, items) -> Call(name, List.map assign items)
                        | Cons(h, t) -> Cons(assign h, assign t)
                        | other -> other
                    { shape with Form = form }
                let items = List.map assign items
                width <- max width (next + 1)
                items, size
            let variants = variants |> List.map allocate
            let shapes = arguments |> List.mapi (fun index kind -> { Type = kind; Form = Pick(0, variants |> List.map (fun (items, _) -> items[index])) })
            Ok { Arguments = shapes; Bits = Array.create width false; Bounded = true; Sizes = variants |> List.map snd |> List.toArray }
        with Unsupported reason -> Error reason
    | Error reason -> Error reason

let makeSampled types arguments maximum = makeSampledUsing types (fun () -> Map.empty) arguments maximum

let globals (plan: Plan) =
    let rec names shape =
        match shape.Form with
        | Call(name, items) -> Set.add name (Set.unionMany (List.map names items))
        | Tuple items | Case(_, _, items) | Pick(_, items) -> Set.unionMany (List.map names items)
        | Record items -> items |> List.map (snd >> names) |> Set.unionMany
        | Cons(h, t) | Select(_, h, t) -> Set.union (names h) (names t)
        | _ -> Set.empty
    plan.Arguments |> List.map names |> Set.unionMany

let sample (plan: Plan) round (random: Random) =
    let edge = [| 0L; 1L; -1L; Int64.MinValue; Int64.MaxValue; 2L; -2L |]
    if plan.Sizes.Length = 0 then
        plan.Bits |> Array.mapi (fun b bit ->
            if bit then int64 ((round + b) % 2)
            elif round < 3 then edge[round]
            elif round < edge.Length then edge[(round + b) % edge.Length]
            else random.NextInt64(Int64.MinValue, Int64.MaxValue))
    else
        let variant = round % plan.Sizes.Length
        let mode = round / plan.Sizes.Length
        let result = Array.zeroCreate plan.Bits.Length
        let rec fill shape =
            match shape.Form with
            | Whole index ->
                result[index] <-
                    match mode with
                    | 0 -> 0L | 1 -> 1L | 2 -> -1L
                    | 3 -> int64 (index % 3 - 1)
                    | 4 -> int64 (1 - index % 3)
                    | 5 -> 2L | 6 -> -2L
                    | _ -> int64 (((mode - 7) >>> ((index - 1) % 6)) &&& 1)
            | Bit index -> result[index] <- int64 (mode % 2)
            | Text index -> result[index] <- int64 (mode % 3)
            | Pick(index, items) -> result[index] <- int64 variant; fill items[variant]
            | Tuple items | Case(_, _, items) | Call(_, items) -> List.iter fill items
            | Record items -> items |> List.iter (snd >> fill)
            | Cons(h, t) -> fill h; fill t
            | _ -> ()
        List.iter fill plan.Arguments
        result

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
            | Call(name, items) ->
                let head = expr (List.foldBack (fun (item: Shape) rest -> Type.Function(item.Type, rest)) items shape.Type) (Core.Form.Global(name, []))
                if items.IsEmpty then head.Form else Core.Form.Apply(head, List.map build items)
            | Case(constructor, types, items) ->
                let head = expr (List.foldBack (fun (item: Shape) rest -> Type.Function(item.Type, rest)) items shape.Type) (Core.Form.Constructor(constructor, types))
                if items.IsEmpty then head.Form else Core.Form.Apply(head, List.map build items)
            | Nil -> Core.Form.List []
            | Cons(head, tail) ->
                let external' = expr (Type.Function(head.Type, Type.Function(tail.Type, tail.Type))) (Core.Form.External("Elm.Kernel.List.cons", [ head.Type ]))
                Core.Form.Apply(external', [ build head; build tail ])
            | Select(index, yes, no) -> Core.Form.If(bit index, build no, build yes)
            | Pick(index, items) ->
                let equal = expr (Type.Function(intType, Type.Function(intType, boolType))) (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
                let rec pick n =
                    if n = items.Length - 1 then build items[n]
                    else expr shape.Type (Core.Form.If(expr boolType (Core.Form.Apply(equal, [ word index; expr intType (Core.Form.Constant(Constant.Number(Integer(bigint n)))) ])), build items[n], pick (n + 1)))
                (pick 0).Form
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
        | Call(name, items) ->
            let name = String.concat "." (name.Module.Name @ [ name.Name ])
            if items.IsEmpty then name else "(" + String.Join(" ", name :: List.map value items) + ")"
        | Case(constructor, _, []) -> constructor.Name
        | Case(constructor, _, items) -> "(" + String.Join(" ", constructor.Name :: List.map value items) + ")"
        | Nil | Cons _ -> "[" + String.Join(", ", elements shape) + "]"
        | Select(index, yes, no) -> value (if values[index] = 1L then no else yes)
        | Pick(index, items) -> value items[if values[index] >= 0L && values[index] < int64 (items.Length - 1) then int values[index] else items.Length - 1]
    and elements shape : string list =
        match shape.Form with
        | Nil -> []
        | Cons(head, tail) -> value head :: elements tail
        | Select(index, yes, no) -> elements (if values[index] = 1L then no else yes)
        | _ -> failwith "list encoding"
    String.Join(" ", List.map value plan.Arguments)
