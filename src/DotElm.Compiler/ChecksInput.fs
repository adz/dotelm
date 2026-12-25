/// Finite data encodings shared by compiled sampling, symbolic inputs and counterexample display.
module internal DotElm.Compiler.ChecksInput

open System
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

let private core primitive =
    let _, home, name = Language.primitives |> List.find (fun (kind, _, _) -> kind = primitive)
    { Module = { Package = Language.corePackage + "@1.0.5"; Name = home }; Name = name }
let intType = Type.Named(core Primitive.Int, [])
let boolType = Type.Named(core Primitive.Bool, [])
let listType = Type.Named(core Primitive.List, [ intType ])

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
    | Function of Shape list * Shape * Shape

type Plan = { Arguments: Shape list; Bits: bool array; Bounded: bool; Sizes: int array }
exception private Unsupported of string

/// A type whose values come from a function that takes a list: `Dict k v` from `Dict.fromList`.
let private fromList kind =
    match kind with
    | Type.Named(name, given) when Language.isCorePackage name.Module.Package ->
        let element =
            match name.Module.Name, name.Name, given with
            | [ "Dict" ], "Dict", [ key; value ] -> Some(Type.Tuple [ key; value ])
            | [ "Set" ], "Set", [ element ]
            | [ "Array" ], "Array", [ element ] -> Some element
            | _ -> None
        element |> Option.map (fun element -> { name with Name = "fromList" }, element)
    | _ -> None

/// The slots of texts. A sample needs them to choose one, but in a proof a text is a token that takes no bits.
let texts (plan: Plan) =
    let found = Collections.Generic.HashSet<int>()
    let rec visit shape =
        match shape.Form with
        | Text slot -> found.Add slot |> ignore
        | Tuple items
        | Case(_, _, items)
        | Pick(_, items)
        | Call(_, items) -> List.iter visit items
        | Record fields -> fields |> List.iter (snd >> visit)
        | Cons(first, second)
        | Select(_, first, second) ->
            visit first
            visit second
        | Function(keys, result, other) -> List.iter visit (result :: other :: keys)
        | Whole _
        | Bit _
        | Unit
        | Nil -> ()
    List.iter visit plan.Arguments
    found

/// The texts that generated cases try: some are numbers, for code that reads what a person typed.
let words = [| ""; "a"; "b"; "0"; "-1"; "12"; "9223372036854775807"; " "; "a b"; " Ab "; "a,b"; "é"; "😀\n" |]

/// Ordinary fractions, and some that show rounding. Infinity and what is no number at all are not among them.
let private fractions = [|
    0I, 0I
    1I, 0I
    -1I, 0I
    5I, -1I
    1I, -1I
    -25I, -2I
    3I, 0I
    100I, 0I
    1I, 9I
    -1I, 9I
    1I, -3I
|]
let private characters = "ab0Z 9,-é\n😀".EnumerateRunes() |> Array.ofSeq

let private isPrimitive wanted kind =
    match kind with
    | Type.Named(name, []) -> Language.primitive name = Some wanted
    | _ -> false

/// What isn't text or a whole number, and what is made from a list, has values to try but no proof.
let private (|Tried|_|) kind =
    if isPrimitive Primitive.Float kind || isPrimitive Primitive.Char kind || (fromList kind).IsSome then
        Some()
    else
        None

/// One value out of a few samples.
let private (|Sampled|_|) kind =
    if [ Primitive.String; Primitive.Float; Primitive.Char ] |> List.exists (fun one -> isPrimitive one kind) then
        Some()
    else
        None

let private (|MadeFromList|_|) kind =
    fromList kind |> Option.map (fun (make, element) -> make, Type.Named(core Primitive.List, [ element ]))

let private needsAnnotation kind =
    raise (Unsupported $"input type {CoreText.typeText kind} needs a concrete, closed data annotation")

/// What a slot of this type can hold.
let private samples kind : Constant array =
    if isPrimitive Primitive.Float kind then fractions |> Array.map (FloatingPoint >> Constant.Number)
    elif isPrimitive Primitive.Char kind then characters |> Array.map Constant.Char
    else words |> Array.map Constant.String

/// Which of them a round tries in a slot: first the same one everywhere, later different ones.
let private sampleFor (samples: Constant array) round slot =
    int64 ((round + round / samples.Length * slot) % samples.Length)
let private wordFor round slot = sampleFor (samples (Type.Named(core Primitive.String, []))) round slot

let rec private comparable (types: Map<GlobalName, TypeDefinition>) active kind =
    if Set.contains kind active then
        true
    elif Set.count active >= 256 then
        false
    else
        let active = Set.add kind active
        match kind with
        | Type.Function _ -> false
        | Type.Tuple items -> List.forall (comparable types active) items
        | Type.Record(fields, _) -> fields |> Map.forall (fun _ t -> comparable types active t)
        | Type.Named(name, given) ->
            match Map.tryFind name types with
            | Some d ->
                d.Cases
                |> List.forall (fun (_, fields) ->
                    fields |> List.forall (Types.instantiate d.Parameters given >> comparable types active))
            | None -> List.forall (comparable types active) given
        | _ -> true

/// A made function answers by comparing what it is given.
let private needsComparable types args =
    if not (List.forall (comparable types Set.empty) args) then
        raise (Unsupported "function domains containing functions are not generated")

let make (types: Map<GlobalName, TypeDefinition>) (arguments: Type list) =
    let slots = ResizeArray<bool>()
    let mutable bounded = false
    let mutable count = 0
    let slot bit =
        slots.Add bit
        slots.Count - 1
    let rec build active kind : Shape =
        count <- count + 1
        if count > 256 then raise (Unsupported "input shape exceeds 256 parts")
        let form =
            match kind with
            | t when t = intType -> Whole(slot false)
            | t when t = boolType -> Bit(slot true)
            | Type.Unit -> Unit
            | Type.Function _ ->
                let args, result = Arrows.split kind
                needsComparable types args
                Function(List.map (build active) args, build active result, build active result)
            | Type.Tuple items -> Tuple(List.map (build active) items)
            | Type.Record(fields, None) ->
                Record(fields |> Map.toList |> List.map (fun (name, t) -> name, build active t))
            | Type.Named(name, [ element ]) when Language.primitive name = Some Primitive.List ->
                bounded <- true
                let rec list length =
                    let nil = { Type = kind; Form = Nil }
                    if length = 0 then
                        nil
                    else
                        let select = slot true
                        let head = build active element
                        {
                            Type = kind
                            Form = Select(select, nil, { Type = kind; Form = Cons(head, list (length - 1)) })
                        }
                (list 3).Form
            | Type.Named(name, _) when Language.primitive name = Some Primitive.String -> Text(slot false)
            | Tried -> raise (Unsupported "recursive input: these are tried, not proved")
            | Type.Named(name, given) ->
                if Set.contains kind active then raise (Unsupported "recursive input type has no finite bound")
                match Map.tryFind name types with
                | Some definition when not definition.Cases.IsEmpty ->
                    let cases =
                        definition.Cases
                        |> List.map (fun (constructor, fields) -> {
                            Type = kind
                            Form =
                                Case(
                                    constructor,
                                    given,
                                    List.map
                                        (Types.instantiate definition.Parameters given >> build (Set.add kind active))
                                        fields
                                )
                        })
                    let rec select =
                        function
                        | [ case ] -> case
                        | case :: rest -> { Type = kind; Form = Select(slot true, case, select rest) }
                        | [] -> raise (Unsupported "input type has no constructors")
                    (select cases).Form
                | _ -> raise (Unsupported $"input type {CoreText.typeText kind} is not generated")
            | _ -> needsAnnotation kind
        { Type = kind; Form = form }
    try
        Ok { Arguments = List.map (build Set.empty) arguments; Bits = slots.ToArray(); Bounded = bounded; Sizes = [||] }
    with Unsupported reason ->
        Error reason

/// Recursive data is enumerated by total constructor/list-cell count, not depth. A shared tag
/// chooses a complete argument tuple; scalar slots are reused between mutually exclusive shapes.
let private makeSampledUsing
    (types: Map<GlobalName, TypeDefinition>)
    (producers: unit -> Map<GlobalName, Definition>)
    arguments
    maximum
    =
    match make types arguments with
    | Ok plan -> Ok plan
    | Error reason when reason.Contains "recursive input" ->
        try
            let mutable work = 0
            let rec finite active kind =
                if Set.contains kind active then
                    false
                else
                    work <- work + 1
                    if work > 20000 then raise (Unsupported "recursive input productivity exceeds the 20000-part bound")
                    let active = Set.add kind active
                    match kind with
                    | t when t = intType || t = boolType || t = Type.Named(core Primitive.String, []) -> true
                    | Tried -> true
                    | Type.Unit -> true
                    | Type.Function(a, b) -> finite active a && finite active b
                    | Type.Tuple items -> List.forall (finite active) items
                    | Type.Record(fields, None) -> fields |> Map.forall (fun _ t -> finite active t)
                    | Type.Named(name, _) when Language.primitive name = Some Primitive.List -> true
                    | Type.Named(name, given) ->
                        match Map.tryFind name types with
                        | Some d ->
                            d.Cases
                            |> List.exists (fun (_, fields) ->
                                fields |> List.forall (Types.instantiate d.Parameters given >> finite active))
                        | None -> false
                    | _ -> false
            if not (List.forall (finite Set.empty) arguments) then
                raise (Unsupported "recursive input type has no finite value")
            let memo = System.Collections.Generic.Dictionary<Type * int, (Shape * int) list>()
            let capped items =
                work <- work + List.length items
                if work > 20000 || List.length items > 512 then
                    raise (Unsupported "recursive shape enumeration exceeds its 512-shape / 20000-part bound")
                items
            let rec fields fuel kinds =
                match kinds with
                | [] -> [ [], 0 ]
                | first :: rest ->
                    [
                        for head, used in values fuel first do
                            for tail, more in fields (fuel - used) rest do
                                yield head :: tail, used + more
                    ]
                    |> capped
            and values fuel kind =
                match memo.TryGetValue((kind, fuel)) with
                | true, found -> found
                | _ ->
                    let shape form = { Type = kind; Form = form }
                    let result =
                        match kind with
                        | t when t = intType -> [ shape (Whole -1), 0 ]
                        | t when t = boolType -> [ shape (Bit -1), 0 ]
                        | Sampled -> [ shape (Text -1), 0 ]
                        | MadeFromList(make, list) ->
                            values fuel list |> List.map (fun (items, size) -> shape (Call(make, [ items ])), size)
                        | Type.Unit -> [ shape Unit, 0 ]
                        | Type.Function _ ->
                            let args, result = Arrows.split kind
                            needsComparable types args
                            fields fuel (args @ [ result; result ])
                            |> List.map (fun (items, size) ->
                                shape (
                                    Function(List.take args.Length items, items[args.Length], items[args.Length + 1])
                                ),
                                size)
                        | Type.Tuple items ->
                            fields fuel items |> List.map (fun (items, size) -> shape (Tuple items), size)
                        | Type.Record(items, None) ->
                            let names, kinds = Map.toList items |> List.unzip
                            fields fuel kinds
                            |> List.map (fun (items, size) -> shape (Record(List.zip names items)), size)
                        | Type.Named(name, [ element ]) when Language.primitive name = Some Primitive.List ->
                            (shape Nil, 0)
                            :: (if fuel = 0 then
                                    []
                                else
                                    fields (fuel - 1) [ element; kind ]
                                    |> List.map (fun (items, size) -> shape (Cons(items[0], items[1])), size + 1))
                        | Type.Named(name, given) ->
                            match Map.tryFind name types with
                            | Some d -> [
                                for ctor, items in d.Cases do
                                    let cost = if items.IsEmpty then 0 else 1
                                    if cost <= fuel then
                                        for items, size in
                                            fields (fuel - cost) (List.map (Types.instantiate d.Parameters given) items) do
                                            yield shape (Case(ctor, given, items)), size + cost
                              ]
                            | None -> raise (Unsupported $"input type {CoreText.typeText kind} is not generated")
                        | _ -> needsAnnotation kind
                    let result = capped result
                    memo[(kind, fuel)] <- result
                    result
            let producers = producers ()
            let producerMemo = System.Collections.Generic.Dictionary<Type * int, (Shape * int) list>()
            let rec produced fuel kind =
                match producerMemo.TryGetValue((kind, fuel)) with
                | true, found -> found
                | _ ->
                    let home =
                        match kind with
                        | Type.Named(name, _) when Language.isCorePackage name.Module.Package -> None
                        | Type.Named(name, _) when
                            Map.tryFind name types |> Option.exists (fun d -> not d.Cases.IsEmpty)
                            ->
                            Some name.Module
                        | _ -> None
                    let result =
                        [
                            for KeyValue(name, definition) in producers do
                                let args, result = Arrows.split definition.Body.Type
                                if
                                    Some name.Module = home
                                    && result = kind
                                    && definition.Quantified.IsEmpty
                                    && not (
                                        args
                                        |> List.exists (function
                                            | Type.Function _ -> true
                                            | _ -> false)
                                    )
                                then
                                    let recursive = args |> List.filter ((=) kind) |> List.length
                                    let cost = if args.IsEmpty then 0 else 1
                                    if cost <= fuel && recursive <= 1 then
                                        let rec inputs =
                                            function
                                            | [] -> [ [], 0 ]
                                            | first :: rest ->
                                                let options =
                                                    if first = kind then produced (fuel - cost) kind else values 0 first
                                                [
                                                    for item, used in options do
                                                        for tail, more in inputs rest do
                                                            yield item :: tail, used + more
                                                ]
                                                |> capped
                                        for items, size in inputs args do
                                            yield { Type = kind; Form = Call(name, items) }, size + cost
                        ]
                        |> capped
                    producerMemo[(kind, fuel)] <- result
                    result
            let rec combinations fuel =
                function
                | [] -> [ [], 0 ]
                | kind :: rest ->
                    [
                        for head, used in values fuel kind @ produced fuel kind do
                            for tail, more in combinations (fuel - used) rest do
                                yield head :: tail, used + more
                    ]
                    |> capped
            let variants = combinations maximum arguments |> List.sortBy snd
            if variants.IsEmpty then
                raise (Unsupported $"no finite input within generated size {maximum}; increase the bound")
            let mutable width = 1
            let allocate (items, size) =
                let mutable next = 0
                let slot () =
                    next <- next + 1
                    next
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
                        | Function(keys, yes, no) -> Function(List.map assign keys, assign yes, assign no)
                        | Cons(h, t) -> Cons(assign h, assign t)
                        | other -> other
                    { shape with Form = form }
                let items = List.map assign items
                width <- max width (next + 1)
                items, size
            let variants = variants |> List.map allocate
            let shapes =
                arguments
                |> List.mapi (fun index kind -> {
                    Type = kind
                    Form = Pick(0, variants |> List.map (fun (items, _) -> items[index]))
                })
            Ok {
                Arguments = shapes
                Bits = Array.create width false
                Bounded = true
                Sizes = variants |> List.map snd |> List.toArray
            }
        with Unsupported reason ->
            Error reason
    | Error reason -> Error reason

/// With many parts there are too many shapes, and then smaller ones are tried: that says more than trying none.
let rec makeSampledWithin types producers arguments maximum =
    match makeSampledUsing types producers arguments maximum with
    | Error reason when maximum > 0 && reason.Contains "enumeration exceeds" ->
        makeSampledWithin types producers arguments (maximum - 1)
    | made -> made

let makeSampled types arguments maximum = makeSampledWithin types (fun () -> Map.empty) arguments maximum

let globals (plan: Plan) =
    let rec names shape =
        match shape.Form with
        | Call(name, items) -> Set.add name (Set.unionMany (List.map names items))
        | Tuple items
        | Case(_, _, items)
        | Pick(_, items) -> Set.unionMany (List.map names items)
        | Function(keys, yes, no) -> Set.unionMany (List.map names (yes :: no :: keys))
        | Record items -> items |> List.map (snd >> names) |> Set.unionMany
        | Cons(h, t)
        | Select(_, h, t) -> Set.union (names h) (names t)
        | _ -> Set.empty
    plan.Arguments |> List.map names |> Set.unionMany

let functionRuleOutputs (rules: Map<Type, 'rule list>) (plan: Plan) =
    let rec parts shape =
        let children =
            match shape.Form with
            | Tuple items
            | Case(_, _, items)
            | Pick(_, items)
            | Call(_, items) -> items
            | Record fields -> List.map snd fields
            | Cons(a, b)
            | Select(_, a, b) -> [ a; b ]
            | _ -> []
        (match Map.tryFind shape.Type rules with
         | Some found -> [ shape, found ]
         | None -> [])
        @ List.collect parts children
    let rec collect shape =
        match shape.Form with
        | Function(keys, yes, no) -> parts yes @ parts no @ List.collect collect (yes :: no :: keys)
        | Tuple items
        | Case(_, _, items)
        | Pick(_, items)
        | Call(_, items) -> List.collect collect items
        | Record fields -> fields |> List.collect (snd >> collect)
        | Cons(a, b)
        | Select(_, a, b) -> collect a @ collect b
        | _ -> []
    List.collect collect plan.Arguments

let functionResults (plan: Plan) =
    let rec collect shape =
        match shape.Form with
        | Function(keys, yes, no) -> yes.Type :: List.collect collect (yes :: no :: keys)
        | Tuple items
        | Case(_, _, items)
        | Pick(_, items)
        | Call(_, items) -> List.collect collect items
        | Record fields -> fields |> List.collect (snd >> collect)
        | Cons(a, b)
        | Select(_, a, b) -> collect a @ collect b
        | _ -> []
    List.collect collect plan.Arguments

/// Any whole number of 64 bits.
let private whole (random: Axial.IRandom) =
    let bytes = Array.zeroCreate 8
    random.NextBytes bytes
    BitConverter.ToInt64 bytes

let sample (plan: Plan) round (random: Axial.IRandom) =
    let edge = [| 0L; 1L; -1L; Int64.MinValue; Int64.MaxValue; 2L; -2L |]
    if plan.Sizes.Length = 0 then
        let texts = texts plan
        plan.Bits
        |> Array.mapi (fun b bit ->
            if texts.Contains b then wordFor round b
            elif bit then int64 ((round + b) % 2)
            elif round < 3 then edge[round]
            elif round < edge.Length then edge[(round + b) % edge.Length]
            elif round = 7 then int64 (b % 2)
            elif round = 8 then int64 (1 - b % 2)
            else whole random)
    else
        let variant = round % plan.Sizes.Length
        let mode = round / plan.Sizes.Length
        let result = Array.zeroCreate plan.Bits.Length
        let rec fill shape =
            match shape.Form with
            | Whole index ->
                result[index] <-
                    match mode with
                    | 0 -> 0L
                    | 1 -> 1L
                    | 2 -> -1L
                    | 3 -> int64 (index % 3 - 1)
                    | 4 -> int64 (1 - index % 3)
                    | 5 -> 2L
                    | 6 -> -2L
                    // Large ones, and large ones among small ones, for sums that go wrong.
                    | 7 -> Int64.MaxValue
                    | 8 -> Int64.MinValue
                    | 9 -> edge[index % edge.Length]
                    | _ -> int64 (((mode - 10) >>> ((index - 1) % 6)) &&& 1)
            | Bit index -> result[index] <- int64 (mode % 2)
            | Text index -> result[index] <- sampleFor (samples shape.Type) mode index
            | Pick(index, items) ->
                result[index] <- int64 variant
                fill items[variant]
            | Tuple items
            | Case(_, _, items)
            | Call(_, items) -> List.iter fill items
            | Function(keys, yes, no) -> List.iter fill (yes :: no :: keys)
            | Record items -> items |> List.iter (snd >> fill)
            | Cons(h, t) ->
                fill h
                fill t
            | _ -> ()
        List.iter fill plan.Arguments
        result

/// A function of the project has one type here; one that makes a dictionary takes the types in it.
let private typesGiven kind =
    match kind with
    | Type.Named(_, given) when (fromList kind).IsSome -> given
    | _ -> []

let private expr kind form : Expr = { Type = kind; Site = 0; Form = form }

/// Whether the first of the numbers is this one.
let isWord (input: Expr) (number: int) : Expr =
    let equal = Type.Function(intType, Type.Function(intType, boolType))
    let first = expr intType (Core.Form.Part(input, Step.Head))
    let wanted = expr intType (Core.Form.Constant(Constant.Number(Integer(bigint number))))
    expr
        boolType
        (Core.Form.Apply(expr equal (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ])), [ first; wanted ]))

/// Makes the value of a shape from the values of its parts, in the order of `parts`.
let assemble fresh (shape: Shape) (values: Expr list) =
    let made (head: Core.Form) =
        let head = expr (Arrows.make (values |> List.map _.Type) shape.Type) head
        if values.IsEmpty then head.Form else Core.Form.Apply(head, values)
    let form =
        match shape.Form with
        | Unit -> Core.Form.Constant Constant.Unit
        | Tuple _ -> Core.Form.Tuple values
        | Record fields -> Core.Form.Record(List.zip (List.map fst fields) values)
        | Call(name, _) -> made (Core.Form.Global(name, typesGiven shape.Type))
        | Case(constructor, types, _) -> made (Core.Form.Constructor(constructor, types))
        | Nil -> Core.Form.List []
        | Cons(head, _) -> made (Core.Form.External("Elm.Kernel.List.cons", [ head.Type ]))
        | Function(keys, _, _) ->
            let expected, results = List.splitAt keys.Length values
            let parameters =
                keys |> List.mapi (fun index key -> { Local = fresh (); Name = $"arg{index + 1}"; Type = key.Type })
            let tuple (values: Expr list) =
                match values with
                | [ one ] -> one
                | _ -> expr (Type.Tuple(values |> List.map _.Type)) (Core.Form.Tuple values)
            let given = parameters |> List.map (fun item -> expr item.Type (Core.Form.Local(item.Local, [])))
            let actual, expected = tuple given, tuple expected
            let kind = Type.Function(actual.Type, Type.Function(actual.Type, boolType))
            let equal = expr kind (Core.Form.External("Elm.Kernel.Utils.equal", [ actual.Type ]))
            let condition = expr boolType (Core.Form.Apply(equal, [ actual; expected ]))
            let yes, no = results[0], results[1]
            Core.Form.Lambda(parameters, expr yes.Type (Core.Form.If(condition, yes, no)))
        | Whole _
        | Bit _
        | Text _
        | Select _
        | Pick _ -> invalidOp "A slot and a choice have no parts."
    expr shape.Type form

/// The shapes that a value is directly made of.
let parts shape =
    match shape.Form with
    | Tuple items
    | Case(_, _, items)
    | Call(_, items) -> items
    | Record fields -> List.map snd fields
    | Cons(head, tail) -> [ head; tail ]
    | Function(keys, yes, no) -> keys @ [ yes; no ]
    | Whole _
    | Bit _
    | Text _
    | Unit
    | Nil
    | Select _
    | Pick _ -> []

let decode (input: Expr) (shape: Shape) =
    let rec word index = if index = 0 then expr intType (Core.Form.Part(input, Step.Head)) else wordFrom index input
    and wordFrom index target =
        if index = 0 then
            expr intType (Core.Form.Part(target, Step.Head))
        else
            wordFrom (index - 1) (expr listType (Core.Form.Part(target, Step.Tail)))
    let bit index =
        let head =
            expr
                (Type.Function(intType, Type.Function(intType, boolType)))
                (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
        expr
            boolType
            (Core.Form.Apply(head, [ word index; expr intType (Core.Form.Constant(Constant.Number(Integer 1I))) ]))
    let mutable nextLocal = 4000000
    let fresh () =
        nextLocal <- nextLocal + 1
        nextLocal
    let rec build shape =
        let form =
            match shape.Form with
            | Whole index -> (word index).Form
            | Text index ->
                let literal n = expr shape.Type (Core.Form.Constant(Array.item n (samples shape.Type)))
                let equal =
                    expr
                        (Type.Function(intType, Type.Function(intType, boolType)))
                        (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
                let rec choose n =
                    if n = (samples shape.Type).Length - 1 then
                        literal n
                    else
                        expr
                            shape.Type
                            (Core.Form.If(
                                expr
                                    boolType
                                    (Core.Form.Apply(
                                        equal,
                                        [
                                            word index
                                            expr intType (Core.Form.Constant(Constant.Number(Integer(bigint n))))
                                        ]
                                    )),
                                literal n,
                                choose (n + 1)
                            ))
                (choose 0).Form
            | Bit index -> (bit index).Form
            | Select(index, yes, no) -> Core.Form.If(bit index, build no, build yes)
            | Pick(index, items) ->
                let equal =
                    expr
                        (Type.Function(intType, Type.Function(intType, boolType)))
                        (Core.Form.External("Elm.Kernel.Utils.equal", [ intType ]))
                let rec pick n =
                    if n = items.Length - 1 then
                        build items[n]
                    else
                        expr
                            shape.Type
                            (Core.Form.If(
                                expr
                                    boolType
                                    (Core.Form.Apply(
                                        equal,
                                        [
                                            word index
                                            expr intType (Core.Form.Constant(Constant.Number(Integer(bigint n))))
                                        ]
                                    )),
                                build items[n],
                                pick (n + 1)
                            ))
                (pick 0).Form
            | _ -> (assemble fresh shape (List.map build (parts shape))).Form
        expr shape.Type form
    build shape

/// A sample as Elm writes it.
let private sampleText kind (index: int64) =
    let samples = samples kind
    let chosen = if index >= 0L && index < int64 samples.Length then samples[int index] else Array.last samples
    match chosen with
    | Constant.Number(FloatingPoint(significand, exponent)) ->
        let number = Double.Parse($"{significand}e{exponent}", Globalization.CultureInfo.InvariantCulture)
        let text = number.ToString Globalization.CultureInfo.InvariantCulture
        if number < 0. then $"({text})" else text
    | Constant.Char character when character.Value = 10 -> "'\\n'"
    | Constant.Char character -> $"'{character}'"
    | Constant.String text -> "\"" + text.Replace("\n", "\\n") + "\""
    | _ -> invalidOp "A slot holds a text, a character or a fraction."

let show (plan: Plan) (values: int64 array) =
    let rec value shape =
        match shape.Form with
        | Whole index ->
            let n = values[index].ToString Globalization.CultureInfo.InvariantCulture in
            if values[index] < 0L then $"({n})" else n
        | Text index -> sampleText shape.Type values[index]
        | Bit index -> if values[index] = 1L then "True" else "False"
        | Unit -> "()"
        | Function(keys, yes, no) ->
            let args = keys |> List.mapi (fun i _ -> $"arg{i + 1}")
            let tuple items =
                match items with
                | [ one ] -> one
                | _ -> "(" + String.concat ", " items + ")"
            "(\\"
            + String.concat " " args
            + " -> if "
            + tuple args
            + " == "
            + tuple (List.map value keys)
            + " then "
            + value yes
            + " else "
            + value no
            + ")"
        | Tuple items -> "(" + String.Join(", ", List.map value items) + ")"
        | Record fields ->
            "{ " + String.Join(", ", fields |> List.map (fun (name, item) -> name + " = " + value item)) + " }"
        | Call(name, items) ->
            let name = String.concat "." (name.Module.Name @ [ name.Name ])
            if items.IsEmpty then name else "(" + String.Join(" ", name :: List.map value items) + ")"
        | Case(constructor, _, []) -> constructor.Name
        | Case(constructor, _, items) -> "(" + String.Join(" ", constructor.Name :: List.map value items) + ")"
        | Nil
        | Cons _ -> "[" + String.Join(", ", elements shape) + "]"
        | Select(index, yes, no) -> value (if values[index] = 1L then no else yes)
        | Pick(index, items) ->
            value
                items[if values[index] >= 0L && values[index] < int64 (items.Length - 1) then
                          int values[index]
                      else
                          items.Length - 1]
    and elements shape : string list =
        match shape.Form with
        | Nil -> []
        | Cons(head, tail) -> value head :: elements tail
        | Select(index, yes, no) -> elements (if values[index] = 1L then no else yes)
        | _ -> failwith "list encoding"
    String.Join(" ", List.map value plan.Arguments)
