/// Turns values of the F# compiler into those of the Elm version, and compares the two part by part. Records match by
/// the names of their fields and unions by the names of their cases, so a new field or case needs nothing here.
module DotElm.Tests.ElmValues

open System
open System.Collections
open System.Collections.Concurrent
open System.Reflection
open System.Text
open DotElm
open DotElm.Compiler
open FSharp.Reflection

/// Looking a type up takes far longer than reading a value of it.
let private remembered (find: 'key -> 'found) =
    let known = ConcurrentDictionary<'key, 'found>()
    fun key -> known.GetOrAdd(key, find)

/// What a record's field in Elm is called in F#, where that is not the same word.
let private fieldNames = [
    "home", "Module"
    "home", "Id"
    "owner", "Type"
    "kind", "Type"
    "payload", "PayloadVariable"
    "message", "MessageVariable"
    "names", "AnnotationNames"
    "problems", "AnnotationProblems"
    "written", "SourceAnnotation"
    "referenced", "ReferencedTypes"
]

/// What a case in F# is called in Elm, where a word like Pattern or Key is not all that differs.
let private caseNames =
    Map.ofList [
        "Any", "Unconstrained"
        "Error", "Err"
        "Left", "LeftFirst"
        "Right", "RightFirst"
        "Non", "NoneFirst"
        "List", "ListOf"
        "String", "Text"
    ]

type private Made = { Name: string; Fields: FieldInfo array; Create: obj array -> obj }

/// How a type of the Elm version is put together.
type private Shape =
    | Listed of item: Type
    | Optional of item: Type
    | Keyed of key: Type * item: Type
    | Members of item: Type
    | Record of Made
    | Cases of Made array
    | Plain

let private made name (kind: Type) =
    let create = kind.GetConstructors()[0]
    let fields = kind.GetFields(BindingFlags.Public ||| BindingFlags.Instance ||| BindingFlags.DeclaredOnly)
    { Name = name; Fields = fields; Create = create.Invoke }

let private word (kind: Type) = kind.Name.Split('`')[0]

let private shapeOf =
    remembered (fun (kind: Type) ->
        let arguments = kind.GetGenericArguments()
        match word kind with
        | "ElmList" -> Listed arguments[0]
        | "Maybe" -> Optional arguments[0]
        | "Dict" -> Keyed(arguments[0], arguments[1])
        | "Set" -> Members arguments[0]
        | "ElmTuple" -> Record(made "" kind)
        | name when name.StartsWith("Record_", StringComparison.Ordinal) -> Record(made "" kind)
        | _ when kind.BaseType = typeof<ElmUnion> ->
            kind.GetNestedTypes()
            |> Array.filter (fun case -> not case.IsAbstract)
            |> Array.map (fun case ->
                made (word case) (if case.ContainsGenericParameters then case.MakeGenericType arguments else case))
            |> Cases
        | _ -> Plain)

/// Some of the compiler's types are its own.
let private anyAccess = BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.Instance

let private isRecord = remembered (fun (kind: Type) -> FSharpType.IsRecord(kind, anyAccess))
let private recordReader = remembered (fun kind -> FSharpValue.PreComputeRecordReader(kind, anyAccess))
let private properties = remembered (fun (kind: Type) -> kind.GetProperties anyAccess)

/// The parts of an F# value in order, whatever it is.
let private parts (value: obj) : obj array =
    match value with
    | :? SourceRange as range ->
        [| range.Start; range.End |]
        |> Array.collect (fun place -> [| int64 place.Offset; int64 place.Line; int64 place.Column |])
        |> Array.map box
    | _ ->
        let kind = value.GetType()
        if FSharpType.IsTuple kind then
            FSharpValue.GetTupleFields value
        elif kind.IsGenericType && kind.GetGenericTypeDefinition() = typedefof<Generic.KeyValuePair<_, _>> then
            properties kind |> Array.map (fun item -> item.GetValue value)
        elif kind.IsGenericType && kind.GetGenericTypeDefinition() = typedefof<Located<_>> then
            Array.rev (recordReader kind value)
        elif isRecord kind then
            recordReader kind value
        else
            failwith $"{kind} has no parts"

/// The field of an F# record that an Elm one calls `name`.
let private fieldOf =
    let find =
        remembered (fun (struct (kind: Type, name: string)) ->
            let named (text: string) =
                kind.GetProperties anyAccess
                |> Array.tryFind (fun item -> String.Equals(item.Name, text, StringComparison.OrdinalIgnoreCase))
            fieldNames
            |> List.filter (fun (elm, _) -> elm = name)
            |> List.map snd
            |> List.append [ name ]
            |> List.tryPick named)
    fun (value: obj) name ->
        match find (struct (value.GetType(), name)) with
        | Some found -> found.GetValue value
        | None -> failwith $"{value.GetType()} has no {name}"

let private unionCase =
    let tag = remembered (fun kind -> FSharpValue.PreComputeUnionTagReader(kind, anyAccess))
    let cases =
        remembered (fun kind ->
            FSharpType.GetUnionCases(kind, anyAccess)
            |> Array.map (fun case -> case.Name, FSharpValue.PreComputeUnionReader(case, anyAccess)))
    fun (value: obj) ->
        let name, read = (cases (value.GetType())).[tag (value.GetType()) value]
        name, read value

let private isUnion = remembered (fun (kind: Type) -> FSharpType.IsUnion(kind, anyAccess))

/// The case that a value has in Elm, with the values for its fields.
let private caseOf (target: Type) (cases: Made array) (value: obj) =
    if not (value :? SourceRange) && isUnion (value.GetType()) then
        let name, values = unionCase value
        let endings = [ ""; "Pattern"; "Key"; "Test"; "Place" ]
        let candidates = List.map ((+) name) endings @ Option.toList (Map.tryFind name caseNames)
        match candidates |> List.tryPick (fun name -> cases |> Array.tryFind (fun case -> case.Name = name)) with
        | Some case -> case, values
        | None -> failwith $"{target} has no {name}"
    else
        let case = Array.exactlyOne cases
        let isWhole =
            case.Fields.Length = 1 && (word case.Fields[0].FieldType).StartsWith("Record_", StringComparison.Ordinal)
        case, (if isWhole then [| value |] else parts value)

let private items (value: obj) = value :?> IEnumerable |> Seq.cast<obj>

let private fieldValues (shape: Made) isTuple value =
    if isTuple then parts value else shape.Fields |> Array.map (fun field -> fieldOf value field.Name)

let private listOf (item: Type) (values: obj array) =
    let typed = Array.CreateInstance(item, values.Length)
    values |> Array.iteri (fun index value -> typed.SetValue(value, index))
    typedefof<ElmList<_>>.MakeGenericType(item).GetMethod("Of").Invoke(null, [| typed |])

/// A function of a module of elm/core for these types.
let private library =
    remembered (fun (struct (target: Type, home: string, key: Type, item: Type)) ->
        let types = if isNull item then [| key |] else [| key; item |]
        let isAny = BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic
        target.Assembly.GetType(home).GetMethod("fromList", isAny).MakeGenericMethod types)

/// What modules offer is large, and one module is imported by many.
let private interfaces = Runtime.CompilerServices.ConditionalWeakTable<obj, obj>()

/// An F# value as one of the type `target` in the Elm version.
let rec toElm (target: Type) (value: obj) : obj =
    match value with
    | :? Checking.Interface -> interfaces.GetValue(value, (fun _ -> converted target value))
    | _ -> converted target value

and private converted target value =
    match shapeOf target with
    | Listed item -> value |> items |> Seq.map (toElm item) |> Array.ofSeq |> listOf item
    | Members item ->
        let all = value |> items |> Seq.map (toElm item) |> Array.ofSeq |> listOf item
        (library (struct (target, "elm_core.Set", item, null))).Invoke(null, [| all |])
    | Keyed(key, item) ->
        let pair = typedefof<ElmTuple<_, _>>.MakeGenericType(key, item)
        let all = value |> items |> Seq.map (toElm pair) |> Array.ofSeq |> listOf pair
        (library (struct (target, "elm_core.Dict", key, item))).Invoke(null, [| all |])
    | Optional item ->
        let case = target.GetNestedType(if isNull value then "Nothing" else "Just").MakeGenericType item
        let given = if isNull value then [||] else [| toElm item (unionCase value |> snd |> Array.head) |]
        let create = case.GetConstructors() |> Array.head
        create.Invoke given
    | Record shape -> fieldValues shape (word target = "ElmTuple") value |> create shape
    | Cases cases ->
        let case, values = caseOf target cases value
        create case values
    | Plain ->
        match value with
        | :? int as whole -> box (int64 whole)
        // Elm's methods refer to others by their numbers.
        | :? Generate.Flat.Method as called -> box (int64 called.Id)
        | :? Rune as character -> string character
        | :? NumericLiteral as number ->
            match number with
            | Integer whole -> string whole
            | FloatingPoint(significand, exponent) -> $"{significand}e{exponent}"
        | _ -> value

and private create shape values =
    Array.map2 (fun (field: FieldInfo) value -> toElm field.FieldType value) shape.Fields values |> shape.Create

let private listItems (list: obj) = list.GetType().GetMethod("ToArray").Invoke(list, null) |> items |> List.ofSeq

let private read (value: obj) name = value.GetType().GetField(name: string).GetValue value

/// A text, or the faults that came instead of it.
let text (result: obj) =
    let held = (made "" (result.GetType())).Fields[0].GetValue result
    match held with
    | :? string as text when word (result.GetType()) = "Ok" -> text
    | :? string as fault -> failwith fault
    | faults -> listItems faults |> List.map string |> String.concat "\n" |> failwith

/// The keys and values of a dictionary in Elm, in order.
let rec private pairs (dictionary: obj) (rest: (obj * obj) list) =
    if (word (dictionary.GetType())).StartsWith("RBEmpty", StringComparison.Ordinal) then
        rest
    else
        pairs (read dictionary "Item4") rest
        |> fun after -> (read dictionary "Item1", read dictionary "Item2") :: after
        |> pairs (read dictionary "Item3")

/// A number after its sign.
let private numberOf (digits: string) =
    if digits.StartsWith '-' then
        match Lexer.number (digits.Substring 1) with
        | Integer whole -> Integer -whole
        | FloatingPoint(significand, exponent) -> FloatingPoint(-significand, exponent)
    else
        Lexer.number digits

/// The first place where a value of the Elm version is not what the F# one is, with both values.
let rec difference (target: Type) (path: string) (ours: obj) (theirs: obj) : string option =
    let several item ours theirs =
        let ours, theirs = List.ofSeq ours, List.ofSeq theirs
        if List.length ours <> List.length theirs then
            let texts = ours |> List.map (sprintf "%A") |> String.concat "\n"
            Some $"{path}: {ours.Length} and {theirs.Length} items\n{texts}\nElm:\n{theirs}"
        else
            Seq.zip ours theirs
            |> Seq.indexed
            |> Seq.tryPick (fun (index, (one, other)) -> difference item $"{path}[{index}]" one other)
    match shapeOf target with
    | Listed item -> several item (items ours) (listItems theirs)
    | Members item -> several item (items ours) (pairs (read theirs "Item0") [] |> List.map fst)
    | Keyed(key, item) ->
        let ours, theirs = items ours |> Seq.map parts |> Array.ofSeq, pairs theirs [] |> Array.ofList
        match several key (Seq.map Array.head ours) (Seq.map fst theirs) with
        | None ->
            Seq.zip ours theirs
            |> Seq.tryPick (fun (one, (key, other)) -> difference item $"{path}[{key}]" one[1] other)
        | found -> found
    | Optional item ->
        match ours, word (theirs.GetType()) with
        | null, "Nothing" -> None
        | null, _ -> Some $"{path}: nothing and {theirs}"
        | _, "Nothing" -> Some $"{path}: {ours} and nothing"
        | _ -> difference item path (unionCase ours |> snd |> Array.head) (read theirs "Item0")
    | Record shape -> fields path shape (fieldValues shape (word target = "ElmTuple") ours) theirs
    | Cases cases ->
        let case, values = caseOf target cases ours
        if word (theirs.GetType()) <> case.Name then
            Some $"{path}: {ours} and {theirs}"
        else
            fields $"{path}.{case.Name}" case values theirs
    | Plain ->
        match ours, theirs with
        | (:? NumericLiteral as number), (:? string as digits) when numberOf digits = number -> None
        | (:? int as whole), (:? int64 as other) when int64 whole = other -> None
        | (:? Generate.Flat.Method as called), (:? int64 as id) when int64 called.Id = id -> None
        | (:? Rune as character), (:? string as text) when string character = text -> None
        | null, _ -> None
        | _ when ours.Equals theirs -> None
        | _ -> Some $"{path}: {ours} and {theirs}"

and private fields path shape values theirs =
    Seq.zip shape.Fields values
    |> Seq.tryPick (fun (field, value) ->
        difference field.FieldType $"{path}.{field.Name}" value (field.GetValue theirs))
