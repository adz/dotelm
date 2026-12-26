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
/// Two programs with the same Elm code each have types of their own.
let private known = remembered (fun (_: Type) -> Runtime.CompilerServices.ConditionalWeakTable<obj, obj>())

/// The types converted so far for one value: a type is in each expression that has it. They are not in the table above,
/// as .NET goes through all of a weak table each time it clears up memory, while every other test waits.
type private Converted = Generic.Dictionary<struct (Type * obj), obj>

let private byPlace =
    { new Generic.IEqualityComparer<struct (Type * obj)> with
        member _.Equals(struct (one, value), struct (other, otherValue)) =
            obj.ReferenceEquals(one, other) && obj.ReferenceEquals(value, otherValue)
        member _.GetHashCode(struct (target, value)) =
            HashCode.Combine(target.GetHashCode(), Runtime.CompilerServices.RuntimeHelpers.GetHashCode value)
    }

let rec private convert (types: Converted) (target: Type) (value: obj) : obj =
    match value with
    // What an Elm function gave can go to the next one.
    | _ when target.IsInstanceOfType value -> value
    | :? Checking.Interface -> (known target).GetValue(value, (fun _ -> converted types target value))
    | :? Checking.Type ->
        match types.TryGetValue(struct (target, value)) with
        | true, found -> found
        | _ ->
            let made = converted types target value
            types[struct (target, value)] <- made
            made
    | _ -> converted types target value

and private converted types target value =
    match shapeOf target with
    | Listed item -> value |> items |> Seq.map (convert types item) |> Array.ofSeq |> listOf item
    | Members item ->
        let all = value |> items |> Seq.map (convert types item) |> Array.ofSeq |> listOf item
        (library (struct (target, "elm_core.Set", item, null))).Invoke(null, [| all |])
    | Keyed(key, item) ->
        let pair = typedefof<ElmTuple<_, _>>.MakeGenericType(key, item)
        let all = value |> items |> Seq.map (convert types pair) |> Array.ofSeq |> listOf pair
        (library (struct (target, "elm_core.Dict", key, item))).Invoke(null, [| all |])
    | Optional item ->
        let case = target.GetNestedType(if isNull value then "Nothing" else "Just").MakeGenericType item
        let given = if isNull value then [||] else [| convert types item (unionCase value |> snd |> Array.head) |]
        let create = case.GetConstructors() |> Array.head
        create.Invoke given
    | Record shape -> fieldValues shape (word target = "ElmTuple") value |> create types shape
    | Cases cases ->
        let case, values = caseOf target cases value
        create types case values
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

and private create types shape values =
    Array.map2 (fun (field: FieldInfo) value -> convert types field.FieldType value) shape.Fields values |> shape.Create

/// An F# value as one of the type `target` in the Elm version.
let toElm target value = convert (Converted byPlace) target value

let private listItems (list: obj) = list.GetType().GetMethod("ToArray").Invoke(list, null) |> items |> List.ofSeq

let private read (value: obj) name = value.GetType().GetField(name: string).GetValue value

/// What an `Ok` or an `Err` has.
let inside (result: obj) = (made "" (result.GetType())).Fields[0].GetValue result

/// A text, or the faults that came instead of it.
let text (result: obj) =
    match inside result with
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

/// Where two values differ, as the steps that lead there, and what is there.
type private Difference = { Steps: string list; Said: string }

let private below step found = found |> Option.map (fun it -> { it with Steps = step :: it.Steps })

let private unlike said = Some { Steps = []; Said = said }

/// The value in Elm of each type that was compared part by part. An expression has its type written out in full, and
/// many have the same one. The equality that a program has for its own types is far quicker than going by the names of
/// fields, so that is done once for each type.
type private Types() =
    let isEqual (one: obj) (other: obj) = Equality.Equal<ElmValue>(one :?> ElmValue, other :?> ElmValue, "", 0L)
    let byPlace = Generic.Dictionary<obj, obj>(HashIdentity.Reference)
    let byValue = Generic.Dictionary<Checking.Type, obj>(HashIdentity.Structural)
    member _.IsSame(ours: Checking.Type, theirs: obj) =
        match byPlace.TryGetValue ours with
        | true, found -> obj.ReferenceEquals(found, theirs) || isEqual found theirs
        | _ ->
            match byValue.TryGetValue ours with
            | true, found when isEqual found theirs ->
                byPlace[ours] <- found
                true
            | _ -> false
    member _.Add(ours: Checking.Type, theirs: obj) =
        byPlace[ours] <- theirs
        byValue[ours] <- theirs

let rec private compared (same: Types) (target: Type) (ours: obj) (theirs: obj) =
    let several item ours theirs =
        let ours, theirs = Array.ofSeq ours, Array.ofSeq theirs
        if ours.Length <> theirs.Length then
            let texts = ours |> Array.map (sprintf "%A") |> String.concat "\n"
            unlike $"{ours.Length} and {theirs.Length} items\n{texts}\nElm:\n{List.ofArray theirs}"
        else
            Seq.zip ours theirs
            |> Seq.indexed
            |> Seq.tryPick (fun (index, (one, other)) ->
                match compared same item one other with
                | None -> None
                | found -> below $"[{index}]" found)
    match shapeOf target with
    | Listed item -> several item (items ours) (listItems theirs)
    | Members item -> several item (items ours) (pairs (read theirs "Item0") [] |> List.map fst)
    | Keyed(key, item) ->
        let ours, theirs = items ours |> Seq.map parts |> Array.ofSeq, pairs theirs [] |> Array.ofList
        match several key (Seq.map Array.head ours) (Seq.map fst theirs) with
        | None ->
            Seq.zip ours theirs
            |> Seq.tryPick (fun (one, (key, other)) ->
                match compared same item one[1] other with
                | None -> None
                | found -> below $"[{key}]" found)
        | found -> found
    | Optional item ->
        match ours, word (theirs.GetType()) with
        | null, "Nothing" -> None
        | null, _ -> unlike $"nothing and {theirs}"
        | _, "Nothing" -> unlike $"{ours} and nothing"
        | _ -> compared same item (unionCase ours |> snd |> Array.head) (read theirs "Item0")
    | Record shape -> fields same shape (fieldValues shape (word target = "ElmTuple") ours) theirs
    | Cases cases ->
        match ours with
        | :? Checking.Type as kind when same.IsSame(kind, theirs) -> None
        | _ ->
            let case, values = caseOf target cases ours
            if word (theirs.GetType()) <> case.Name then
                unlike $"{ours} and {theirs}"
            else
                match fields same case values theirs, ours with
                | None, (:? Checking.Type as kind) ->
                    same.Add(kind, theirs)
                    None
                | None, _ -> None
                | found, _ -> below $".{case.Name}" found
    | Plain ->
        match ours, theirs with
        | (:? NumericLiteral as number), (:? string as digits) when numberOf digits = number -> None
        | (:? int as whole), (:? int64 as other) when int64 whole = other -> None
        | (:? Generate.Flat.Method as called), (:? int64 as id) when int64 called.Id = id -> None
        | (:? Rune as character), (:? string as text) when string character = text -> None
        | null, _ -> None
        | _ when ours.Equals theirs -> None
        | _ -> unlike $"{ours} and {theirs}"

and private fields same shape values theirs =
    let mutable found, index = None, 0
    while found.IsNone && index < shape.Fields.Length do
        let field = shape.Fields[index]
        found <- compared same field.FieldType values[index] (field.GetValue theirs)
        if found.IsSome then found <- below $".{field.Name}" found
        index <- index + 1
    found

/// The first place where a value of the Elm version is not what the F# one is, with both values.
let difference (target: Type) (path: string) (ours: obj) (theirs: obj) : string option =
    compared (Types()) target ours theirs
    |> Option.map (fun found -> path + String.concat "" found.Steps + ": " + found.Said)
