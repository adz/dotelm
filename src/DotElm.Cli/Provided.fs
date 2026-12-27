/// What .NET provides to a program, as `Provided.elm` in the compiler reads it.
module DotElm.Cli.Provided

open System
open System.Reflection
open DotElm.Assembling

/// A class in a class has the name of the outer one before it, and none says how many types it is generic in.
let className (kind: System.Type) =
    // Only the definition has a full name while a type that it is given is still open.
    let kind = if kind.IsGenericType then kind.GetGenericTypeDefinition() else kind
    kind.FullName.Split '+' |> Array.map (fun part -> part.Split('`')[0]) |> String.concat "/"

let methodName (method: MethodInfo) = $"{className method.DeclaringType}::{Assembler.NameOf method}"

/// What the text of a program calls it.
let private shortName (kind: System.Type) =
    match kind with
    | _ when kind = typeof<int64> -> "int64"
    | _ when kind = typeof<float> -> "float64"
    | _ when kind = typeof<bool> -> "bool"
    | _ when kind = typeof<string> -> "string"
    | _ -> className kind

/// The class of a type of Elm, with what it is generic in when that is fixed, such as a handle of one .NET class.
let rec private classOf (kind: System.Type) =
    if kind.IsGenericType && not kind.IsGenericTypeDefinition then
        let items = kind.GetGenericArguments() |> Array.map classOf
        $"""{className kind}<{String.Join(",", items)}>"""
    else
        shortName kind

/// The type parameter for which it takes only some types, where Elm takes any.
let private limitOf (method: MethodInfo) : string option =
    method.GetGenericArguments()
    |> Array.tryFind (fun kind ->
        kind.GenericParameterAttributes &&& GenericParameterAttributes.SpecialConstraintMask
        <> GenericParameterAttributes.None
        || kind.GetGenericParameterConstraints().Length > 0)
    |> Option.map _.Name

/// One of the method's own type parameters, or anything else with what it is generic in.
let rec private shape (kind: System.Type) =
    if kind.IsGenericMethodParameter then
        string kind.GenericParameterPosition
    else
        String.concat " " [
            "(" + (if kind.IsArray || kind.IsPointer || kind.IsByRef then "?" else shortName kind)
            for item in kind.GetGenericArguments() do
                shape item
            ")"
        ]

let private line (parts: string list) = String.concat "\t" parts

let rec private assembliesIn (kind: System.Type) : Assembly list = [
    kind.Assembly
    for item in kind.GetGenericArguments() |> Array.filter (_.IsGenericParameter >> not) do
        yield! assembliesIn item
]

let assemblies (library: Library.Library) : Assembly list =
    [
        for kind in library.Types.Values do
            yield! assembliesIn kind
        for binding in library.Functions.Values do
            binding.Method.DeclaringType.Assembly
            yield! binding.Needs |> List.map _.Assembly
    ]
    |> List.distinct

let text (library: Library.Library) : string =
    String.concat "\n" [
        for assembly in assemblies library do
            line [ "assembly"; assembly.FullName ]
        for KeyValue(name, kind) in library.Types do
            let own = String.Join(".", name.Module.Name @ [ name.Name ])
            line [
                "type"
                name.Module.Package
                own
                classOf kind
                if typeof<DotElm.IElmProgram>.IsAssignableFrom kind then "runs" else ""
            ]
        for KeyValue(view, binding) in library.Functions do
            match limitOf binding.Method with
            | Some parameter -> line [ "limited"; view; methodName binding.Method; parameter ]
            | None -> ()
        for KeyValue(view, binding) in library.Functions |> Map.filter (fun _ item -> (limitOf item.Method).IsNone) do
            let takes = binding.Method.GetParameters() |> Array.truncate binding.Filled |> Array.map _.ParameterType
            line [
                "function"
                view
                methodName binding.Method
                binding.WithLiteral |> Option.map methodName |> Option.defaultValue ""
                if binding.Placed then "placed" else ""
                binding.Needs |> List.map className |> String.concat ";"
                string (if binding.Method.IsGenericMethod then binding.Method.GetGenericArguments().Length else 0)
                binding.Method.ReturnType :: List.ofArray takes |> List.map shape |> String.concat " "
            ]
            if not binding.Effects.IsEmpty then line [ "effect"; view; String.concat ";" binding.Effects ]
    ]

/// The assemblies that such a text names.
let assembliesOf (text: string) : Assembly list = [
    for line in text.Split '\n' do
        match line.Split '\t' with
        | [| "assembly"; name |] -> Assembly.Load name
        | _ -> ()
]
