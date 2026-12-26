/// What .NET provides to a program, as `Provided.elm` in the compiler reads it.
module DotElm.Cli.Provided

open System
open System.Reflection
open DotElm.Assembling
open DotElm.Compiler
open DotElm.Compiler.Generate

/// A class in a class has the name of the outer one before it, and none says how many types it is generic in.
let className (kind: System.Type) =
    kind.FullName.Split '+' |> Array.map (fun part -> part.Split('`')[0]) |> String.concat "/"

let methodName (method: MethodInfo) = $"{className method.DeclaringType}::{Assembler.NameOf method}"

/// One of the method's own type parameters, or anything else with what it is generic in.
let rec private shape (kind: System.Type) =
    if kind.IsGenericMethodParameter then
        string kind.GenericParameterPosition
    else
        String.concat " " [
            "("
            for item in kind.GetGenericArguments() do
                shape item
            ")"
        ]

let private line (parts: string list) = String.concat "\t" parts

let private assemblies (library: Library.Library) : Assembly list =
    [
        yield! library.Types.Values |> Seq.map _.Assembly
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
                className kind
                if Emit.runs library name then "runs" else ""
            ]
        for KeyValue(view, binding) in library.Functions do
            let takes = binding.Method.GetParameters() |> Array.truncate binding.Filled |> Array.map _.ParameterType
            line [
                "function"
                view
                methodName binding.Method
                binding.WithLiteral |> Option.map methodName |> Option.defaultValue ""
                if binding.Placed then "placed" else ""
                binding.Needs |> List.map className |> String.concat ";"
                binding.Method.ReturnType :: List.ofArray takes |> List.map shape |> String.concat " "
            ]
    ]

/// The assemblies that such a text names.
let assembliesOf (text: string) : Assembly list = [
    for line in text.Split '\n' do
        match line.Split '\t' with
        | [| "assembly"; name |] -> Assembly.Load name
        | _ -> ()
]
