/// The .NET methods and classes that implement what Elm libraries leave without a body, found by their attributes.
module DotElm.Compiler.Generate.Library

open System
open System.Collections.Generic
open System.Reflection
open DotElm
open DotElm.Compiler.Checking

/// A method with how many parameters Elm fills, whether it also wants to know where it was called, and the services it needs.
type Binding = {
    Method: MethodInfo
    /// What to call instead when the last argument is an Int written in the code.
    WithLiteral: MethodInfo option
    Filled: int
    Placed: bool
    Needs: System.Type list
    Effects: string list
}
type Library = { Functions: Map<string, Binding>; Types: Map<GlobalName, System.Type> }

let private withLiteral (method: MethodInfo) =
    method.GetCustomAttribute<WithLiteralAttribute>()
    |> Option.ofObj
    |> Option.map (fun mark -> method.DeclaringType.GetMethod mark.Method)

/// Whether a method also wants to know where it was called.
let private isPlaced (parameters: ParameterInfo array) =
    parameters.Length >= 2
    && (let place, range = parameters[parameters.Length - 2], parameters[parameters.Length - 1]
        (place.Name, place.ParameterType) = ("place", typeof<string>)
        && (range.Name, range.ParameterType) = ("range", typeof<int64>))

let load (assemblies: Assembly list) : Library =
    let functions = Dictionary<string, Binding>()
    let types = Dictionary<GlobalName, System.Type>()
    let named package (text: string) =
        // One assembly may have the types of several packages, and says which.
        let package, text =
            match text.IndexOf ' ' with
            | -1 -> package, text
            | at -> text.Substring(0, at), text.Substring(at + 1)
        let parts = text.Split '.' |> List.ofArray
        { Module = { Package = package; Name = List.take (parts.Length - 1) parts }; Name = List.last parts }
    for assembly in assemblies do
        let package =
            match assembly.GetCustomAttribute<ElmPackageAttribute>() with
            | null ->
                invalidArg
                    (nameof assemblies)
                    $"{assembly.GetName().Name} does not say which Elm package it implements. Add [assembly: ElmPackage(\"author/name@version\")]."
            | found -> found.Name
        let add name kind =
            if not (types.TryAdd(named package name, kind)) then
                invalidArg (nameof assemblies) $"{name} has two .NET classes"
        for mark in assembly.GetCustomAttributes<ElmTypeIsAttribute>() do
            add mark.Name mark.Type
        // A library may use a framework that is there only where its programs run. What Elm can see does not mention it.
        let kinds =
            try
                assembly.GetTypes()
            with :? ReflectionTypeLoadException as partial ->
                partial.Types |> Array.filter (isNull >> not)
        for kind in kinds do
            for mark in kind.GetCustomAttributes<ElmTypeAttribute> false do
                add mark.Name kind
            for method in kind.GetMethods(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly) do
                for mark in method.GetCustomAttributes<ElmAttribute> false do
                    let parameters = method.GetParameters()
                    let placed = isPlaced parameters
                    let binding = {
                        Method = method
                        WithLiteral = withLiteral method
                        Filled = (if placed then parameters.Length - 2 else parameters.Length)
                        Placed = placed
                        Needs = [ for need in method.GetCustomAttributes<NeedsAttribute>() -> need.Service ]
                        Effects = [ for effect in method.GetCustomAttributes<EffectAttribute>() -> effect.Name ]
                    }
                    // What replaces JavaScript has names of its own, and a foreign module's function has its package's.
                    let view =
                        if
                            mark.Signature.StartsWith("Elm.Kernel.", StringComparison.Ordinal)
                            || mark.Signature.Contains ':'
                        then
                            mark.Signature
                        else
                            $"{package} {mark.Signature}"
                    if not (functions.TryAdd(view, binding)) then
                        invalidArg (nameof assemblies) $"{mark.Signature} has two .NET methods"
    { Functions = functions |> Seq.map (|KeyValue|) |> Map.ofSeq; Types = types |> Seq.map (|KeyValue|) |> Map.ofSeq }

/// The parameters that arguments of these types fill. A record fills one for each field, in the order of their names.
let filled (kinds: Type list) : Type list =
    kinds
    |> List.collect (function
        | Type.Record(fields, None) -> fields |> Map.toList |> List.map snd
        | kind -> [ kind ])

/// How many Elm arguments the method takes, given its signature.
let arity (binding: Binding) (signature: Type) =
    let rec go count left kind =
        match kind with
        | Type.Function(argument, result) when left > 0 -> go (count + 1) (left - (filled [ argument ]).Length) result
        | _ -> count
    go 0 binding.Filled signature
