/// The .NET methods and classes that implement what Elm libraries leave without a body, found by their attributes.
module Termacy.Elm.Compiler.Generate.Library

open System
open System.Collections.Generic
open System.Reflection
open Termacy.Elm
open Termacy.Elm.Compiler.Checking

/// A method with how many Elm arguments it takes, and whether it also wants to know where it was called.
type Binding = { Method: MethodInfo; Arity: int; Placed: bool }
type Library = { Functions: Map<string, Binding>; Types: Map<GlobalName, System.Type> }

let load (assemblies: Assembly list) : Library =
    let functions = Dictionary<string, Binding>()
    let types = Dictionary<GlobalName, System.Type>()
    for assembly in assemblies do
        let package =
            match assembly.GetCustomAttribute<ElmPackageAttribute>() with
            | null -> invalidArg (nameof assemblies) $"{assembly.GetName().Name} does not say which Elm package it implements. Add [assembly: ElmPackage(\"author/name@version\")]."
            | found -> found.Name
        for kind in assembly.GetTypes() do
            for mark in kind.GetCustomAttributes<ElmTypeAttribute> false do
                let parts = mark.Name.Split '.' |> List.ofArray
                let name = { Module = { Package = package; Name = List.take (parts.Length - 1) parts }; Name = List.last parts }
                if not (types.TryAdd(name, kind)) then invalidArg (nameof assemblies) $"{mark.Name} has two .NET classes"
            for method in kind.GetMethods(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly) do
                for mark in method.GetCustomAttributes<ElmAttribute> false do
                    let parameters = method.GetParameters()
                    let placed =
                        parameters.Length >= 2 && parameters[parameters.Length - 2].Name = "place" && parameters[parameters.Length - 1].Name = "range"
                    let binding = { Method = method; Arity = (if placed then parameters.Length - 2 else parameters.Length); Placed = placed }
                    if not (functions.TryAdd(mark.Signature, binding)) then invalidArg (nameof assemblies) $"{mark.Signature} has two .NET methods"
    { Functions = functions |> Seq.map (|KeyValue|) |> Map.ofSeq; Types = types |> Seq.map (|KeyValue|) |> Map.ofSeq }
