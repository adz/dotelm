/// From checked modules to a .NET assembly.
module Termacy.Elm.Compiler.Build

open System
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate

/// An assembly with what the roots and `main` reach, where `main` is the value that is run. All modules must be free of errors. Otherwise, what the libraries do not provide.
let run (library: Library.Library) catalog (snapshot: Session.Snapshot) (interfaces: Map<ModuleId, Interface>) (roots: GlobalName list) (main: GlobalName option) : Result<byte array, string list> =
    let modules = Session.modules snapshot |> Map.map (fun _ item -> Lower.run (Bootstrap.meanings catalog) interfaces item)
    Emit.run library (Bootstrap.contents catalog) modules roots main

/// Checks an application and makes the program that runs a value of it, such as `Main.main`. Otherwise, every problem as text.
let program (catalog: Bootstrap.Catalog) (assemblies: Reflection.Assembly list) (sources: SourceFile list) (main: string) : Result<byte array, string> =
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    let parts = main.Split '.' |> List.ofArray
    let home = List.take (parts.Length - 1) parts
    if not reply.Diagnostics.IsEmpty then Error(Diagnostics.text reply.Diagnostics)
    else
        match sources |> List.tryFind (fun source -> source.Id.Name = home) with
        | Some source when reply.Interfaces[source.Id].Values.ContainsKey(List.last parts) ->
            run (Library.load assemblies) catalog snapshot reply.Interfaces [] (Some { Module = source.Id; Name = List.last parts })
            |> Result.mapError (fun problems -> String.Join("\n", problems) + "\n")
        | _ -> Error $"There is no exposed value {main}.\n"
