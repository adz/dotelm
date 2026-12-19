/// From checked modules to a .NET assembly.
module Termacy.Elm.Compiler.Build

open System
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate

/// An assembly with what the roots and `main` reach, where `main` is the value that is run. All modules must be free of errors. Otherwise, what the libraries do not provide.
let run name (library: Library.Library) catalog (snapshot: Session.Snapshot) (interfaces: Map<ModuleId, Interface>) (roots: GlobalName list) (main: GlobalName option) : Result<byte array, string list> =
    let modules = Session.modules snapshot |> Map.map (fun _ item -> Lower.run (Bootstrap.meanings catalog) interfaces item)
    Emit.run name library (Bootstrap.contents catalog) modules roots main

[<RequireQualifiedAccess>]
type Purpose =
    /// A program that runs this value, such as `Main.main`.
    | Run of string
    /// An assembly for other .NET code, with everything that the application's modules expose.
    | Call

/// Checks an application and makes an assembly of it. Otherwise, every problem as text.
let program (name: string) (catalog: Bootstrap.Catalog) (assemblies: Reflection.Assembly list) (sources: SourceFile list) (purpose: Purpose) : Result<byte array, string> =
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    let make roots main =
        run name (Library.load assemblies) catalog snapshot reply.Interfaces roots main
        |> Result.mapError (fun problems -> String.Join("\n", problems) + "\n")
    if not reply.Diagnostics.IsEmpty then Error(Diagnostics.text reply.Diagnostics)
    else
        match purpose with
        | Purpose.Call ->
            let roots =
                [ for source in sources do
                    for KeyValue(_, info) in reply.Interfaces[source.Id].Values do if info.Kind = ValueKind.Definition then info.Name ]
            make roots None
        | Purpose.Run main ->
            let parts = main.Split '.' |> List.ofArray
            let home, value = List.take (parts.Length - 1) parts, List.last parts
            match sources |> List.tryFind (fun source -> source.Id.Name = home) with
            | Some source when reply.Interfaces[source.Id].Values.ContainsKey value -> make [] (Some { Module = source.Id; Name = value })
            | _ -> Error $"There is no exposed value {main}.\n"

/// Retains lowered modules as well as answers. Recreate it when the library catalog or bindings change; call it serially.
type PropertySession(catalog: Bootstrap.Catalog, assemblies: Reflection.Assembly list) =
    let checker = Checks.Checker(Library.load assemblies, Bootstrap.contents catalog)
    let lowered = Collections.Generic.Dictionary<ModuleId, struct (CheckedModule * Module)>()
    member _.Run(snapshot: Session.Snapshot, reply: Session.Reply, ?quick: bool) : Result<Checks.Report, Diagnostic list> =
        if not reply.Diagnostics.IsEmpty then Error reply.Diagnostics
        else
            let checkedModules = Session.modules snapshot
            let modules = checkedModules |> Map.map (fun id item ->
                match lowered.TryGetValue id with
                | true, struct (before, core) when obj.ReferenceEquals(before, item) -> core
                | _ ->
                    let core = Lower.run (Bootstrap.meanings catalog) reply.Interfaces item
                    lowered[id] <- struct (item, core)
                    core)
            for id in lowered.Keys |> Array.ofSeq do if not (checkedModules.ContainsKey id) then lowered.Remove id |> ignore
            Ok(checker.Run(modules, ?quick = quick))

/// A fresh source check; resident clients keep a PropertySession beside their checking snapshot.
let properties (catalog: Bootstrap.Catalog) (assemblies: Reflection.Assembly list) quick (sources: SourceFile list) : Result<Checks.Report, Diagnostic list> =
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    PropertySession(catalog, assemblies).Run(snapshot, reply, quick = quick)
