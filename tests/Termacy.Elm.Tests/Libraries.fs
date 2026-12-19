/// Checks the pinned libraries, and small applications beside them, the way a whole project is checked.
module Termacy.Elm.Tests.Libraries

open System
open System.IO
open System.Security.Cryptography
open System.Text
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
let files () = Bootstrap.read root

let build files =
    match Bootstrap.create files with
    | Ok catalog -> catalog
    | Error problems -> failwith (Diagnostics.text problems)
let problemsOf files = match Bootstrap.create files with Ok _ -> [] | Error problems -> problems

/// Replaces the only occurrence of some text in one file.
let change path (before: string) (after: string) (files: Map<string, string>) =
    let text = files[path]
    let parts = text.Split before
    if parts.Length <> 2 then failwith $"'{before}' occurs {parts.Length - 1} times in {path}"
    files.Add(path, String.Join(after, parts))

/// Changes a library source and the hash that pins it, which only a test may do.
let changeSource signatures path before after (files: Map<string, string>) =
    let hash (text: string) = Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))
    let changed = change path before after files
    change signatures (hash files[path]) (hash changed[path]) changed

let parse (text: string) =
    match Parser.parseModule text with
    | Ok tree -> tree
    | Error errors -> failwith $"does not parse: {errors.Head}"

/// Checks every library module and these application modules, each after the ones it imports.
let checkAll catalog (application: string list) : Map<ModuleId, CheckResult> =
    let application =
        application |> List.map (fun text ->
            let tree = parse text
            let name = tree.Header.Value.Name.Value
            { Id = { Package = "app"; Name = name }; Path = String.Join("/", name) + ".elm"; Text = text }, tree)
    let modules = List.toArray (Bootstrap.trees catalog @ application)
    let ids = modules |> Array.map (fun (source, _) -> source.Id)
    let known = Set.ofArray ids
    let edges =
        modules |> Array.map (fun (source, tree) ->
            (Bootstrap.dependencies catalog known source tree).Value |> List.map (fun id -> Array.IndexOf(ids, id)))
    let mutable results = Map.empty
    let mutable available = known |> Seq.map (fun id -> id, Dependency.Blocked(id, None, [])) |> Map.ofSeq
    let mutable origins = Map.empty
    for group in Graph.components modules.Length (fun index -> edges[index]) do
        match group with
        | [ index ] ->
            let source, tree = modules[index]
            let context = (Bootstrap.context catalog source tree available origins).Value
            let result = Checker.checkModule context tree
            results <- results.Add(source.Id, result)
            available <- available.Add(source.Id, result.Dependency)
            origins <- Map.fold (fun all key place -> Map.add key place all) origins result.Origins
        | several -> failwith $"{several.Length} modules import one another"
    results

let errors (results: Map<ModuleId, CheckResult>) = results |> Map.toList |> List.collect (fun (_, result) -> result.Diagnostics)
let find (name: string) (results: Map<ModuleId, CheckResult>) =
    results |> Map.pick (fun id result -> if String.Join(".", id.Name) = name then Some result else None)
let contract name results =
    match (find name results).Dependency with
    | Dependency.Ready contract -> contract
    | Dependency.Blocked _ -> failwith $"{name} has errors"
