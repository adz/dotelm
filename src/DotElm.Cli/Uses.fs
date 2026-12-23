/// Questions about the functions of a program: who uses one, what it gets to, and what a change to it can reach.
module DotElm.Cli.Uses

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate

/// Something that watches over functions: a rule or a test, by the name that its result has.
type Guard = { Name: string; Reaches: Set<GlobalName> }

/// One version of a program with its rules and tests.
type Program = {
    Modules: Map<ModuleId, Core.Module>
    Graph: Functions.Graph
    Rules: Guard list
    Tests: Guard list
    Effects: GlobalName -> Emit.Effect list
}

/// `Uses` and `UsedBy` are the direct ones. `Affects` are the functions that can behave differently after a change.
type Answer = {
    Name: GlobalName
    Path: string
    Line: int
    Type: string
    Uses: GlobalName list
    UsedBy: GlobalName list
    Affects: GlobalName list
    Effects: Emit.Effect list
    Rules: string list
    Tests: string list
}

let text (name: GlobalName) = String.Join(".", name.Module.Name) + "." + name.Name

let typeOf (definition: Definition) = TypeText.scheme { Variables = definition.Quantified; Body = definition.Body.Type }

let private isTest (kind: Type) =
    match kind with
    | Type.Named(name, []) -> name.Name = "Test" && name.Module.Name = [ "Test"; "Internal" ]
    | _ -> false

let private isGuard (path: string) =
    path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")

let make catalog (library: Library.Library) (modules: Map<ModuleId, Core.Module>) : Program =
    let graph =
        Functions.Graph(
            Map.ofSeq (
                seq {
                    for owner in modules.Values do
                        for definition in Definitions.ofModule owner do
                            definition.Name, definition
                }
            )
        )
    {
        Modules = modules
        Graph = graph
        Rules = [
            for name, reached in Checks.rules graph modules do
                { Name = text name; Reaches = reached }
        ]
        Tests = [
            for owner in modules.Values do
                if isGuard owner.Path then
                    for definition in Definitions.ofModule owner do
                        if owner.Exports.Contains definition.Name.Name && isTest definition.Body.Type then
                            { Name = text definition.Name; Reaches = Set.ofList (graph.Reached [ definition.Name ]) }
        ]
        Effects = Build.effectsOf catalog library modules
    }

/// The functions of the project itself, without its rules and tests.
let private isOwn (program: Program) (name: GlobalName) =
    name.Module.Package = Project.package && not (isGuard program.Modules[name.Module].Path)

let find (program: Program) (name: string) : GlobalName option =
    program.Graph.Definitions.Keys
    |> Seq.tryFind (fun known -> known.Module.Package = Project.package && text known = name)

let private guards name items =
    items |> List.filter (fun guard -> Set.contains name guard.Reaches) |> List.map _.Name |> List.sort

let about (program: Program) (name: GlobalName) : Answer =
    let owner, definition = Definitions.tryFindIn program.Modules name |> Option.get
    {
        Name = name
        Path = owner.Path
        Line = owner.Sites[definition.Body.Site].Start.Line
        Type = typeOf definition
        Uses = program.Graph.Uses name
        UsedBy = program.Graph.UsedBy name |> List.sort
        Affects = program.Graph.Reaching [ name ] |> List.filter (fun other -> other <> name && isOwn program other)
        Effects = program.Effects name
        Rules = guards name program.Rules
        Tests = guards name program.Tests
    }

/// The shortest way from one function to another, both included. None when it cannot get there.
let way (program: Program) (from: GlobalName) (target: GlobalName) : GlobalName list option =
    let rec search seen (waiting: GlobalName list list) =
        match waiting with
        | [] -> None
        | _ ->
            match waiting |> List.tryFind (fun way -> way.Head = target) with
            | Some way -> Some(List.rev way)
            | None ->
                let folder (seen, next) (way: GlobalName list) =
                    let fresh = program.Graph.Uses way.Head |> List.filter (fun name -> not (Set.contains name seen))
                    Set.union seen (Set.ofList fresh), next @ List.map (fun name -> name :: way) fresh
                waiting |> List.fold folder (seen, []) ||> search
    search (Set.singleton from) [ [ from ] ]

/// The project's own functions that no rule and no test gets to.
let unguarded (program: Program) : GlobalName list =
    let reached = program.Rules @ program.Tests |> List.map _.Reaches |> Set.unionMany
    program.Graph.Definitions.Keys
    |> Seq.filter (fun name -> isOwn program name && not (reached.Contains name))
    |> List.ofSeq
