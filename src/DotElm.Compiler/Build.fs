/// From checked modules to a .NET assembly.
module DotElm.Compiler.Build

open System
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Programs

type Cache = private {
    Catalog: Bootstrap.Catalog option
    Modules: Map<ModuleId, CheckedModule * Core.Module>
    Library: Library.Library option
    Generated: Incremental.Cache
}

type Work = { Lowered: ModuleId list; Compiled: ModuleId list }

let empty = { Catalog = None; Modules = Map.empty; Library = None; Generated = Incremental.empty }

/// Keeps the lowered modules but not anything generated. A run evaluates a private value whose code changes between calls,
/// so generated parts and the linked entry must not be reused, while the lowered core of unchanged modules may be.
let withoutGenerated (cache: Cache) = { cache with Generated = Incremental.empty }

/// Keeps core for modules whose checking inputs have not changed. Old caches remain usable with old snapshots.
let prepare catalog (snapshot: Session.Snapshot) interfaces (cache: Cache) =
    let worked = ResizeArray<ModuleId>()
    let sameCatalog = cache.Catalog |> Option.exists (fun previous -> obj.ReferenceEquals(previous, catalog))
    let meanings = Bootstrap.meanings catalog
    let modules =
        Session.modules snapshot
        |> Map.map (fun id item ->
            match Map.tryFind id cache.Modules with
            | Some(previous, core) when sameCatalog && obj.ReferenceEquals(previous, item) -> item, core
            | _ ->
                worked.Add id
                item, Lower.run meanings interfaces item)
    {
        Catalog = Some catalog
        Modules = modules
        Library = cache.Library
        Generated = if sameCatalog then cache.Generated else Incremental.empty
    },
    Map.map (fun _ (_, core) -> core) modules,
    List.ofSeq worked

/// A development image made of cached module assemblies. Release builds still use `run`.
let incremental
    name
    library
    catalog
    snapshot
    interfaces
    (roots: GlobalName list)
    (main: GlobalName option)
    cache
    (valueMain: bool)
    (watched: bool)
    =

    let cache, original, lowered = prepare catalog snapshot interfaces cache
    let modules = if watched then Watched.run original else original
    let missing =
        roots @ Option.toList main |> List.filter (fun name -> Definitions.tryFindIn modules name |> Option.isNone)
    if not missing.IsEmpty then
        Error [ for name in missing -> $"""There is no definition {String.Join(".", name.Module.Name)}.{name.Name}.""" ]
    else
        let generated =
            if not watched && cache.Library |> Option.exists ((=) library) then cache.Generated else Incremental.empty
        // What an importer can name of a module: its exported types and the types its exported values mention.
        let publicTypes =
            interfaces
            |> Map.map (fun id contract ->
                Set.union
                    (contract.Types |> Map.toList |> List.map fst |> Set.ofList)
                    (contract.ReferencedTypes
                     |> Map.toList
                     |> List.map fst
                     |> List.filter (fun name -> name.Module = id)
                     |> List.map _.Name
                     |> Set.ofList))
        Incremental.build name library (Bootstrap.contents catalog) modules roots main publicTypes generated valueMain
        |> Result.map (fun (generated, bundle, compiled) ->
            { cache with Library = Some library; Generated = generated },
            bundle,
            { Lowered = lowered; Compiled = compiled })

/// An assembly with what the roots and `main` reach, where `main` is the value that is run. All modules must be free of errors. Otherwise, what the libraries do not provide.
let run
    name
    (library: Library.Library)
    catalog
    (snapshot: Session.Snapshot)
    (interfaces: Map<ModuleId, Interface>)
    (roots: GlobalName list)
    (main: GlobalName option)
    : Result<byte array, string list> =
    let _, modules, _ = prepare catalog snapshot interfaces empty
    Emit.run name library (Bootstrap.contents catalog) modules roots main

/// Emits a generated adapter with a statically typed value entry, without imposing a program interpreter.
let value name library catalog modules root = Emit.value name library (Bootstrap.contents catalog) modules root

[<RequireQualifiedAccess>]
type Purpose =
    /// A program that runs this value, such as `Main.main`.
    | Run of string
    /// An assembly for other .NET code, with everything that the application's modules expose.
    | Call

let private checking snapshot version edits =
    Timing.step "reading and checking types" (fun () -> Session.update version edits snapshot)

let private simpler catalog snapshot (reply: Session.Reply) =
    Timing.step "a simpler form of the code" (fun () -> prepare catalog snapshot reply.Interfaces empty)

/// Checks an application and gives its core with the roots and the main value of what is made of it. Otherwise, every
/// problem as text.
let internal entry
    (library: Library.Library)
    (place: string -> string)
    catalog
    (sources: SourceFile list)
    (purpose: Purpose)
    =
    let snapshot, reply = checking (Session.empty catalog) 1L (List.map Session.Replace sources)
    let from roots main =
        let _, modules, _ = simpler catalog snapshot reply
        Ok(modules |> Map.map (fun _ item -> { item with Document = place item.Path }), roots, main)
    if not reply.Diagnostics.IsEmpty then
        Error(Diagnostics.text reply.Diagnostics)
    else
        match purpose with
        | Purpose.Call ->
            let roots = [
                for source in sources do
                    for KeyValue(_, info) in reply.Interfaces[source.Id].Values do
                        if info.Kind = ValueKind.Definition then info.Name
            ]
            from roots None
        | Purpose.Run main ->
            let parts = main.Split '.' |> List.ofArray
            let home, value = List.take (parts.Length - 1) parts, List.last parts
            match sources |> List.tryFind (fun source -> source.Id.Name = home) with
            | Some source when reply.Interfaces[source.Id].Values.ContainsKey value ->
                match
                    Starting.source (Emit.runs library) home value reply.Interfaces[source.Id].Values[value].Scheme.Body
                with
                | Error problem -> Error problem
                | Ok None -> from [] (Some { Module = source.Id; Name = value })
                | Ok(Some start) ->
                    let snapshot, reply = checking snapshot 2L [ Session.Replace start ]
                    if reply.Diagnostics.IsEmpty then
                        let _, modules, _ = simpler catalog snapshot reply
                        // There is no file with the text of the module that is made here.
                        let hash (item: Module) = if item.Id = start.Id then [||] else item.SourceHash
                        let modules =
                            modules
                            |> Map.map (fun _ item -> { item with Document = place item.Path; SourceHash = hash item })
                        Ok(modules, [], Some Starting.main)
                    else
                        Error(Diagnostics.text reply.Diagnostics)
            | _ -> Error $"There is no exposed value {main}.\n"

/// Checks an application, and that `main` is what a native program can start.
let checkCommand catalog (sources: SourceFile list) (main: string) : Result<unit, string> =
    let _, reply = checking (Session.empty catalog) 1L (List.map Session.Replace sources)
    let parts = main.Split '.' |> List.ofArray
    let home, value = List.take (parts.Length - 1) parts, List.last parts
    let found () =
        sources
        |> List.tryFind (fun source -> source.Id.Name = home)
        |> Option.bind (fun source -> Map.tryFind value reply.Interfaces[source.Id].Values)
    if not reply.Diagnostics.IsEmpty then
        Error(Diagnostics.text reply.Diagnostics)
    else
        match found () |> Option.map _.Scheme.Body with
        | None -> Error $"There is no exposed value {main}.\n"
        | Some(Type.Named({ Module = { Name = [ "Terminal" ] }; Name = "Command" }, [])) -> Ok()
        | Some _ -> Error $"A native program starts with a Terminal.Command, and {main} is something else.\n"

/// Checks an application and makes an assembly of it. Otherwise, every problem as text. `place` gives a debugger the file of
/// a source path: an editor sets a breakpoint by the whole path. Faults keep the short one.
let programAt
    (place: string -> string)
    (name: string)
    (catalog: Bootstrap.Catalog)
    (assemblies: Reflection.Assembly list)
    (sources: SourceFile list)
    (purpose: Purpose)
    : Result<byte array, string> =
    let library = Library.load assemblies
    entry library place catalog sources purpose
    |> Result.bind (fun (modules, roots, main) ->
        Emit.finished name library (Bootstrap.contents catalog) modules roots main
        |> Result.mapError (fun problems -> String.Join("\n", problems) + "\n"))

/// What an application can do to the world around it. Otherwise, every problem as text.
let effects catalog (assemblies: Reflection.Assembly list) sources purpose : Result<Emit.Effect list, string> =
    let library = Library.load assemblies
    entry library id catalog sources purpose
    |> Result.map (fun (modules, roots, main) -> Emit.effects library (Bootstrap.contents catalog) modules roots main)

/// The same for one function of modules that `prepare` gave.
let effectsOf catalog library modules (name: GlobalName) : Emit.Effect list =
    Emit.effects library (Bootstrap.contents catalog) modules [ name ] None

/// The same with the short source paths, so that equal sources give equal bytes wherever they are.
let program name catalog assemblies sources purpose = programAt id name catalog assemblies sources purpose

/// Retains lowered modules as well as answers. Recreate it when the library catalog or bindings change; call it serially.
type PropertySession(catalog: Bootstrap.Catalog, assemblies: Reflection.Assembly list, surroundings: Surroundings) =
    let checker = Checks.Checker(Library.load assemblies, Bootstrap.contents catalog, surroundings)
    let lowered = Collections.Generic.Dictionary<ModuleId, struct (CheckedModule * Module)>()
    /// What it has proved, for others to start from while it is not at work.
    member _.Checker = checker
    /// The program as it was proved last.
    member _.Modules =
        lowered |> Seq.map (fun entry -> let struct (_, core) = entry.Value in entry.Key, core) |> Map.ofSeq
    member _.Run
        (snapshot: Session.Snapshot, reply: Session.Reply, ?quick: bool)
        : Result<Checks.Report, Diagnostic list> =
        if not reply.Diagnostics.IsEmpty then
            Error reply.Diagnostics
        else
            let checkedModules = Session.modules snapshot
            let modules =
                checkedModules
                |> Map.map (fun id item ->
                    match lowered.TryGetValue id with
                    | true, struct (before, core) when obj.ReferenceEquals(before, item) -> core
                    | _ ->
                        let core = Lower.run (Bootstrap.meanings catalog) reply.Interfaces item
                        lowered[id] <- struct (item, core)
                        core)
            for id in lowered.Keys |> Array.ofSeq do
                if not (checkedModules.ContainsKey id) then lowered.Remove id |> ignore
            Ok(checker.Run(modules, ?quick = quick))

    /// The review text, compared with `before` (described by `title`), and this version's snapshot.
    member this.Review
        (
            snapshot: Session.Snapshot,
            reply: Session.Reply,
            before: RulesReview.Entry array,
            title: string,
            ?quick: bool,
            ?background: bool
        ) =
        this.Run(snapshot, reply, ?quick = quick)
        |> Result.map (fun report ->
            let modules = this.Modules
            let current = RulesReview.snapshot modules report
            let touched =
                RulesReview.touches modules
                |> Array.map (fun t ->
                    let fields, values = String.concat ", " t.Fields, String.concat ", " t.Values
                    $"- {t.Function}/{t.Message}: {fields}; values {values}"
                    + (if t.Conservative then " (overapproximation)" else ""))
                |> String.concat "\n"
            let deeper =
                if defaultArg background false then
                    let audit = RulesReview.background checker modules 5000 32
                    "\n## Weak-rule audit\n"
                    + String.concat "\n" audit.Findings
                    + $"\n{audit.Attempts} mutations; time limit reached: {audit.TimedOut}\n"
                else
                    ""
            report,
            RulesReview.propose title before current + "\n## Current step footprints\n" + touched + "\n" + deeper,
            RulesReview.payload current)

/// A fresh source check; resident clients keep a PropertySession beside their checking snapshot.
let properties
    (catalog: Bootstrap.Catalog)
    (assemblies: Reflection.Assembly list)
    (surroundings: Surroundings)
    quick
    (sources: SourceFile list)
    : Result<Checks.Report, Diagnostic list> =
    let snapshot, reply = checking (Session.empty catalog) 1L (List.map Session.Replace sources)
    PropertySession(catalog, assemblies, surroundings).Run(snapshot, reply, quick = quick)

let review
    (catalog: Bootstrap.Catalog)
    (assemblies: Reflection.Assembly list)
    (surroundings: Surroundings)
    quick
    background
    before
    title
    (sources: SourceFile list)
    =
    let snapshot, reply = checking (Session.empty catalog) 1L (List.map Session.Replace sources)
    PropertySession(catalog, assemblies, surroundings)
        .Review(snapshot, reply, before, title, quick = quick, background = background)
