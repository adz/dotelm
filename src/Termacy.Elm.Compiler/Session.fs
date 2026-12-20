/// Keeps a whole project checked while its sources change, doing only the work a change calls for.
module Termacy.Elm.Compiler.Checking.Session

open System
open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

/// Everything known about one module. It only ever holds results for exactly the inputs beside them.
type private Entry =
    {
        Source: SourceFile
        Report: ParseReport
        Policy: byte array
        Edges: StageResult<ModuleId list>
        /// The error of the import cycle this module is part of.
        Cycle: Diagnostic option
        Result: CheckResult
        /// The interface's bytes, or nothing while the module has errors.
        Public: byte array option
    }

type Snapshot =
    private
        {
            Catalog: Bootstrap.Catalog
            /// Whether the pinned sources have been brought in. Until the first update they are only promised.
            Loaded: bool
            Entries: Map<ModuleId, Entry>
        }

type Edit =
    | Replace of SourceFile
    | Remove of ModuleId
    | Reconfigure of Bootstrap.Catalog

/// The modules each stage actually ran on.
type Statistics =
    { Parsed: ModuleId list
      Resolved: ModuleId list
      Inferred: ModuleId list
      Coverage: ModuleId list }

type Reply =
    { Version: int64
      Diagnostics: Diagnostic list
      Interfaces: Map<ModuleId, Interface>
      Statistics: Statistics }

let empty (catalog: Bootstrap.Catalog) : Snapshot =
    { Catalog = catalog
      Loaded = false
      Entries = Map.empty }

let private dotted (id: ModuleId) = String.Join(".", id.Name)

/// What an update starts from for one module: its text and tree, and its last results if it had any.
type private Draft =
    { Source: SourceFile
      Report: ParseReport
      Parsed: bool
      Previous: Entry option }

let private importSites (draft: Draft) (target: ModuleId) =
    match draft.Report.Tree with
    | Some tree ->
        tree.Imports
        |> List.tryPick (fun item ->
            if item.Value.Name.Value = target.Name then
                Some item.Value.Name.Range
            else
                None)
    | None -> None

/// One error for each group of modules that import one another, at the first module's import.
let private cycleError
    (ids: ModuleId array)
    (drafts: Draft array)
    (edges: int list array)
    (members: int list)
    : Diagnostic option =
    let start = members.Head
    let inside = HashSet<int>(members)

    Graph.shortestCycle start (fun index -> edges[index] |> List.filter inside.Contains)
    |> Option.map (fun cycle ->
        let site index target =
            importSites drafts[index] ids[target]
            |> Option.defaultValue drafts[index].Report.Tree.Value.Header.Value.Name.Range

        let related =
            cycle
            |> List.pairwise
            |> List.tail
            |> List.map (fun (index, target) ->
                { Path = drafts[index].Source.Path
                  Range = site index target
                  Message = "Cycle continues here."
                  Origin = None })

        Diagnostics.create
            "G001"
            drafts[start].Source.Path
            (site start cycle[1])
            0
            "acyclic module imports"
            (String.Join(" -> ", cycle |> List.map (fun index -> dotted ids[index])))
            related)

let private sameBytes (left: byte array option) (right: byte array option) =
    match left, right with
    | Some left, Some right -> left.AsSpan().SequenceEqual(right.AsSpan())
    | None, None -> true
    | _ -> false

/// Whether importers would see any difference between two results.
let private sameOutside (before: Entry) (after: Entry) =
    sameBytes before.Public after.Public
    && (match before.Result.Dependency, after.Result.Dependency with
        | Dependency.Ready _, Dependency.Ready _ -> true
        // Which errors block it makes no difference: importers only ever leave out what they cannot know.
        | Dependency.Blocked(_, surface, _), Dependency.Blocked(_, surface', _) -> surface = surface'
        | _ -> false)

let private blocked id surface ids = Dependency.Blocked(id, surface, ids)

let private checkOne
    catalog
    known
    (draft: Draft)
    (edges: StageResult<ModuleId list>)
    (cycle: Diagnostic option)
    policy
    available
    origins
    : Entry =
    let id = draft.Source.Id

    let result =
        match draft.Report.Tree with
        | None ->
            let problems = Diagnostics.syntax draft.Source.Path draft.Report.Errors

            { Checked = None
              Dependency = blocked id None (problems |> List.map _.Id)
              Diagnostics = problems
              Origins = Map.empty }
        | Some tree ->
            let context =
                (Bootstrap.context catalog known draft.Source tree available origins).Value
                |> Checker.withSyntax draft.Report

            let name = tree.Header.Value.Name

            let misplaced =
                if name.Value = id.Name then
                    []
                else
                    [ Diagnostics.create
                          "G003"
                          draft.Source.Path
                          name.Range
                          0
                          $"module {dotted id}"
                          $"""module {String.Join(".", name.Value)}"""
                          [] ]

            let here =
                cycle
                |> Option.filter (fun error -> error.Path = draft.Source.Path)
                |> Option.toList

            let result =
                Checker.checkModule
                    { context with
                        Problems = context.Problems @ misplaced @ here }
                    tree

            match cycle, result.Dependency with
            // Its own code may be fine, but nothing can be said about a module that depends on itself.
            | Some error, Dependency.Ready _ ->
                { result with
                    Checked = None
                    Dependency = blocked id (Some(Resolve.surface id tree)) [ error.Id ] }
            | _ -> result

    { Source = draft.Source
      Report = draft.Report
      Policy = policy
      Edges = edges
      Cycle = cycle
      Result = result
      Public =
        match result.Dependency with
        | Dependency.Ready contract -> Some(Interfaces.canonical contract)
        | _ -> None }

/// Applies edits and checks what they affect. The given snapshot stays as it was, and can be updated again.
let update (version: int64) (edits: Edit list) (snapshot: Snapshot) : Snapshot * Reply =
    let mutable catalog = snapshot.Catalog
    let mutable reload = not snapshot.Loaded
    let mutable changed = Map.empty<ModuleId, SourceFile option>

    for edit in edits do
        match edit with
        | Replace source -> changed <- changed.Add(source.Id, Some source)
        | Remove id -> changed <- changed.Add(id, None)
        | Reconfigure next ->
            catalog <- next
            reload <- true

    let drafts = Dictionary<ModuleId, Draft>()

    let keep (entry: Entry) =
        { Source = entry.Source
          Report = entry.Report
          Parsed = false
          Previous = Some entry }

    let libraries = Bootstrap.trees catalog

    let packages =
        libraries |> List.map (fun (source, _) -> source.Id.Package) |> Set.ofList

    let isLibrary (id: ModuleId) = packages.Contains id.Package

    let pinnedBefore =
        if reload then
            Bootstrap.sources snapshot.Catalog |> List.map _.Id |> Set.ofList
        else
            Set.empty

    for KeyValue(id, entry) in snapshot.Entries do
        if not (pinnedBefore.Contains id) then
            drafts[id] <- keep entry

    if reload then
        for source, tree in libraries do
            drafts[source.Id] <-
                match Map.tryFind source.Id snapshot.Entries with
                | Some entry when entry.Source = source -> keep entry
                | previous ->
                    { Source = source
                      Report =
                        { Tree = Some tree
                          Errors = []
                          Damage = [] }
                      Parsed = true
                      Previous = previous }

    let parsed =
        changed
        |> Map.toArray
        |> Array.choose snd
        |> Array.filter (fun source ->
            match drafts.TryGetValue source.Id with
            | true, draft -> draft.Source <> source
            | _ -> true)
        |> Array.Parallel.map (fun source -> source, Parser.parsePartial source.Text)

    for KeyValue(id, source) in changed do
        if isLibrary id then
            invalidArg (nameof edits) $"{dotted id} belongs to a pinned library, which only a new catalog can change."

        if source.IsNone then
            drafts.Remove id |> ignore

    for source, report in parsed do
        let previous =
            match drafts.TryGetValue source.Id with
            | true, draft -> draft.Previous
            | _ -> None

        drafts[source.Id] <-
            { Source = source
              Report = report
              Parsed = true
              Previous = previous }

    // ---- What depends on what

    let ids = drafts.Keys |> Seq.sort |> Array.ofSeq
    let modules = ids |> Array.map (fun id -> drafts[id])
    let known = Set.ofArray ids
    // An import can come to mean something else only when a module appears or disappears.
    let sameModules =
        not reload
        && ids.Length = snapshot.Entries.Count
        && ids |> Array.forall snapshot.Entries.ContainsKey

    let edges =
        modules
        |> Array.map (fun draft ->
            match draft.Previous, draft.Report.Tree with
            | Some entry, _ when sameModules && not draft.Parsed -> entry.Edges
            | _, Some tree -> Bootstrap.dependencies catalog known draft.Source tree
            | _, None -> { Value = []; Diagnostics = [] })

    let numbers = Dictionary<ModuleId, int>()
    ids |> Array.iteri (fun index id -> numbers[id] <- index)

    let targets =
        edges |> Array.map (fun item -> item.Value |> List.map (fun id -> numbers[id]))

    let cycles = Array.create ids.Length None
    let level = Array.zeroCreate<int> ids.Length

    for members in Graph.components ids.Length (fun index -> targets[index]) do
        let above =
            members
            |> List.collect (fun index ->
                targets[index]
                |> List.map (fun target ->
                    if List.contains target members then
                        0
                    else
                        level[target] + 1))

        let mine = if above.IsEmpty then 0 else List.max above

        for index in members do
            level[index] <- mine

        if members.Length > 1 || List.contains members.Head targets[members.Head] then
            let error = cycleError ids modules targets members

            for index in members do
                cycles[index] <- error

    // ---- Checking, each module after everything it imports

    let entries = Array.create<Entry option> ids.Length None
    let differs = Array.create ids.Length true

    let policies =
        if reload then
            ids |> Array.map (Bootstrap.policyKey catalog)
        else
            [||]

    let ran = Array.create ids.Length false

    let policyOf index =
        if reload then
            policies[index]
        else
            match modules[index].Previous with
            | Some entry -> entry.Policy
            | None -> Bootstrap.policyKey catalog ids[index]

    let dependencyOf index target =
        match cycles[index] with
        | Some error when level[target] = level[index] -> blocked ids[target] None [ error.Id ]
        | _ -> entries[target].Value.Result.Dependency

    let levels =
        ids
        |> Array.indexed
        |> Array.groupBy (fun (index, _) -> level[index])
        |> Array.sortBy fst

    for _, members in levels do
        let finished =
            members
            |> Array.Parallel.map (fun (index, _) ->
                let draft = modules[index]
                let policy = policyOf index

                let stale =
                    draft.Parsed
                    || (match draft.Previous with
                        | Some entry ->
                            entry.Edges <> edges[index]
                            || entry.Cycle <> cycles[index]
                            || not (entry.Policy.AsSpan().SequenceEqual(policy.AsSpan()))
                        | None -> true)
                    || targets[index]
                       |> List.exists (fun target -> level[target] < level[index] && differs[target])

                if stale then
                    let available =
                        (Map.empty, targets[index])
                        ||> List.fold (fun all target -> all.Add(ids[target], dependencyOf index target))

                    let origins =
                        (Map.empty, targets[index])
                        ||> List.fold (fun all target ->
                            match entries[target] with
                            | Some entry -> all.Add(ids[target], entry.Result.Origins)
                            | None -> all)

                    struct (index,
                            checkOne catalog known draft edges[index] cycles[index] policy available origins,
                            true)
                else
                    struct (index, draft.Previous.Value, false))

        for struct (index, entry, isNew) in finished do
            entries[index] <- Some entry
            ran[index] <- isNew

            differs[index] <-
                isNew
                && (match modules[index].Previous with
                    | Some before -> not (sameOutside before entry)
                    | None -> true)

    // ---- The answer

    let entries = Array.map Option.get entries
    // A declaration may have moved since an importer was last checked.
    let placeOf key =
        let home =
            match key with
            | OriginKey.Value name
            | OriginKey.Type name
            | OriginKey.Operator name -> name.Module

        match numbers.TryGetValue home with
        | true, index -> Map.tryFind key entries[index].Result.Origins
        | _ -> None

    let refresh (diagnostic: Diagnostic) =
        if diagnostic.Related |> List.forall _.Origin.IsNone then
            diagnostic
        else
            { diagnostic with
                Related =
                    diagnostic.Related
                    |> List.map (fun related ->
                        match Option.bind placeOf related.Origin with
                        | Some place -> { place with Message = related.Message }
                        | None -> related) }

    let worked =
        [ for index in 0 .. ids.Length - 1 do
              if ran[index] && modules[index].Report.Tree.IsSome then
                  ids[index] ]

    { Catalog = catalog
      Loaded = true
      Entries = Map.ofArray (Array.zip ids entries) },
    { Version = version
      Diagnostics =
        entries
        |> Seq.collect _.Result.Diagnostics
        |> Seq.map refresh
        |> List.ofSeq
        |> Diagnostics.arrange
      Interfaces =
        [ for entry in entries do
              match entry.Result.Dependency with
              | Dependency.Ready contract -> entry.Source.Id, contract
              | _ -> () ]
        |> Map.ofList
      Statistics =
        { Parsed =
            [ for index in 0 .. ids.Length - 1 do
                  if modules[index].Parsed then
                      ids[index] ]
          Resolved = worked
          Inferred = worked
          Coverage = worked } }

/// Checks everything from nothing. However a project came to be as it is, this gives the same answer.
let check (sources: SourceFile list) (catalog: Bootstrap.Catalog) : Reply =
    empty catalog |> update 0L (sources |> List.map Replace) |> snd

/// Every module that has no errors, ready to be compiled.
let internal modules (snapshot: Snapshot) : Map<ModuleId, CheckedModule> =
    Map.ofList
        [ for KeyValue(id, entry) in snapshot.Entries do
              match entry.Result.Checked with
              | Some found -> id, found
              | None -> () ]

let internal sources (snapshot: Snapshot) : Map<ModuleId, SourceFile> =
    snapshot.Entries |> Map.map (fun _ entry -> entry.Source)

let internal report (snapshot: Snapshot) id : ParseReport option =
    Map.tryFind id snapshot.Entries |> Option.map _.Report

/// Where a declaration is, if it is written anywhere.
let internal origin (snapshot: Snapshot) key : Related option =
    let home =
        match key with
        | OriginKey.Value name
        | OriginKey.Type name
        | OriginKey.Operator name -> name.Module

    Map.tryFind home snapshot.Entries
    |> Option.bind (fun entry -> Map.tryFind key entry.Result.Origins)

let internal dependency (snapshot: Snapshot) id : Dependency option =
    Map.tryFind id snapshot.Entries |> Option.map _.Result.Dependency

let internal diagnostics (snapshot: Snapshot) : Diagnostic list =
    snapshot.Entries.Values |> Seq.collect _.Result.Diagnostics |> List.ofSeq

/// The modules that import one.
let internal importers (snapshot: Snapshot) id : ModuleId list =
    [ for KeyValue(other, entry) in snapshot.Entries do
          if List.contains id entry.Edges.Value then
              other ]

/// All that can be found out about one module, whatever errors it has. Its text need not be what the project has, and the
/// snapshot does not change.
let examine (snapshot: Snapshot) (source: SourceFile) : ParseReport * Candidate option =
    let report =
        match Map.tryFind source.Id snapshot.Entries with
        | Some entry when entry.Source = source -> entry.Report
        | _ -> Parser.parsePartial source.Text

    report,
    report.Tree
    |> Option.map (fun tree ->
        let known = snapshot.Entries |> Map.keys |> Set.ofSeq |> Set.add source.Id
        let edges = Bootstrap.dependencies snapshot.Catalog known source tree

        let imported =
            [ for id in edges.Value do
                  match Map.tryFind id snapshot.Entries with
                  | Some entry when id <> source.Id -> id, entry
                  | _ -> () ]

        let available =
            imported
            |> List.map (fun (id, entry) -> id, entry.Result.Dependency)
            |> Map.ofList

        let origins =
            imported |> List.map (fun (id, entry) -> id, entry.Result.Origins) |> Map.ofList

        let context =
            (Bootstrap.context snapshot.Catalog known source tree available origins).Value
            |> Checker.withSyntax report

        fst (Checker.examine context tree))
