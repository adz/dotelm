/// The operations of `dotelm inspect` and of the MCP server: look, uses, run, check and prove. They work on one checked
/// snapshot, so an answer is about the project's files as they are, and re-using them later from another front is a matter of
/// calling the same functions.
module DotElm.Cli.Inspect

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Text
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate
open DotElm.Programs

type Outcome =
    | Good of JsonNode
    | Bad of string

/// The program together with its rules and tests, for the catalog it was made with.
type Whole = {
    For: Bootstrap.Catalog
    /// The same with the libraries for tests.
    Catalog: Bootstrap.Catalog
    Held: Held.Held
    Cache: Build.Cache
    /// Or why nothing can be said about it.
    Program: Result<Uses.Program, string> option
}

type State = {
    Project: string
    Catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>
    Held: Held.Held
    Files: Project.Reader
    /// The same with the rules and tests.
    AllFiles: Project.Reader
    Assemblies: Assembly list
    Surroundings: Surroundings
    Library: Library.Library
    Interfaces: Map<ModuleId, Interface>
    BuildCache: Build.Cache
    Diagnostics: Diagnostic list
    /// Answers about names and places in the version that is held, and the rule that each guarded name has.
    Answers: Editing.Answers
    Guarded: Lazy<Map<string, string>>
    /// What `check` knows from the last time, for the catalog it was made with.
    Checker: (Bootstrap.Catalog * Everything.Checker) option
    /// What `uses` knows from the last time.
    Whole: Whole option
}

let private ruleTargets catalog snapshot interfaces : Map<string, string> =
    RulesReview.annotatedRules catalog snapshot interfaces
    |> Array.map (fun rule -> rule.Name, rule.Type)
    |> Map.ofArray

let start
    project
    assemblies
    (catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>)
    (surroundings: Surroundings)
    : Result<State, Diagnostic list> =
    catalog ()
    |> Result.bind (fun found ->
        Held.withLibraries found
        |> Result.map (fun (held, reply) -> {
            Project = project
            Catalog = catalog
            Held = held
            Files = Project.sourcesReader project
            AllFiles = Project.checksReader project
            Assemblies = assemblies
            Surroundings = surroundings
            Library = Library.load assemblies
            Interfaces = reply.Interfaces
            BuildCache = Build.empty
            Diagnostics = []
            Answers = Editing.Answers(held.Snapshot, Project.package)
            Guarded = lazy Map.empty
            Checker = None
            Whole = None
        }))

// ---- Small JSON and text helpers

let private text (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private truth (value: bool) : JsonNode = JsonValue.Create value
let private object' (fields: (string * JsonNode) list) : JsonNode =
    let made = JsonObject()
    for name, value in fields do
        made.Add(name, value)
    made
let private array' (items: JsonNode seq) : JsonNode = JsonArray(Array.ofSeq items)
let private dotted (parts: string list) = String.Join(".", parts)
let private str (node: JsonNode) = if isNull node then null else node.GetValue<string>()

// ---- Keeping the snapshot in step with the files on disk

let scan (state: State) : Result<State, string> =
    state.Files.Read()
    |> Host.run
    |> Result.mapError string
    |> Result.map (fun sources ->
        match Held.edits sources state.Held with
        | [] -> state
        | edits ->
            let held, reply = Held.step edits state.Held
            {
                state with
                    Held = held
                    Interfaces = reply.Interfaces
                    Diagnostics = reply.Diagnostics
                    Answers = Editing.Answers(held.Snapshot, Project.package, state.Answers)
                    Guarded = lazy (ruleTargets held.Catalog held.Snapshot reply.Interfaces)
            })

/// The program with its rules and tests.
let private checks (state: State) : Result<SourceFile list, string> =
    state.AllFiles.Read() |> Host.run |> Result.mapError string

let private moduleOf (state: State) (name: string) : ModuleId option =
    let parts = name.Split '.' |> List.ofArray
    state.Held.Sources |> Map.keys |> Seq.tryFind (fun id -> id.Name = parts)

let private diagnosticJson (state: State) (item: Diagnostic) : JsonNode =
    let source = Diagnostics.lineAt (state.Held.Sources |> Map.toList |> List.map snd) item.Path item.Range.Start.Line
    let fields = [
        "path", text item.Path
        "code", text item.Code
        "line", number item.Range.Start.Line
        "column", number item.Range.Start.Column
        "expected", text item.Expected
        "found", text item.Found
        "hint", text item.Hint
    ]
    object' (
        fields
        @ (match source with
           | Some found -> [ "source", text found ]
           | None -> [])
    )

let private kindName kind =
    match kind with
    | Editing.Kind.Value -> "value"
    | Editing.Kind.Function -> "function"
    | Editing.Kind.Type -> "type"
    | Editing.Kind.Constructor -> "constructor"
    | Editing.Kind.Field -> "field"
    | Editing.Kind.Module -> "module"

// ---- look

let private itemJson (rules: Map<string, string>) (id: ModuleId) (found: Editing.Declared) : JsonNode =
    let item = found.Item
    object' [
        "name", text item.Name
        "kind", text (kindName item.Kind)
        "line", number item.Range.Start.Line
        if found.Type <> "" then "type", text found.Type
        match found.Doc with
        | Some doc -> "doc", text doc
        | None -> ()
        match Map.tryFind (dotted id.Name + "." + item.Name) rules with
        | Some guarded -> "rule", text guarded
        | None -> ()
    ]

let private offered (state: State) =
    Bootstrap.offered state.Held.Catalog |> List.map (fun id -> dotted id.Name) |> List.distinct |> List.sort

/// What a library module exposes, with the types and the documents its source has.
let private lookInLibrary (state: State) (answers: Editing.Answers) named : Outcome =
    let found =
        Bootstrap.offered state.Held.Catalog
        |> List.tryPick (fun id ->
            if dotted id.Name = named then
                Map.tryFind id state.Interfaces |> Option.map (fun contract -> id, contract)
            else
                None)
    match found with
    | None -> Bad $"There is no module '{named}'. Ask look with no module for the list."
    | Some(id, contract) ->
        let isExposed (item: Editing.Outline) =
            contract.Values.ContainsKey item.Name || contract.Types.ContainsKey item.Name
        let items = [
            for found in answers.Declared id do
                if isExposed found.Item then itemJson Map.empty id found
        ]
        Good(object' [ "module", text named; "items", array' items ])

/// The project's declarations with `query` in their names, or in their types.
let private search (state: State) rules (query: string) byType : Outcome =
    let matches (found: Editing.Declared) =
        (if byType then found.Type else found.Item.Name).Contains(query, StringComparison.OrdinalIgnoreCase)
    let shown (id: ModuleId) (found: Editing.Declared) =
        let item: JsonNode = itemJson rules id { found with Doc = None }
        item["module"] <- text (dotted id.Name)
        item
    state.Held.Sources.Keys
    |> Seq.filter (fun id -> id.Package = Project.package)
    |> Array.ofSeq
    |> Array.Parallel.map (fun id -> id, state.Answers.Declared id |> List.filter matches)
    |> Seq.collect (fun (id, found) -> List.map (shown id) found)
    |> array'
    |> Good

let private look (state: State) (arguments: JsonNode) : Outcome =
    let answers = state.Answers
    let rules = state.Guarded.Value
    let query = str arguments["query"]
    let named = str arguments["module"]
    if not (isNull query) then
        search state rules query (str arguments["by"] = "type")
    elif not (isNull named) then
        match moduleOf state named with
        | None -> lookInLibrary state answers named
        | Some id ->
            match answers.Source id with
            | None -> Bad $"Module '{named}' has no source."
            | Some _ ->
                let items = answers.Declared id |> List.map (itemJson rules id)
                Good(object' [ "module", text named; "items", array' items ])
    else
        Good(
            object' [
                "modules",
                array' [
                    for KeyValue(id, source) in state.Held.Sources do
                        if id.Package = Project.package then
                            object' [ "name", text (dotted id.Name); "path", text source.Path ]
                ]
                "libraries", array' (offered state |> List.map text)
            ]
        )

// ---- uses

let private placeJson (place: Editing.Place) =
    text $"{place.Source.Path}:{place.Range.Start.Line}:{place.Range.Start.Column}"

/// The most items of one list in an answer. A model pays for every word, and can ask on from what it gets.
[<Literal>]
let private mostListed = 40

/// The first items and how many there really are.
let private listed (write: 'a -> JsonNode) (items: 'a list) : JsonNode =
    object' [ "count", number items.Length; "items", array' (items |> List.truncate mostListed |> List.map write) ]

let private nameJson = Uses.text >> text

/// The program with its rules and tests, kept until a file changes. It begins with what is checked already.
let private whole (state: State) : State * Result<Uses.Program, string> =
    let known =
        match state.Whole with
        | Some whole when obj.ReferenceEquals(whole.For, state.Held.Catalog) -> Ok whole
        | _ ->
            Project.withTests state.Held.Catalog
            |> Result.mapError Diagnostics.text
            |> Result.map (fun catalog -> {
                For = state.Held.Catalog
                Catalog = catalog
                Held = state.Held
                Cache = Build.empty
                Program = None
            })
    match checks state, known with
    | Error problem, _
    | _, Error problem -> state, Error problem
    | Ok sources, Ok whole ->
        match Held.edits sources whole.Held, whole.Program with
        | [], Some program -> state, program
        | _ ->
            let held, reply = Held.follow whole.Catalog sources whole.Held
            let cache, program =
                if reply.Diagnostics.IsEmpty then
                    let cache, modules, _ = Build.prepare whole.Catalog held.Snapshot reply.Interfaces whole.Cache
                    cache, Ok(Core.Deep.run (fun () -> Uses.make whole.Catalog state.Library modules))
                else
                    whole.Cache,
                    Error(
                        "Who uses what is not known while the code has errors:\n" + Diagnostics.text reply.Diagnostics
                    )
            { state with Whole = Some { whole with Held = held; Cache = cache; Program = Some program } }, program

let private effectJson (effect: Generate.Emit.Effect) =
    object' [
        "name", text effect.Name
        "kind", text (if effect.IsService then "service" else "effect")
        "function", text effect.Function
        "usedBy", text effect.Owner
    ]

/// Only values and functions. A type is used in many ways that are not a call.
let private functionJson (program: Uses.Program) name : (string * JsonNode) list =
    let answer = Uses.about program name
    let typed (name: GlobalName) =
        object' [ "name", nameJson name; "type", text (Uses.typeOf program.Graph.Definitions[name]) ]
    [
        "type", text answer.Type
        "path", text answer.Path
        "line", number answer.Line
        "uses", listed typed answer.Uses
        "usedBy", listed typed answer.UsedBy
        "affects", listed nameJson answer.Affects
        "effects", listed effectJson answer.Effects
        "rules", listed text answer.Rules
        "tests", listed text answer.Tests
    ]

let private references (state: State) (named: string) (name: string) : Result<JsonNode, string> =
    match moduleOf state named with
    | None -> Error $"There is no module '{named}'."
    | Some id ->
        let answers = state.Answers
        answers.Outline id
        |> List.tryPick (fun item -> if item.Name = name then Some item.Range.Start.Offset else None)
        |> Option.map (fun offset -> listed placeJson (answers.References(id, offset, true)))
        |> function
            | Some places -> Ok places
            | None -> Error $"'{named}' has no declaration named '{name}'."

let private unguarded (state: State) =
    let state, program = whole state
    state,
    match program with
    | Error problem -> Bad problem
    | Ok program -> Good(object' [ "unguarded", listed nameJson (Uses.unguarded program) ])

let private uses (state: State) (arguments: JsonNode) : State * Outcome =
    let named, name, target = str arguments["module"], str arguments["name"], str arguments["to"]
    if isNull named && isNull name then
        unguarded state
    elif isNull named || isNull name then
        state, Bad "Give 'module' and 'name', or neither to list the functions that no rule or test gets to."
    else
        match references state named name with
        | Error problem -> state, Bad problem
        | Ok places ->
            let state, program = whole state
            let full = named + "." + name
            let conditions =
                moduleOf state named
                |> Option.map (fun id -> state.Answers.Conditions { Module = id; Name = name })
                |> Option.defaultValue []
            let head = [
                "name", text full
                "references", places
                if not conditions.IsEmpty then "conditions", array' (List.map text conditions)
            ]
            state,
            match program with
            | Error problem -> Good(object' (head @ [ "incomplete", text problem ]))
            | Ok program ->
                match Uses.find program full, Option.ofObj target |> Option.map (Uses.find program) with
                | _, Some None -> Bad $"There is no function '{target}' in the project. Give it with its module."
                | None, _ -> Good(object' head)
                | Some name, Some(Some other) ->
                    match Uses.way program name other with
                    | Some way -> Good(object' [ "way", array' (List.map nameJson way) ])
                    | None -> Good(object' [ "way", null ])
                | Some name, None -> Good(object' (head @ functionJson program name))

// ---- check

/// Types, rules and tests in one answer, and what no rule or test would notice.
let private check (state: State) : State * Outcome =
    let diagnostics = "diagnostics", array' (state.Diagnostics |> List.map (diagnosticJson state))
    let checker =
        match state.Checker with
        | Some(catalog, checker) when obj.ReferenceEquals(catalog, state.Held.Catalog) -> Ok checker
        | _ ->
            Project.withTests state.Held.Catalog
            |> Result.map (fun catalog ->
                Everything.Checker(
                    state.Project,
                    catalog,
                    state.Assemblies,
                    state.Surroundings,
                    ?start = Some state.Held
                ))
            |> Result.mapError Diagnostics.text
    match checker |> Result.bind (fun checker -> checks state |> Result.map (fun sources -> checker, sources)) with
    | Error problem -> state, Bad problem
    | Ok(checker, sources) ->
        let answer = checker.Check sources
        let passed = Everything.exitCode answer = 0
        let missing =
            if passed && answer.Says then
                match checker.Gaps(sources, Everything.changes, false, (fun () -> true)) with
                | Ok gaps -> Everything.gapsText gaps
                | Error reason -> reason
            else
                ""
        { state with Checker = Some(state.Held.Catalog, checker) },
        Good(
            object' [
                diagnostics
                "passed", JsonValue.Create passed :> JsonNode
                "report", text (Everything.text answer)
                "missing", text missing
            ]
        )

// ---- run

type private Span = { Start: int; Text: string }

let private normalize (expr: string) = expr.Replace("\r\n", "\n").Replace('\r', '\n')

let private appendDecl (name: string) (expr: string) : string * int * string =
    let normalized = normalize expr
    let lines = normalized.Split '\n'
    let inner = name + "Value"
    // A `let` body stops a bare name from being treated as an alias of that name, so the value is always materialised.
    let prefix = name + " =\n    let\n        " + inner + " =\n            "
    let built = StringBuilder(prefix)
    built.Append(lines[0]) |> ignore
    for line in lines[1..] do
        built.Append('\n').Append("            ").Append(line) |> ignore
    built.Append("\n    in\n    ").Append(inner) |> ignore
    built.ToString(), prefix.Length, normalized

let private existingNames (snapshot: Session.Snapshot) (source: SourceFile) : Set<string> =
    let found = HashSet<string>()
    let report, candidate = Session.examine snapshot source
    match report.Tree with
    | Some tree ->
        for item in tree.Declarations do
            match item.Value with
            | Declaration.ValueDeclaration(BindingHead.Named(name, _), _)
            | Declaration.TypeAnnotation(name, _)
            | Declaration.TypeAlias(name, _, _)
            | Declaration.CustomType(name, _, _)
            | Declaration.PortDeclaration(name, _) -> found.Add name.Value |> ignore
            | Declaration.InfixDeclaration(_, _, op, _) -> found.Add op.Value |> ignore
            | _ -> ()
        for import in tree.Imports do
            match import.Value.Alias with
            | Some alias -> found.Add alias.Value |> ignore
            | None -> ()
            found.Add(List.last import.Value.Name.Value) |> ignore
    | None -> ()
    match candidate with
    | Some found' ->
        for group in found'.Groups do
            for binding in group.Bindings do
                match binding.Head with
                | BindingHead.Function(binder, _) -> found.Add binder.Name |> ignore
                | _ -> ()
        for KeyValue(name, _) in found'.Resolved.Types do
            found.Add name.Name |> ignore
        for KeyValue(name, _) in found'.Resolved.StaticValues do
            found.Add name |> ignore
        for KeyValue(_, dependency) in found'.Resolved.Context.Dependencies do
            match dependency with
            | Dependency.Ready contract ->
                for KeyValue(name, _) in contract.Values do
                    found.Add name |> ignore
                for KeyValue(name, _) in contract.Types do
                    found.Add name |> ignore
            | _ -> ()
    | None -> ()
    Set.ofSeq found

let private syntheticName (snapshot: Session.Snapshot) (source: SourceFile) : string =
    let taken = existingNames snapshot source
    let rec find n =
        let name = $"dotelmEval{n}"
        if Set.contains name taken || Set.contains (name + "Value") taken then find (n + 1) else name
    find 0

/// A module with `exposing (..)` written out, so a value added for a run does not change what importers see.
let private explicitExposing (tree: Module) : string option =
    match tree.Header.Value.Exposing.Value with
    | Exposing.ExposeAll ->
        let names = ResizeArray<string>()
        let seen = HashSet<string>()
        let add name = if seen.Add name then names.Add name
        for item in tree.Declarations do
            match item.Value with
            | Declaration.ValueDeclaration(BindingHead.Named(name, _), _)
            | Declaration.TypeAlias(name, _, _)
            | Declaration.PortDeclaration(name, _) -> add name.Value
            | Declaration.CustomType(name, _, _) -> add (name.Value + "(..)")
            | Declaration.InfixDeclaration(_, _, op, _) -> add ("(" + op.Value + ")")
            | _ -> ()
        Some("exposing (" + String.Join(", ", names) + ")")
    | Exposing.Explicit _ -> None

let private runSource (original: SourceFile) (name: string) (expr: string) : SourceFile * Span * int =
    let report = Parser.parsePartial original.Text
    let text =
        match report.Tree with
        | Some tree ->
            match explicitExposing tree with
            | None -> original.Text
            | Some replacement ->
                let range = tree.Header.Value.Exposing.Range
                original.Text.Substring(0, range.Start.Offset) + replacement + original.Text.Substring(range.End.Offset)
        | None -> original.Text
    let declaration, startInDecl, normalized = appendDecl name expr
    let prefix = if text.EndsWith("\n", StringComparison.Ordinal) then "\n" else "\n\n"
    let declStart = text.Length + prefix.Length
    { original with Text = text + prefix + declaration },
    { Start = declStart + startInDecl; Text = normalized },
    declStart

let private placeIn (span: Span) (offset: int) : (int * int * string) option =
    if offset < span.Start || offset > span.Start + span.Text.Length then
        None
    else
        let relative = offset - span.Start
        let mutable line = 1
        let mutable lineStart = 0
        for index in 0 .. relative - 1 do
            if span.Text[index] = '\n' then
                line <- line + 1
                lineStart <- index + 1
        let column = relative - lineStart
        let finish = span.Text.IndexOf('\n', lineStart)
        let finish = if finish < 0 then span.Text.Length else finish
        Some(line, column, span.Text.Substring(lineStart, finish - lineStart).TrimEnd('\r'))

let private offsetOfLine (text: string) (line: int) (column: int) : int =
    let mutable start = 0
    let mutable at = 1
    while at < line do
        let next = text.IndexOf('\n', start)
        start <- if next < 0 then text.Length else next + 1
        at <- at + 1
    start + column

let private mappedDiagnostic (span: Span) (item: Diagnostic) : JsonNode option =
    match placeIn span item.Range.Start.Offset with
    | None -> None
    | Some(line, column, source) ->
        Some(
            object' [
                "line", number line
                "column", number column
                "code", text item.Code
                "expected", text item.Expected
                "found", text item.Found
                "hint", text item.Hint
                "source", text source
            ]
        )

let private writeBundle (bundle: Incremental.Bundle) : string =
    Files.now (
        flow {
            let! folder = Files.newFolder "dotelm-eval-"
            for KeyValue(name, bytes) in bundle.Assemblies do
                do! FileSystem.writeAllBytes (Path.Combine(folder, name + ".dll")) bytes
            return folder
        }
    )

let private typeOf (snapshot: Session.Snapshot) (id: ModuleId) (nameOffset: int) : string option =
    let answers = Editing.Answers(snapshot, Project.package)
    match answers.Hover(id, nameOffset) with
    | Some(code, _, _) ->
        match code.IndexOf(" : ", StringComparison.Ordinal) with
        | mark when mark >= 0 -> Some(code.Substring(mark + 3))
        | _ -> Some code
    | None -> None

let private faultAnswer
    (source: SourceFile)
    (moduleName: string)
    (name: string)
    (span: Span)
    (syntheticText: string)
    (fault: JsonNode)
    : JsonNode =
    let code = str fault["code"]
    let expected = str fault["expected"]
    let found = str fault["found"]
    let fix = str fault["fix"]
    let place = str fault["place"]
    let line = fault["line"].GetValue<int>()
    let column = fault["column"].GetValue<int>()
    let fields = [ "code", text code; "expected", text expected; "found", text found; "hint", text fix ]
    if place = $"{source.Path} {moduleName}.{name}" then
        let offset = offsetOfLine syntheticText line column
        match placeIn span offset with
        | Some(line, column, source) ->
            object' ([ "line", number line; "column", number column ] @ fields @ [ "source", text source ])
        | None -> object' fields
    else
        object' ([ "line", number line; "column", number column ] @ fields @ [ "place", text place ])

let runOne
    (state: State)
    (runner: Evaluate.Runner)
    (id: ModuleId)
    (expr: string)
    (cache: Build.Cache)
    (watched: bool)
    : JsonNode * Build.Cache =
    let cache = Build.withoutGenerated cache
    let source = state.Held.Sources[id]
    let existing = state.Diagnostics |> List.filter (fun item -> item.Path = source.Path)
    if not existing.IsEmpty then
        object' [ "expression", text expr; "error", text ("The module has errors; correct them first.") ], cache
    else
        let name = syntheticName state.Held.Snapshot source
        let synthetic, span, declStart = runSource source name expr
        let snapshot, reply = Session.update (state.Held.Version + 1L) [ Session.Replace synthetic ] state.Held.Snapshot
        let inExpr =
            reply.Diagnostics
            |> List.filter (fun item -> item.Path = source.Path && item.Range.Start.Offset >= span.Start)
        let before =
            reply.Diagnostics
            |> List.filter (fun item -> item.Path = source.Path && item.Range.Start.Offset < span.Start)
        if not before.IsEmpty then
            object' [ "expression", text expr; "error", text ("The module does not check: " + Diagnostics.text before) ],
            cache
        elif not inExpr.IsEmpty then
            match inExpr |> List.choose (mappedDiagnostic span) with
            | [] ->
                object' [
                    "expression", text expr
                    "error",
                    text
                        "This is not one expression. Give a single Elm expression, without declarations of its own; use let for names."
                ],
                cache
            | found -> object' [ "expression", text expr; "errors", array' found ], cache
        else
            let root = { Module = id; Name = name }
            match
                Build.incremental
                    "Program"
                    state.Library
                    state.Held.Catalog
                    snapshot
                    reply.Interfaces
                    []
                    (Some root)
                    cache
                    true
                    watched
            with
            | Error problems -> object' [ "expression", text expr; "error", text (String.Join("\n", problems)) ], cache
            | Ok(nextCache, bundle, _) ->
                let folder = writeBundle bundle
                let answer = runner.Run(folder, bundle.Entry, 16384)
                Files.now (FileSystem.deleteDirectory folder true)
                match answer["value"] with
                | null ->
                    match answer["fault"] with
                    | null ->
                        let problem = str answer["error"]
                        object' [ "expression", text expr; "error", text problem ], nextCache
                    | fault ->
                        let mapped = faultAnswer source (dotted id.Name) name span synthetic.Text fault
                        object' [ "expression", text expr; "errors", array' [ mapped ] ], nextCache
                | value ->
                    let fields = [
                        "expression", text expr
                        "value", text (value.GetValue<string>())
                        "truncated", truth (answer["truncated"].GetValue<bool>())
                        "bytes", number (answer["bytes"].GetValue<int>())
                    ]
                    object' (
                        fields
                        @ (match typeOf snapshot id declStart with
                           | Some found -> [ "type", text found ]
                           | None -> [])
                    ),
                    nextCache

let private runTool (state: State) (runner: Evaluate.Runner) (arguments: JsonNode) : State * Outcome =
    let named = str arguments["module"]
    let expressions = arguments["expressions"]
    if isNull named || isNull expressions || not (expressions :? JsonArray) then
        state, Bad "Give 'module' and an 'expressions' array."
    else
        match moduleOf state named with
        | None -> state, Bad $"There is no module '{named}'. Ask look with no module for the list."
        | Some id ->
            let list = [
                for item in (expressions :?> JsonArray) do
                    if not (isNull item) then item.GetValue<string>()
            ]
            if list.IsEmpty then
                state, Bad "Give at least one expression to run."
            else
                let cache, results =
                    ((state.BuildCache, []), list)
                    ||> List.fold (fun (cache, made) expr ->
                        let node, cache = runOne state runner id expr cache false
                        cache, node :: made)
                { state with BuildCache = cache },
                Good(object' [ "module", text named; "results", array' (List.rev results) ])

// ---- prove

let private verdictName verdict =
    match verdict with
    | Checks.Verdict.Proved -> "proved"
    | Checks.Verdict.Refuted -> "refuted"
    | Checks.Verdict.Unknown -> "unknown"

let private answerJson (answer: Checks.Answer) : JsonNode =
    let fields = [
        "property", text (dotted answer.Property.Module.Name + "." + answer.Property.Name)
        "verdict", text (verdictName answer.Verdict)
        "reason", text answer.Diagnostic.Found
    ]
    object' (
        fields
        @ (match answer.Counterexample with
           | Some found -> [ "counterexample", text found ]
           | None -> [])
    )

let private proveGiven (state: State) (rule: string) : Outcome =
    let imports =
        state.Held.Sources
        |> Map.keys
        |> Seq.sortBy (fun id -> dotted id.Name)
        |> Seq.map (fun id -> "import " + dotted id.Name)
    let normalized = normalize rule
    let header =
        "module DotElmProve exposing (dotelmProve)\n\n"
        + String.Join("\n", imports)
        + "\n\ndotelmProve : Bool\ndotelmProve =\n    "
    let lines = normalized.Split '\n'
    let start = header.Length
    let body = StringBuilder()
    body.Append(header).Append(lines[0]) |> ignore
    for line in lines[1..] do
        body.Append('\n').Append("    ").Append(line) |> ignore
    let text' = body.ToString()
    let span = { Start = start; Text = normalized }
    let source = {
        Id = { Package = Project.package; Name = [ "DotElmProve" ] }
        Path = "checks/DotElmProve.elm"
        Text = text'
    }
    let snapshot, reply = Session.update (state.Held.Version + 1L) [ Session.Replace source ] state.Held.Snapshot
    if not reply.Diagnostics.IsEmpty then
        let mapped = reply.Diagnostics |> List.choose (mappedDiagnostic span)
        let describe (item: JsonNode) =
            let line = item["line"].GetValue<int>()
            let column = item["column"].GetValue<int>()
            let code = str item["code"]
            let expected = str item["expected"]
            let found = str item["found"]
            let hint = str item["hint"]
            $"{line}:{column}: {code}: expected {expected}; found {found}. {hint}"
        Bad(String.Join("\n", mapped |> List.map describe))
    else
        let session = Build.PropertySession(state.Held.Catalog, state.Assemblies, state.Surroundings)
        match session.Run(snapshot, reply) with
        | Error problems -> Bad(Diagnostics.text problems)
        | Ok report ->
            let notice =
                match report.Notice with
                | Some n -> [ "notice", text n ]
                | None -> []
            match report.Answers with
            | [ answer ] ->
                let fields = [
                    "property", text (dotted answer.Property.Module.Name + "." + answer.Property.Name)
                    "verdict", text (verdictName answer.Verdict)
                    "reason", text answer.Diagnostic.Found
                ]
                Good(
                    object' (
                        fields
                        @ (match answer.Counterexample with
                           | Some found -> [ "counterexample", text found ]
                           | None -> [])
                        @ notice
                    )
                )
            | _ ->
                Good(
                    object' (
                        [
                            "answers", array' (report.Answers |> List.map answerJson)
                            "replayed", number report.Replayed
                            "reused", number report.Reused
                        ]
                        @ notice
                    )
                )

let private proveNamed (state: State) (full: bool) : Outcome =
    match
        checks state
        |> Result.bind (fun sources ->
            Project.withTests state.Held.Catalog
            |> Result.bind (fun catalog ->
                Build.properties catalog state.Assemblies state.Surroundings (not full) sources)
            |> Result.mapError Diagnostics.text)
    with
    | Error problem -> Bad problem
    | Ok report ->
        let notice =
            match report.Notice with
            | Some n -> [ "notice", text n ]
            | None -> []
        Good(
            object' (
                [
                    "answers", array' (report.Answers |> List.map answerJson)
                    "replayed", number report.Replayed
                    "reused", number report.Reused
                ]
                @ notice
            )
        )

let private prove (state: State) (arguments: JsonNode) : Outcome =
    let rule = str arguments["rule"]
    let full = not (isNull arguments["full"]) && arguments["full"].GetValue<bool>()
    if not (isNull rule) then proveGiven state rule else proveNamed state full

// ---- mutate

let private mutate (state: State) (arguments: JsonNode) : Outcome =
    let whole (name: string) fallback = if isNull arguments[name] then fallback else arguments[name].GetValue<int>()
    let settings = {
        MutationTesting.defaults with
            Count = whole "count" MutationTesting.defaults.Count
            Seed = whole "seed" MutationTesting.defaults.Seed
            Full = not (isNull arguments["full"]) && arguments["full"].GetValue<bool>()
    }
    match
        checks state
        |> Result.bind (fun sources ->
            Project.withTests state.Held.Catalog
            |> Result.mapError Diagnostics.text
            |> Result.map (fun catalog -> catalog, sources))
        |> Result.bind (fun (catalog, sources) ->
            let tests =
                TestSuite.forMutation
                    state.Project
                    (TestAdapter.Adapter(catalog, state.Assemblies))
                    sources
                    state.Surroundings
            MutationTesting.run catalog state.Library tests sources settings state.Surroundings)
    with
    | Error reason -> Bad reason
    | Ok report -> Good(JsonNode.Parse(MutationTesting.json report))

// ---- test

/// The report as text, which costs a model far less to read than every fact about tests that passed.
let private test (state: State) (arguments: JsonNode) : Outcome =
    let whole (name: string) fallback = if isNull arguments[name] then fallback else arguments[name].GetValue<int>()
    let settings = { Verification.defaults with Seed = whole "seed" 0; Count = whole "count" 100 }
    match Project.withTests state.Held.Catalog with
    | Error problems -> Bad(Diagnostics.text problems)
    | Ok catalog ->
        let report =
            TestSuite.run
                catalog
                state.Assemblies
                state.Surroundings
                state.Project
                (Option.ofObj (str arguments["test"]))
                settings
        match report.RequestError with
        | Some reason -> Bad reason
        | None ->
            let passed: JsonNode = JsonValue.Create((Verification.exitCode report = 0))
            Good(object' [ "passed", passed; "report", text (Verification.text report) ])

// ---- format

/// The tool writes files, so it must not reach beyond the project it was started for.
let private isInside (project: string) (path: string) =
    let relative = Path.GetRelativePath(project, Path.GetFullPath(path, project))
    not (Path.IsPathRooted relative) && relative.Split(Path.DirectorySeparatorChar)[0] <> ".."

let private formatTool (state: State) (arguments: JsonNode) : Outcome =
    let givenText = str arguments["text"]
    let files = arguments["files"]
    if not (isNull givenText) then
        let outcome = Format.formatText state.Surroundings.Formatter givenText |> Host.get
        match outcome.Problem with
        | Some problem -> Bad problem
        | None ->
            let left =
                match outcome.Left with
                | Some reason -> [ "left", text reason ]
                | None -> []
            Good(object' ([ "text", text outcome.Text ] @ left))
    elif not (isNull files) && files :? JsonArray then
        let paths = [
            for item in (files :?> JsonArray) do
                if not (isNull item) then item.GetValue<string>()
        ]
        let project = Path.GetFullPath state.Project
        match paths |> List.tryFind (isInside project >> not) with
        | Some path -> Bad $"{path} is outside the project {project}; nothing was formatted."
        | None ->
            let outcomes = Format.formatFiles state.Surroundings.Formatter project false paths |> Host.get
            let problems = outcomes |> List.choose _.Problem
            if not (List.isEmpty problems) then
                Bad(String.concat "\n" problems)
            else
                let changed = [
                    for outcome in outcomes do
                        if outcome.Changed then outcome.Path
                ]
                let left = outcomes |> List.choose _.Left |> List.distinct
                let note = if List.isEmpty left then [] else [ "left", text (String.concat ", " left) ]
                Good(object' ([ "changed", array' (changed |> List.map text) ] @ note))
    else
        Bad "Give 'text' or a 'files' array to format."

// ---- The one way in

let private answer (state: State) (runner: Evaluate.Runner) (tool: string) (arguments: JsonNode) : State * Outcome =
    let arguments: JsonNode = if isNull arguments then JsonObject() :> JsonNode else arguments
    let state, outcome =
        match tool with
        | "look" -> state, look state arguments
        | "uses" -> uses state arguments
        | "run" -> runTool state runner arguments
        | "check" -> check state
        | "prove" -> state, prove state arguments
        | "format" -> state, formatTool state arguments
        | "mutate" -> state, mutate state arguments
        | "test" -> state, test state arguments
        | _ -> state, Bad $"There is no tool '{tool}'. Try look, uses, run, check, prove, test, format or mutate."
    let notices = Bootstrap.notices state.Held.Catalog state.Held.Sources.Values
    match outcome with
    | Good(:? JsonObject as node) when tool <> "prove" && not notices.IsEmpty ->
        node["notices"] <- array' (notices |> List.map text)
        state, outcome
    | _ -> state, outcome

let private call (state: State) (runner: Evaluate.Runner) (tool: string) (arguments: JsonNode) : State * Outcome =
    match scan state with
    | Ok state -> answer state runner tool arguments
    | Error problem -> state, Bad problem

/// A project that is asked about again and again. It keeps what it knows, so that a question only costs what changed.
type Session(start: State, runner: Evaluate.Runner) =
    let mutable state = start
    member _.Ask(tool: string, arguments: JsonNode) : Outcome =
        let next, outcome = call state runner tool arguments
        state <- next
        outcome
    /// Does the work that every question needs, before the first one is asked. A project with errors is no problem
    /// here: the question tells about them.
    member _.Prepare() : unit =
        match scan state with
        | Error _ -> ()
        | Ok scanned ->
            let someFunction =
                scanned.Held.Sources.Keys
                |> Seq.tryPick (fun id ->
                    scanned.Answers.Outline id |> List.tryHead |> Option.map (fun item -> dotted id.Name, item.Name))
            let question = JsonObject()
            match someFunction with
            | Some(home, name) ->
                question["module"] <- text home
                question["name"] <- text name
            | None -> ()
            state <- answer scanned runner "uses" question |> fst
    /// How many times the program was checked because files had changed.
    member _.Checked: int64 = state.Held.Version
