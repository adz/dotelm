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
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate

type Outcome =
    | Good of JsonNode
    | Bad of string

type State = {
    Project: string
    Catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>
    CurrentCatalog: Bootstrap.Catalog
    Assemblies: Assembly list
    Snapshot: Session.Snapshot
    Sources: Map<ModuleId, SourceFile>
    Version: int64
    Library: Library.Library
    Interfaces: Map<ModuleId, Interface>
    BuildCache: Build.Cache
    Diagnostics: Diagnostic list
    /// What `check` knows from the last time, for the catalog it was made with.
    Checker: (Bootstrap.Catalog * Everything.Checker) option
}

let start
    project
    assemblies
    (catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>)
    : Result<State, Diagnostic list> =
    catalog ()
    |> Result.bind (fun found ->
        let snapshot, reply = Session.update 0L [] (Session.empty found)
        if reply.Diagnostics.IsEmpty then
            Ok {
                Project = project
                Catalog = catalog
                CurrentCatalog = found
                Assemblies = assemblies
                Snapshot = snapshot
                Sources = Map.empty
                Version = 0L
                Library = Library.load assemblies
                Interfaces = reply.Interfaces
                BuildCache = Build.empty
                Diagnostics = []
                Checker = None
            }
        else
            Error reply.Diagnostics)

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

let private scan (state: State) : State =
    let files = Project.sources state.Project
    let present = files |> List.map _.Id |> HashSet
    let edits = ResizeArray<Session.Edit>()
    for source in files do
        match Map.tryFind source.Id state.Sources with
        | Some before when before = source -> ()
        | _ -> edits.Add(Session.Replace source)
    for id in state.Sources.Keys do
        if not (present.Contains id) then edits.Add(Session.Remove id)
    if edits.Count = 0 then
        state
    else
        let version = state.Version + 1L
        let snapshot, reply = Session.update version (List.ofSeq edits) state.Snapshot
        let sources =
            (state.Sources, List.ofSeq edits)
            ||> List.fold (fun sources edit ->
                match edit with
                | Session.Replace source -> sources.Add(source.Id, source)
                | Session.Remove id -> sources.Remove id
                | Session.Reconfigure _ -> sources)
        {
            state with
                Snapshot = snapshot
                Version = version
                Sources = sources
                Interfaces = reply.Interfaces
                Diagnostics = reply.Diagnostics
        }

let private moduleOf (state: State) (name: string) : ModuleId option =
    let parts = name.Split '.' |> List.ofArray
    state.Sources |> Map.keys |> Seq.tryFind (fun id -> id.Name = parts)

let private diagnosticJson (state: State) (item: Diagnostic) : JsonNode =
    let source = Diagnostics.lineAt (state.Sources |> Map.toList |> List.map snd) item.Path item.Range.Start.Line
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

let private ruleTargets (state: State) : Map<string, string> =
    try
        RulesReview.annotatedRules state.CurrentCatalog state.Snapshot state.Interfaces
        |> Array.map (fun rule -> rule.Name, rule.Type)
        |> Map.ofArray
    with _ ->
        Map.empty

let private itemJson (rules: Map<string, string>) (answers: Editing.Answers) id (item: Editing.Outline) : JsonNode =
    let hover = answers.Hover(id, item.Range.Start.Offset)
    let typeText, doc =
        match hover with
        | Some(code, documentation, _) -> code, documentation
        | None -> "", None
    let fields =
        [
            "name", text item.Name
            "kind", text (kindName item.Kind)
            "line", number item.Range.Start.Line
            if typeText <> "" then "type", text typeText
            match doc with
            | Some found -> "doc", text found
            | None -> ()
        ]
        @ (match Map.tryFind (dotted id.Name + "." + item.Name) rules with
           | Some guarded -> [ "rule", text guarded ]
           | None -> [])
    object' fields

let private offered (state: State) =
    Bootstrap.offered state.CurrentCatalog |> List.map (fun id -> dotted id.Name) |> List.distinct |> List.sort

/// What a library module exposes, with the types and the documents its source has.
let private lookInLibrary (state: State) (answers: Editing.Answers) named : Outcome =
    let found =
        Bootstrap.offered state.CurrentCatalog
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
            for item in answers.Outline id do
                for item in item :: item.Inside do
                    if isExposed item then itemJson Map.empty answers id item
        ]
        Good(object' [ "module", text named; "items", array' items ])

/// The project's declarations with `query` in their names, or in their types.
let private search (state: State) (answers: Editing.Answers) rules (query: string) byType : Outcome =
    let found = [
        for KeyValue(id, source) in state.Sources do
            if id.Package = Project.package then
                for item in answers.Outline id do
                    for item in item :: item.Inside do
                        let hover = answers.Hover(id, item.Range.Start.Offset)
                        let typeText =
                            match hover with
                            | Some(code, _, _) -> code
                            | None -> ""
                        let matches =
                            if byType then
                                typeText.Contains(query, StringComparison.OrdinalIgnoreCase)
                            else
                                item.Name.Contains(query, StringComparison.OrdinalIgnoreCase)
                        if matches then
                            let guarded =
                                match Map.tryFind (dotted id.Name + "." + item.Name) rules with
                                | Some target -> [ "rule", text target ]
                                | None -> []
                            yield
                                object' (
                                    [
                                        "module", text (dotted id.Name)
                                        "name", text item.Name
                                        "kind", text (kindName item.Kind)
                                        "line", number item.Range.Start.Line
                                        if typeText <> "" then "type", text typeText
                                    ]
                                    @ guarded
                                )
    ]
    Good(array' found)

let private look (state: State) (arguments: JsonNode) : Outcome =
    let answers = Editing.Answers(state.Snapshot, Project.package)
    let rules = ruleTargets state
    let query = str arguments["query"]
    let named = str arguments["module"]
    if not (isNull query) then
        search state answers rules query (str arguments["by"] = "type")
    elif not (isNull named) then
        match moduleOf state named with
        | None -> lookInLibrary state answers named
        | Some id ->
            match answers.Source id with
            | None -> Bad $"Module '{named}' has no source."
            | Some _ ->
                let items = [
                    for item in answers.Outline id do
                        yield itemJson rules answers id item
                        for inside in item.Inside do
                            yield itemJson rules answers id inside
                ]
                Good(object' [ "module", text named; "items", array' items ])
    else
        Good(
            object' [
                "modules",
                array' [
                    for KeyValue(id, source) in state.Sources do
                        if id.Package = Project.package then
                            object' [ "name", text (dotted id.Name); "path", text source.Path ]
                ]
                "libraries", array' (offered state |> List.map text)
            ]
        )

// ---- uses

let private placeJson (place: Editing.Place) =
    object' [
        "path", text place.Source.Path
        "line", number place.Range.Start.Line
        "column", number place.Range.Start.Column
    ]

let private uses (state: State) (arguments: JsonNode) : Outcome =
    let named = str arguments["module"]
    let name = str arguments["name"]
    if isNull named || isNull name then
        Bad "Give 'module' and 'name'."
    else
        match moduleOf state named with
        | None -> Bad $"There is no module '{named}'."
        | Some id ->
            let answers = Editing.Answers(state.Snapshot, Project.package)
            let offset =
                answers.Outline id
                |> List.tryPick (fun item -> if item.Name = name then Some item.Range.Start.Offset else None)
            match offset with
            | None -> Bad $"'{named}' has no declaration named '{name}'."
            | Some offset ->
                Good(
                    object' [
                        "name", text (dotted id.Name + "." + name)
                        "references", array' (answers.References(id, offset, true) |> List.map placeJson)
                        "imports", array' (answers.Imports id |> List.map text)
                        "uses", array' (answers.Uses id |> List.map text)
                        "affects",
                        array' (answers.Affected id |> List.map (fun moduleId -> text (dotted moduleId.Name)))
                    ]
                )

// ---- check

/// Types, rules and tests in one answer, and what no rule or test would notice.
let private check (state: State) : State * Outcome =
    let diagnostics = "diagnostics", array' (state.Diagnostics |> List.map (diagnosticJson state))
    let checker =
        match state.Checker with
        | Some(catalog, checker) when obj.ReferenceEquals(catalog, state.CurrentCatalog) -> Ok checker
        | _ ->
            Project.withTests state.CurrentCatalog
            |> Result.map (fun catalog -> Everything.Checker(state.Project, catalog, state.Assemblies))
    match checker with
    | Error problems -> state, Bad(Diagnostics.text problems)
    | Ok checker ->
        let sources = Project.checks state.Project
        let answer = checker.Check sources
        let passed = Everything.exitCode answer = 0
        let missing =
            if passed && answer.Says then
                match checker.Gaps(sources, Everything.changes, (fun () -> true)) with
                | Ok gaps -> Everything.gapsText gaps
                | Error reason -> reason
            else
                ""
        { state with Checker = Some(state.CurrentCatalog, checker) },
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
    let folder = Directory.CreateTempSubdirectory("dotelm-eval-").FullName
    for KeyValue(name, bytes) in bundle.Assemblies do
        File.WriteAllBytes(Path.Combine(folder, name + ".dll"), bytes)
    folder

let private typeOf (snapshot: Session.Snapshot) (id: ModuleId) (nameOffset: int) : string option =
    let answers = Editing.Answers(snapshot, Project.package)
    match answers.Hover(id, nameOffset) with
    | Some(code, _, _) ->
        match code.IndexOf(" : ", StringComparison.Ordinal) with
        | mark when mark >= 0 -> Some(code.Substring(mark + 3))
        | _ -> Some code
    | None -> None

let private runOne
    (state: State)
    (runner: Evaluate.Runner)
    (id: ModuleId)
    (expr: string)
    (cache: Build.Cache)
    : JsonNode * Build.Cache =
    let cache = Build.withoutGenerated cache
    let source = state.Sources[id]
    let existing = state.Diagnostics |> List.filter (fun item -> item.Path = source.Path)
    if not existing.IsEmpty then
        object' [ "expression", text expr; "error", text ("The module has errors; correct them first.") ], cache
    else
        let name = syntheticName state.Snapshot source
        let synthetic, span, declStart = runSource source name expr
        let snapshot, reply = Session.update (state.Version + 1L) [ Session.Replace synthetic ] state.Snapshot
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
                    state.CurrentCatalog
                    snapshot
                    reply.Interfaces
                    []
                    (Some root)
                    cache
                    true
            with
            | Error problems -> object' [ "expression", text expr; "error", text (String.Join("\n", problems)) ], cache
            | Ok(nextCache, bundle, _) ->
                let folder = writeBundle bundle
                let answer = runner.Run(folder, bundle.Entry, 16384)
                Directory.Delete(folder, true)
                match answer["value"] with
                | null ->
                    match answer["fault"] with
                    | null ->
                        let problem = str answer["error"]
                        object' [ "expression", text expr; "error", text problem ], nextCache
                    | fault ->
                        let code = str fault["code"]
                        let expected = str fault["expected"]
                        let found = str fault["found"]
                        let fix = str fault["fix"]
                        let offset =
                            offsetOfLine
                                synthetic.Text
                                (fault["line"].GetValue<int>())
                                (fault["column"].GetValue<int>())
                        let mapped =
                            match placeIn span offset with
                            | Some(line, column, source) ->
                                object' [
                                    "line", number line
                                    "column", number column
                                    "code", text code
                                    "expected", text expected
                                    "found", text found
                                    "hint", text fix
                                    "source", text source
                                ]
                            | None ->
                                object' [
                                    "code", text code
                                    "expected", text expected
                                    "found", text found
                                    "hint", text fix
                                ]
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
                        let node, cache = runOne state runner id expr cache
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
        state.Sources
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
    let snapshot, reply = Session.update (state.Version + 1L) [ Session.Replace source ] state.Snapshot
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
        let session = Build.PropertySession(state.CurrentCatalog, state.Assemblies)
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
        Project.withTests state.CurrentCatalog
        |> Result.bind (fun catalog ->
            Build.properties catalog state.Assemblies (not full) (Project.checks state.Project))
    with
    | Error problems -> Bad(Diagnostics.text problems)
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
    let settings: MutationTesting.Options = {
        Count = whole "count" MutationTesting.defaults.Count
        Seed = whole "seed" MutationTesting.defaults.Seed
        Full = not (isNull arguments["full"]) && arguments["full"].GetValue<bool>()
    }
    match
        Project.withTests state.CurrentCatalog
        |> Result.mapError Diagnostics.text
        |> Result.bind (fun catalog ->
            let sources = Project.checks state.Project
            let tests = TestSuite.forMutation state.Project catalog state.Assemblies sources
            MutationTesting.run catalog state.Library tests sources settings)
    with
    | Error reason -> Bad reason
    | Ok report -> Good(JsonNode.Parse(MutationTesting.json report))

// ---- test

/// The report as text, which costs a model far less to read than every fact about tests that passed.
let private test (state: State) (arguments: JsonNode) : Outcome =
    let whole (name: string) fallback = if isNull arguments[name] then fallback else arguments[name].GetValue<int>()
    let settings = { Verification.defaults with Seed = whole "seed" 0; Count = whole "count" 100 }
    match Project.withTests state.CurrentCatalog with
    | Error problems -> Bad(Diagnostics.text problems)
    | Ok catalog ->
        let report =
            TestSuite.run catalog state.Assemblies state.Project (Option.ofObj (str arguments["test"])) settings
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
        let outcome = Format.formatText givenText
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
            match Format.formatFiles project false paths with
            | Error problem -> Bad problem
            | Ok outcomes ->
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

// ---- The one entry point

let call (state: State) (runner: Evaluate.Runner) (tool: string) (arguments: JsonNode) : State * Outcome =
    let state = scan state
    let arguments: JsonNode = if isNull arguments then JsonObject() :> JsonNode else arguments
    let state, outcome =
        match tool with
        | "look" -> state, look state arguments
        | "uses" -> state, uses state arguments
        | "run" -> runTool state runner arguments
        | "check" -> check state
        | "prove" -> state, prove state arguments
        | "format" -> state, formatTool state arguments
        | "mutate" -> state, mutate state arguments
        | "test" -> state, test state arguments
        | _ -> state, Bad $"There is no tool '{tool}'. Try look, uses, run, check, prove, test, format or mutate."
    let notices = Conditions.notices (state.Sources.Values |> Seq.map (fun source -> source.Path, source.Text))
    match outcome with
    | Good(:? JsonObject as node) when tool <> "prove" && not notices.IsEmpty ->
        node["notices"] <- array' (notices |> List.map text)
        state, outcome
    | _ -> state, outcome
