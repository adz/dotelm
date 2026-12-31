/// The operations of `dotelm inspect` and of the MCP server: look, uses, run, check and prove. They hold only the texts
/// of a project and ask the compiler written in Elm for each answer.
module DotElm.Cli.Inspect

open System
open System.IO
open System.Reflection
open System.Text
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Cli.Sources
open DotElm.Programs

type Outcome =
    | Good of JsonNode
    | Bad of string

/// The texts of a project, and what answers questions about them.
type State = {
    Project: string
    Library: Native.Own
    /// The same, with what the project says of missing lines. Only a check asks for them.
    ToCheck: Native.Own
    Assemblies: Assembly list
    Sources: SourceFile list
    Surroundings: Surroundings
}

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

let private errorDiagnostic (message: string) : Diagnostic =
    let point = { Offset = 0; Line = 1; Column = 1 }
    {
        Id = ""
        Code = "S001"
        Path = ""
        Range = { Start = point; End = point }
        Expected = ""
        Found = message
        Hint = ""
        Related = []
    }

/// Holds a project's texts and the compiler's view of its libraries.
let start
    (project: string)
    (library: Native.Own)
    (assemblies: Assembly list)
    (surroundings: Surroundings)
    : Result<State, Diagnostic list> =
    match Host.run ((Project.checksReader project).Read()) with
    | Error problem -> Error [ errorDiagnostic (string problem) ]
    | Ok sources ->
        Ok {
            Project = project
            Library = { library with Unwritten = Settings.Unwritten.NotAsked }
            ToCheck = library
            Assemblies = assemblies
            Sources = sources
            Surroundings = surroundings
        }

/// Reads the project's files again, keeping only their texts.
let scan (state: State) : Result<State, string> =
    (Project.checksReader state.Project).Read()
    |> Host.run
    |> Result.mapError string
    |> Result.map (fun sources -> { state with Sources = sources })

let private textsFor (part: Project.Part) (sources: SourceFile list) =
    let kept =
        match part with
        | Project.Part.Program ->
            sources |> List.filter (fun source -> source.Path.StartsWith("src/", StringComparison.Ordinal))
        | Project.Part.Everything -> sources
    kept |> List.map (fun source -> source.Path, source.Text)

let private said (state: State) (part: Project.Part) (wanted: string) : Result<string, string> =
    Native.said state.Project state.Library part (textsFor part state.Sources) wanted |> Host.run

let private editor (state: State) (question: string list) : Result<string, string> =
    said state Project.Part.Program ("editor " + String.concat " " question)

let private encodePath (path: string) = path.Replace(" ", "%20")

// ---- Small JSON helpers

let private moduleName (id: ModuleId) = dotted id.Name

let private sourceOf (state: State) (name: string) : SourceFile option =
    let parts = name.Split '.' |> List.ofArray
    state.Sources
    |> List.tryFind (fun source ->
        source.Id.Package = Project.package
        && source.Id.Name = parts
        && source.Path.StartsWith("src/", StringComparison.Ordinal))

let private lineAt (source: SourceFile) (line: int) : string option =
    let lines = source.Text.Replace("\r\n", "\n").Replace('\r', '\n').Split '\n'
    if line >= 1 && line <= lines.Length then Some(lines[line - 1]) else None

let private diagnosticJson (state: State) (item: Diagnostic) : JsonNode =
    let source =
        state.Sources
        |> List.tryFind (fun source -> source.Path = item.Path)
        |> Option.bind (fun source -> lineAt source item.Range.Start.Line)
    object' (
        [
            "path", text item.Path
            "code", text item.Code
            "line", number item.Range.Start.Line
            "column", number item.Range.Start.Column
            "expected", text item.Expected
            "found", text item.Found
            "hint", text item.Hint
        ]
        @ (match source with
           | Some found -> [ "source", text found ]
           | None -> [])
    )

let private notices (state: State) : string list =
    let srcSources =
        state.Sources |> List.filter (fun source -> source.Path.StartsWith("src/", StringComparison.Ordinal))
    if srcSources |> List.exists (fun source -> source.Text.Contains("--@")) then
        try
            Everything.notices state.Library srcSources
        with
        | Host.GivenUp reason
        | Host.Mistaken reason -> [ reason.Trim() ]
    else
        []

// ---- look

let private look (state: State) (arguments: JsonNode) : Outcome =
    let query = str arguments["query"]
    let named = str arguments["module"]
    let asked =
        if not (isNull query) then
            let byType = if str arguments["by"] = "type" then "type" else "name"
            editor state [ "look-search"; encodePath query; byType ]
        elif not (isNull named) then
            match editor state [ "look"; named ] with
            | Ok found when found.Trim() <> "null" -> Ok found
            | _ -> Error $"There is no module '{named}'. Ask look with no module for the list."
        else
            editor state [ "modules" ]
    match asked with
    | Error problem -> Bad problem
    | Ok found ->
        try
            let node = JsonNode.Parse found
            if isNull node || (node :? JsonValue) then
                Bad $"There is no module '{named}'. Ask look with no module for the list."
            else
                Good node
        with :? System.Text.Json.JsonException ->
            Bad found

// ---- uses

/// The most items of one list in an answer. A model pays for every word, and can ask on from what it gets.
[<Literal>]
let private mostListed = 40

let private listed (items: string list) : JsonNode =
    object' [ "count", number items.Length; "items", array' (items |> List.truncate mostListed |> List.map text) ]

let private placeText (place: JsonNode) : string =
    let source = place["source"]
    let path = source["path"].GetValue<string>()
    let range = place["range"]
    let line = range[1].GetValue<int>()
    let column = range[2].GetValue<int>()
    $"{path}:{line}:{column}"

let private outlineOffset (outline: JsonNode) (name: string) : int option =
    outline.AsArray()
    |> Seq.tryPick (fun item ->
        if item["name"].GetValue<string>() = name then
            let range = item["range"]
            let offset = range.[0].GetValue<int>()
            Some offset
        else
            None)

let private references (state: State) (named: string) (name: string) : Result<string list, string> =
    match sourceOf state named with
    | None -> Error $"There is no module '{named}'."
    | Some source ->
        let path = encodePath source.Path
        match editor state [ "outline"; path ] with
        | Error problem -> Error problem
        | Ok found ->
            let outline = JsonNode.Parse found
            match outlineOffset outline name with
            | None -> Error $"'{named}' has no declaration named '{name}'."
            | Some offset ->
                match editor state [ "references"; path; string offset; "yes" ] with
                | Error problem -> Error problem
                | Ok places ->
                    let places = JsonNode.Parse places
                    Ok [ for place in places.AsArray() -> placeText place ]

let private conditions (state: State) (named: string) (name: string) : string list =
    match sourceOf state named with
    | None -> []
    | Some source ->
        match editor state [ "conditions"; encodePath source.Path; name ] with
        | Error _ -> []
        | Ok found ->
            try
                let node = JsonNode.Parse found
                if isNull node then [] else [ for item in node.AsArray() -> item.GetValue<string>() ]
            with :? System.Text.Json.JsonException -> []

let private usesWish (state: State) (names: string list) : Result<string, string> =
    let sources: SourceFile list = state.Sources
    Uses.ask state.Project state.Library sources names |> Host.run

let private uses (state: State) (arguments: JsonNode) : Outcome =
    let named = str arguments["module"]
    let name = str arguments["name"]
    let target = str arguments["to"]
    if isNull named && isNull name then
        match usesWish state [] with
        | Ok found when found.TrimStart().StartsWith("{", StringComparison.Ordinal) -> Good(JsonNode.Parse found)
        | Ok problem -> Bad(problem.Trim())
        | Error problem -> Bad problem
    elif isNull named || isNull name then
        Bad "Give 'module' and 'name', or neither to list the functions that no rule or test gets to."
    else
        match references state named name with
        | Error problem -> Bad problem
        | Ok places ->
            let head = [ "name", text (named + "." + name); "references", listed places ]
            let head =
                match conditions state named name with
                | [] -> head
                | found -> head @ [ "conditions", array' (List.map text found) ]
            if not (isNull target) then
                match usesWish state [ named + "." + name; target ] with
                | Ok found when found.TrimStart().StartsWith("{", StringComparison.Ordinal) ->
                    Good(JsonNode.Parse found)
                | Ok problem -> Bad(problem.Trim())
                | Error problem -> Bad problem
            else
                match usesWish state [ named + "." + name ] with
                | Ok found when found.TrimStart().StartsWith("{", StringComparison.Ordinal) ->
                    let node = JsonNode.Parse found :?> JsonObject
                    for key, value in head do
                        if node.ContainsKey key then node[key] <- value.DeepClone() else node.Add(key, value)
                    Good node
                | Ok _ -> Good(object' head)
                | Error problem -> Bad problem

// ---- check

let private check (state: State) (checker: Everything.Checker) : Outcome =
    let sources = state.Sources
    let answer = checker.Check sources
    let diagnostics =
        answer.Report.Results
        |> List.choose (fun item ->
            if Verification.state item.Diagnostic.Code = "error" then Some item.Diagnostic else None)
        |> List.filter (fun item -> item.Path.StartsWith("src/", StringComparison.Ordinal))
    let passed = Everything.exitCode answer = 0
    let missing =
        if passed && answer.Says then
            match checker.Gaps(sources, Everything.changes, false, fun () -> true) with
            | Ok gaps -> Everything.gapsText gaps
            | Error reason -> reason
        else
            ""
    Good(
        object' [
            "diagnostics", array' (diagnostics |> List.map (diagnosticJson state))
            "passed", truth passed
            "report", text (Everything.text state.Project answer)
            "missing", text missing
        ]
    )

// ---- run

let private faultAnswer (fault: JsonNode) : JsonNode =
    let fields = [
        "line", number (fault["line"].GetValue<int>())
        "column", number (fault["column"].GetValue<int>())
        "code", text (str fault["code"])
        "expected", text (str fault["expected"])
        "found", text (str fault["found"])
        "hint", text (str fault["hint"])
    ]
    object' (
        fields
        @ (match fault["source"] with
           | source when not (isNull source) -> [ "source", text (source.GetValue<string>()) ]
           | _ ->
               match fault["place"] with
               | place when not (isNull place) && place.GetValue<string>() <> "" -> [
                   "place", text (place.GetValue<string>())
                 ]
               | _ -> [])
    )

let private runOne (runner: Evaluate.Runner) (state: State) (moduleName: string) (expression: string) =
    let limits = Verification.defaults.Limits
    match runner.Evaluate(state.Project, state.Library, state.Sources, moduleName, expression, limits, true) with
    | Error problem -> object' [ "expression", text expression; "error", text problem ]
    | Ok answer ->
        let node =
            try
                JsonNode.Parse answer
            with :? System.Text.Json.JsonException ->
                null
        match node with
        | null -> object' [ "expression", text expression; "error", text answer ]
        | found ->
            match found["fault"] with
            | fault when not (isNull fault) ->
                object' [ "expression", text expression; "errors", array' [ faultAnswer fault ] ]
            | _ -> found

let private runTool (state: State) (runner: Evaluate.Runner) (arguments: JsonNode) : Outcome =
    let named = str arguments["module"]
    let expressions = arguments["expressions"]
    if isNull named || isNull expressions || not (expressions :? JsonArray) then
        Bad "Give 'module' and an 'expressions' array."
    else
        match sourceOf state named with
        | None -> Bad $"There is no module '{named}'. Ask look with no module for the list."
        | Some source ->
            let list = [
                for item in (expressions :?> JsonArray) do
                    if not (isNull item) then item.GetValue<string>()
            ]
            if list.IsEmpty then
                Bad "Give at least one expression to run."
            else
                let results = list |> List.map (runOne runner state (moduleName source.Id))
                Good(object' [ "module", text named; "results", array' results ])

// ---- prove

let private verdictName verdict =
    match verdict with
    | Checks.Verdict.Proved -> "proved"
    | Checks.Verdict.Refuted -> "refuted"
    | Checks.Verdict.Refused -> "refused"
    | Checks.Verdict.Unknown -> "unknown"

let private answerJson (answer: Checks.Answer) : JsonNode =
    object' (
        [
            "property", text (dotted answer.Property.Module.Name + "." + answer.Property.Name)
            "verdict", text (verdictName answer.Verdict)
            "reason", text answer.Diagnostic.Found
        ]
        @ (match answer.Counterexample with
           | Some found -> [ "counterexample", text found ]
           | None -> [])
    )

let private noticeFields (notice: string option) =
    match notice with
    | Some found -> [ "notice", text found ]
    | None -> []

let private proveNamed (state: State) : Outcome =
    let work = Proving.prove (Proving.Known []) state.Surroundings state.Project state.Library state.Sources
    match Host.run work with
    | Error problem -> Bad problem
    | Ok(Error errors) -> Bad(Diagnostics.text errors)
    | Ok(Ok report) ->
        Good(
            object' (
                [
                    "answers", array' (report.Answers |> List.map answerJson)
                    "replayed", number report.Replayed
                    "reused", number report.Reused
                ]
                @ noticeFields report.Notice
            )
        )

/// What was tried for a definition, or for one of its rules.
let private proveWhy (state: State) (wanted: string) : Outcome =
    let work = Proving.explain state.Surroundings state.Project state.Library state.Sources wanted
    match Host.run work with
    | Error problem -> Bad problem
    | Ok(Error errors) -> Bad(Diagnostics.text errors)
    | Ok(Ok(report, _)) when report.Answers.IsEmpty ->
        Bad $"No rule is about '{wanted}'. Ask prove with no arguments for every rule."
    | Ok(Ok(report, conditions)) ->
        Good(
            object' (
                [ "answers", array' (report.Answers |> List.map answerJson); "why", Why.json false conditions ]
                @ noticeFields report.Notice
            )
        )

let private proveSource (state: State) (rule: string) : string * int =
    let imports =
        state.Sources
        |> List.filter (fun source ->
            source.Id.Package = Project.package && source.Path.StartsWith("src/", StringComparison.Ordinal))
        |> List.map (fun source -> source.Id.Name)
        |> List.sortBy dotted
        |> List.map (fun parts -> "import " + dotted parts)
    let normalized = rule.Replace("\r\n", "\n").Replace('\r', '\n')
    let header =
        "module DotElmProve exposing (dotelmProve)\n\n"
        + String.Join("\n", imports)
        + "\n\ndotelmProve : Bool\ndotelmProve =\n    "
    let lines = normalized.Split '\n'
    let body = StringBuilder()
    body.Append(header).Append(lines[0]) |> ignore
    for line in lines[1..] do
        body.Append('\n').Append("    ").Append(line) |> ignore
    body.ToString(), header.Length

let private proveGiven (state: State) (rule: string) : Outcome =
    let sourceText, bodyStart = proveSource state rule
    let normalized = rule.Replace("\r\n", "\n").Replace('\r', '\n')
    let synthetic: SourceFile = {
        Id = { Package = Project.package; Name = [ "DotElmProve" ] }
        Path = "checks/DotElmProve.elm"
        Text = sourceText
    }
    let work =
        Proving.conversation
            (Proving.Known [])
            (fun () -> true)
            state.Surroundings
            state.Project
            state.Library
            (state.Sources @ [ synthetic ])
            [ synthetic.Path, sourceText ]
            "prove"
            (fun _ what _ -> "failed nobody knows what this asks: " + what)
    match Host.run work with
    | Error problem -> Bad problem
    | Ok found when found.StartsWith("error\t", StringComparison.Ordinal) ->
        let errors = Told.read found
        let describe (item: Diagnostic) =
            let relative = item.Range.Start.Offset - bodyStart
            if relative >= 0 && relative <= normalized.Length then
                let before = normalized.Substring(0, relative)
                let lines = before.Split '\n'
                let line = lines.Length
                let column = lines[lines.Length - 1].Length
                $"{line}:{column}: {item.Code}: expected {item.Expected}; found {item.Found}. {item.Hint}"
            else
                $"{item.Range.Start.Line}:{item.Range.Start.Column}: {item.Code}: "
                + $"expected {item.Expected}; found {item.Found}. {item.Hint}"
        Bad(errors |> List.map describe |> String.concat "\n")
    | Ok found ->
        let lines = found.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
        let answers =
            lines
            |> List.filter (fun line -> line.StartsWith("answer\t", StringComparison.Ordinal))
            |> List.map Proving.answerOf
        match answers with
        | [ answer ] -> Good(answerJson answer)
        | _ ->
            Good(
                object' [ "answers", array' (answers |> List.map answerJson); "replayed", number 0; "reused", number 0 ]
            )

let private prove (state: State) (arguments: JsonNode) : Outcome =
    let rule, why = str arguments["rule"], str arguments["why"]
    if not (isNull rule) then proveGiven state rule
    elif not (isNull why) then proveWhy state why
    else proveNamed state

// ---- mutate

let private mutate (state: State) (arguments: JsonNode) : Outcome =
    let whole (name: string) fallback = if isNull arguments[name] then fallback else arguments[name].GetValue<int>()
    let settings: Missing.Settings = {
        Count = whole "count" Missing.defaults.Count
        Seed = whole "seed" Missing.defaults.Seed
    }
    match Native.errors state.Project state.Library Project.Part.Everything |> Host.run with
    | Error reason -> Bad reason
    | Ok errors when not errors.IsEmpty -> Bad(Diagnostics.text errors)
    | Ok _ ->
        let known = Proving.Known []
        let found =
            Missing.look
                known
                (fun () -> true)
                state.Project
                state.Library
                state.Assemblies
                state.Sources
                state.Surroundings
                settings
                Set.empty
            |> Host.run
        match found with
        | Error reason -> Bad reason
        | Ok found -> Good(JsonNode.Parse(Missing.json settings found))

// ---- test

/// The report as text, which costs a model far less to read than every fact about tests that passed.
let private test (state: State) (arguments: JsonNode) : Outcome =
    let whole (name: string) fallback = if isNull arguments[name] then fallback else arguments[name].GetValue<int>()
    let settings = { Verification.defaults with Seed = whole "seed" 0; Count = whole "count" 100 }
    let report =
        TestSuite.run
            state.Library
            state.Assemblies
            state.Surroundings
            state.Project
            (Option.ofObj (str arguments["test"]))
            settings
            state.Sources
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
        let outcome = Format.formatText givenText |> Host.get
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
            let outcomes = Format.formatFiles project false paths |> Host.get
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

let private answer
    (state: State)
    (checker: Everything.Checker)
    (runner: Evaluate.Runner)
    (tool: string)
    (arguments: JsonNode)
    : Outcome =
    let arguments: JsonNode = if isNull arguments then JsonObject() :> JsonNode else arguments
    let outcome =
        match tool with
        | "look" -> look state arguments
        | "uses" -> uses state arguments
        | "run" -> runTool state runner arguments
        | "check" -> check state checker
        | "prove" -> prove state arguments
        | "format" -> formatTool state arguments
        | "mutate" -> mutate state arguments
        | "test" -> test state arguments
        | _ -> Bad $"There is no tool '{tool}'. Try look, uses, run, check, prove, test, format or mutate."
    match outcome with
    | Good(:? JsonObject as node) when tool <> "prove" ->
        let found = notices state
        if not found.IsEmpty then node["notices"] <- array' (found |> List.map text)
        outcome
    | _ -> outcome

/// A project that is asked about again and again. It holds only the texts, and reads them again when a question comes.
type Session(start: State, runner: Evaluate.Runner) =
    let mutable state = start
    let reader = Project.checksReader start.Project
    let checker = new Everything.Checker(start.Project, start.ToCheck, start.Assemblies, start.Surroundings)
    let mutable seen: SourceFile list option = None
    let mutable checkedCount = 0L
    let refresh () =
        match reader.Read() |> Host.run with
        | Error problem -> Error(string problem)
        | Ok sources ->
            match seen with
            | Some before when before = sources -> ()
            | _ ->
                seen <- Some sources
                checkedCount <- checkedCount + 1L
            state <- { state with Sources = sources }
            Ok()
    member _.Ask(tool: string, arguments: JsonNode) : Outcome =
        match refresh () with
        | Error problem -> Bad problem
        | Ok() -> answer state checker runner tool arguments
    /// Does the work that every question needs, before the first one is asked. A project with errors is no problem
    /// here: the question tells about them.
    member _.Prepare() : unit = refresh () |> ignore
    /// How many times the program was checked because files had changed.
    member _.Checked: int64 = checkedCount
