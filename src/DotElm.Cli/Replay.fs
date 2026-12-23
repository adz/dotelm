/// `dotelm replay`: runs a control program's logic over a recording, as the logic is now.
module DotElm.Cli.Replay

open System
open System.Reflection
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.Console
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate

type private Scan = { Time: string; Inputs: string; Outputs: string option }

type private Recording = { Start: string; Scans: Scan list }

type private ConditionCheck = { Kind: string; Text: string; Place: string; Expression: string }

type private InvariantFunction = { Name: string; Pattern: string; Body: string }

type private LogicSetup = {
    Parameters: string option list
    Invariants: InvariantFunction list
    Checks: ConditionCheck list
}

type private Logic = { Module: ModuleId; Name: string; FullName: string; Setup: LogicSetup }

type private Difference = {
    Number: int
    StateBefore: string
    Inputs: string
    Result: string
    Recorded: string option
    Now: string
    Condition: int option
}

type private Expression = { Text: string; ValueLines: Map<int, string> }

type private RunResult =
    | Value of string * bool
    | Fault of JsonNode
    | Refused of string

type private ChunkResult =
    | ChunkDone of string
    | ChunkDiff of Difference
    | ChunkFault of JsonNode
    | ChunkRefused of string

type private Context = {
    State: Inspect.State
    Runner: Evaluate.Runner
    Logic: Logic
    Recording: Recording
    mutable Cache: Build.Cache
}

type private Verdict =
    | Same of int
    | Differs of string
    | HasCondition of string
    | HasFault of string

type private KeptFile = {
    Path: string
    Relative: string
    Logic: string
    Name: string
    Lines: string list
    Content: string
}

let private str (node: JsonNode) = if isNull node then null else node.GetValue<string>()

let private readLines (path: string) : Flow<Host, string, string list> = flow {
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if not there then return! Error $"There is no recording file '{path}'."
    let! lines =
        FileSystem.readAllLines path
        |> Flow.mapError (fun problem -> $"The recording '{path}' could not be read: {problem}.")
    return List.ofArray lines
}

let private parseObject (line: string) : JsonElement option =
    try
        use document = JsonDocument.Parse line
        if document.RootElement.ValueKind = JsonValueKind.Object then Some(document.RootElement.Clone()) else None
    with :? JsonException ->
        None

let private textField (name: string) (element: JsonElement) : string option =
    match element.TryGetProperty name with
    | true, value when value.ValueKind = JsonValueKind.String -> Some(value.GetString())
    | _ -> None

let private isVersionOne (element: JsonElement) =
    match element.TryGetProperty "recording" with
    | true, version -> version.ValueKind = JsonValueKind.Number && version.GetDouble() = 1.0
    | _ -> false

let private parseFirst (path: string) (line: string) : Result<string, string> =
    match parseObject line with
    | None -> Error $"'{path}' is not a recording."
    | Some element ->
        match textField "start" element, textField "ended" element, isVersionOne element with
        | Some start, Some _, true -> Ok start
        | _ -> Error $"'{path}' is not a recording."

let private parseScan (path: string) (number: int) (line: string) : Result<Scan, string> =
    match parseObject line with
    | None -> Error $"'{path}' is not a recording: line {number} is not a scan."
    | Some element ->
        match textField "time" element, textField "inputs" element with
        | Some time, Some inputs ->
            let outputs =
                match element.TryGetProperty "outputs" with
                | false, _ -> Ok None
                | true, value when value.ValueKind = JsonValueKind.String -> Ok(Some(value.GetString()))
                | _ -> Error $"'{path}' is not a recording: line {number} has bad outputs."
            outputs |> Result.map (fun outputs -> { Time = time; Inputs = inputs; Outputs = outputs })
        | _ -> Error $"'{path}' is not a recording: line {number} is not a scan."

let private parseRecording (path: string) (lines: string list) : Result<Recording, string> =
    let lines = lines |> List.rev |> List.skipWhile String.IsNullOrWhiteSpace |> List.rev
    match lines with
    | [] -> Error $"'{path}' is not a recording."
    | first :: rest ->
        match parseFirst path first with
        | Error problem -> Error problem
        | Ok start ->
            let scans = ResizeArray<Scan>()
            let mutable problem = None
            rest
            |> List.iteri (fun index line ->
                if problem.IsNone then
                    match parseScan path (index + 2) line with
                    | Ok scan -> scans.Add scan
                    | Error reason -> problem <- Some reason)
            match problem with
            | Some reason -> Error reason
            | None -> Ok { Start = start; Scans = List.ofSeq scans }

let private wordCharacter (character: char) = Char.IsLetterOrDigit character || character = '_'

let private forbiddenIn (value: string) : string option =
    let mutable quote = '\000'
    let mutable escaped = false
    let mutable index = 0
    let mutable found = None
    while found.IsNone && index < value.Length do
        let current = value[index]
        if quote <> '\000' then
            if escaped then escaped <- false
            elif current = '\\' then escaped <- true
            elif current = quote then quote <- '\000'
            index <- index + 1
        elif current = '"' || current = '\'' then
            quote <- current
            index <- index + 1
        elif
            current = '<'
            && (value.Substring(index).StartsWith "<function>" || value.Substring(index).StartsWith "<internals>")
        then
            let token = if value.Substring(index).StartsWith "<function>" then "<function>" else "<internals>"
            found <- Some token
        elif wordCharacter current then
            let start = index
            while index < value.Length && wordCharacter value[index] do
                index <- index + 1
            let token = value.Substring(start, index - start)
            if token = "NaN" || token = "Infinity" then found <- Some token
        else
            index <- index + 1
    found

let private checkValues (recording: Recording) : Result<Recording, string> =
    let values = [
        recording.Start
        for scan in recording.Scans do
            scan.Inputs
            match scan.Outputs with
            | Some outputs -> outputs
            | None -> ()
    ]
    match values |> List.tryPick forbiddenIn with
    | Some token -> Error $"The recording contains a value that is not an Elm literal here: {token}."
    | None -> Ok recording

let private moduleOf (state: Inspect.State) (name: string) : ModuleId option =
    let parts = name.Split '.' |> List.ofArray
    state.Held.Sources |> Map.keys |> Seq.tryFind (fun id -> id.Package = Project.package && id.Name = parts)

let rec private functionArguments (syntax: Located<TypeSyntax>) =
    match syntax.Value with
    | FunctionType(argument, rest) -> argument :: functionArguments rest
    | _ -> []

let rec private namedType (syntax: Located<TypeSyntax>) =
    match syntax.Value with
    | TypeName(name) -> List.tryLast name.Value
    | TypeApplication(head, _) -> namedType head
    | _ -> None

let private separateSettingsRefusal (source: SourceFile) (functionName: string) (logicName: string) =
    match (Parser.parsePartial source.Text).Tree with
    | None -> None
    | Some tree ->
        let aliases =
            tree.Declarations
            |> List.choose (fun declaration ->
                match declaration.Value with
                | TypeAlias(identifier, _, syntax) -> Some(identifier.Value, syntax)
                | _ -> None)
            |> Map.ofList
        let rec isRecord seen (syntax: Located<TypeSyntax>) =
            match syntax.Value with
            | RecordType _ -> true
            | TypeName(name) ->
                match List.tryLast name.Value with
                | Some last when not (Set.contains last seen) ->
                    aliases |> Map.tryFind last |> Option.exists (isRecord (Set.add last seen))
                | _ -> false
            | TypeApplication(head, _) -> isRecord seen head
            | _ -> false
        let annotation =
            tree.Declarations
            |> List.tryPick (fun declaration ->
                match declaration.Value with
                | TypeAnnotation(identifier, syntax) when identifier.Value = functionName -> Some syntax
                | _ -> None)
        match annotation with
        | Some syntax ->
            match functionArguments syntax with
            | first :: _ :: _ :: _ when isRecord Set.empty first ->
                Some(
                    $"The logic '{logicName}' takes settings as a separate record argument; "
                    + "put them inside inputs as inputs.settings and keep inputs -> state -> ( state, outputs )."
                )
            | _ -> None
        | None -> None

let private findLogic (state: Inspect.State) (logicName: string) : Result<Logic, string> =
    match logicName.LastIndexOf '.' with
    | mark when mark > 0 && mark < logicName.Length - 1 ->
        let moduleName = logicName.Substring(0, mark)
        let functionName = logicName.Substring(mark + 1)
        match moduleOf state moduleName with
        | None -> Error $"There is no module '{moduleName}' in the project."
        | Some id ->
            let found =
                state.Answers.Declared id
                |> List.tryFind (fun item ->
                    item.Item.Name = functionName
                    && (item.Item.Kind = Editing.Kind.Function || item.Item.Kind = Editing.Kind.Value))
            match found with
            | None -> Error $"There is no logic '{logicName}' in the module '{moduleName}'."
            | Some _ ->
                match separateSettingsRefusal state.Held.Sources[id] functionName logicName with
                | Some refusal -> Error refusal
                | None ->
                    Ok {
                        Module = id
                        Name = functionName
                        FullName = logicName
                        Setup = { Parameters = []; Invariants = []; Checks = [] }
                    }
    | _ -> Error "Give the logic as Module.name, such as Tank.scan."

let private sourceSlice (text: string) (range: SourceRange) =
    text.Substring(range.Start.Offset, range.End.Offset - range.Start.Offset).Trim()

let private singleLine (text: string) =
    String.Join(" ", text.Split([| '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)).Trim()

let private pathLeaf (path: string) =
    let mark = path.LastIndexOfAny [| '/'; '\\' |]
    if mark < 0 then path else path.Substring(mark + 1)

let private withoutExtension (name: string) =
    if name.EndsWith(".jsonl", StringComparison.Ordinal) then name.Substring(0, name.Length - 6) else name

let private logicDeclaration (name: string) (tree: Module) =
    tree.Declarations
    |> List.tryPick (fun declaration ->
        match declaration.Value with
        | ConditionedValue(Named(identifier, parameters), conditions, _) when identifier.Value = name ->
            Some(parameters, conditions)
        | ValueDeclaration(Named(identifier, parameters), _) when identifier.Value = name ->
            Some(parameters, ([]: Located<Condition> list))
        | _ -> None)

let private stateTypeName (name: string) (tree: Module) =
    tree.Declarations
    |> List.tryPick (fun declaration ->
        match declaration.Value with
        | TypeAnnotation(identifier, syntax) when identifier.Value = name ->
            functionArguments syntax |> List.tryItem 1 |> Option.bind namedType
        | _ -> None)

let private logicChecks (source: SourceFile) (tree: Module) (name: string) =
    match logicDeclaration name tree with
    | None -> [], []
    | Some(parameters, conditions) ->
        let patterns =
            parameters
            |> List.map (fun pattern ->
                match pattern.Value with
                | WildcardPattern -> None
                | _ -> Some(singleLine (sourceSlice source.Text pattern.Range)))
        let checks =
            conditions
            |> List.map (fun condition ->
                let body = condition.Value.Body
                {
                    Kind =
                        match condition.Value.Kind with
                        | Requires -> "requires"
                        | Ensures -> "ensures"
                    Text = sourceSlice source.Text body.Range
                    Place = $"{source.Path}:{condition.Range.Start.Line}:{condition.Range.Start.Column}"
                    Expression = Printer.printExpression body
                })
        patterns, checks

let private invariantChecks (source: SourceFile) (tree: Module) (target: string option) =
    match target with
    | None -> [], []
    | Some target ->
        let functions = ResizeArray<InvariantFunction>()
        let checks = ResizeArray<ConditionCheck>()
        for declaration in tree.Declarations do
            match declaration.Value with
            | InvariantDeclaration(targetName, pattern, body) when targetName.Value = target ->
                let name = $"dotelmReplayInvariant{functions.Count + 1}"
                functions.Add {
                    Name = name
                    Pattern = singleLine (sourceSlice source.Text pattern.Range)
                    Body = Printer.printExpression body
                }
                let text = singleLine (sourceSlice source.Text declaration.Range)
                let place = $"{source.Path}:{declaration.Range.Start.Line}:{declaration.Range.Start.Column}"
                checks.Add {
                    Kind = "invariant"
                    Text = text
                    Place = place
                    Expression = $"dotelmReplayNumber /= 1 || {name} dotelmReplayState"
                }
                checks.Add { Kind = "invariant"; Text = text; Place = place; Expression = $"{name} dotelmReplayNext" }
            | _ -> ()
        List.ofSeq functions, List.ofSeq checks

let private prepareSetup (state: Inspect.State) (logic: Logic) : LogicSetup =
    let source = state.Held.Sources[logic.Module]
    match (Parser.parsePartial source.Text).Tree with
    | None -> { Parameters = []; Invariants = []; Checks = [] }
    | Some tree ->
        let parameters, checks = logicChecks source tree logic.Name
        let invariants, invariantChecks = invariantChecks source tree (stateTypeName logic.Name tree)
        { Parameters = parameters; Invariants = invariants; Checks = checks @ invariantChecks }

let private moduleErrors (state: Inspect.State) (diagnostics: Diagnostic list) =
    let names =
        state.Held.Sources
        |> Map.toSeq
        |> Seq.map (fun (id, source) -> source.Path, String.Join(".", id.Name))
        |> Map.ofSeq
    diagnostics
    |> List.groupBy _.Path
    |> List.map (fun (path, items) ->
        let name = Map.tryFind path names |> Option.defaultValue path
        $"The module {name} has errors:\n" + Diagnostics.text items)
    |> String.concat "\n"

let private assemblyOf (folder: string) : Flow<Host, string, Reflection.Assembly option> = flow {
    let! built = Libraries.assembly folder
    match built with
    | None -> return None
    | Some path ->
        let found = Reflection.Assembly.LoadFrom path
        let builtIns = typeof<DotElm.Core.Order>.Assembly :: Libraries.builtInCode
        let wanted = not (List.contains found builtIns) && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false)
        return if wanted then Some found else None
}

let private prepareProject (project: string) : Flow<Host, string, Bootstrap.Catalog * Reflection.Assembly list> = flow {
    let! settings = Settings.read project
    let! libraries =
        Catalogs.loadWith Project.libraries (Libraries.builtIn @ settings.Libraries)
        |> Flow.mapError (fun problems -> Diagnostics.text problems)
    let! catalog = Catalogs.forProject project libraries |> Flow.mapError (fun problems -> Diagnostics.text problems)
    let! assemblies = settings.Libraries |> Flow.traverse assemblyOf
    let builtIns = typeof<DotElm.Core.Order>.Assembly :: Libraries.builtInCode
    return catalog, builtIns @ List.choose id assemblies
}

let private addLine
    (lines: ResizeArray<string>)
    (values: ResizeArray<int * string>)
    (text: string)
    (value: string option)
    =
    lines.Add text
    match value with
    | Some value -> values.Add(lines.Count, value)
    | None -> ()
    lines.Count

let private addScans (add: string -> string option -> unit) (scans: (int * Scan) list) =
    let mutable index = 0
    for _, scan in scans do
        if index = 0 then
            add $"        [ ( {scan.Inputs}" (Some scan.Inputs)
        else
            add $"        , ( {scan.Inputs}" (Some scan.Inputs)
        match scan.Outputs with
        | Some outputs -> add $"          , Just {outputs}" (Some outputs)
        | None -> add "          , Nothing" None
        add "          )" None
        index <- index + 1
    add "        ]" None

let private addInvariantFunctions (add: string -> string option -> unit) (setup: LogicSetup) =
    for invariant in setup.Invariants do
        add $"    {invariant.Name} {invariant.Pattern} =" None
        add $"        {invariant.Body}" None

let private addGoBindings (add: string -> string option -> unit) (logicName: string) (setup: LogicSetup) =
    add "    dotelmReplayGo dotelmReplayNumber dotelmReplayState dotelmReplayRemaining =" None
    add "        case dotelmReplayRemaining of" None
    add "            [] ->" None
    add "                ( dotelmReplayState, Nothing )" None
    add "            ( dotelmReplayInputsValue, dotelmReplayRecorded ) :: dotelmReplayRest ->" None
    add "                let" None
    add "                    dotelmReplayArg0 =" None
    add "                        dotelmReplayInputsValue" None
    add "                    dotelmReplayArg1 =" None
    add "                        dotelmReplayState" None
    setup.Parameters
    |> List.truncate 2
    |> List.iteri (fun index pattern ->
        match pattern with
        | Some patternText ->
            add $"                    {patternText} =" None
            add $"                        dotelmReplayArg{index}" None
        | None -> ())
    add "                    dotelmReplayResult =" None
    add $"                        {logicName} dotelmReplayArg0 dotelmReplayArg1" None
    add "                    dotelmReplayNext =" None
    add "                        Tuple.first dotelmReplayResult" None
    add "                    dotelmReplayNow =" None
    add "                        Tuple.second dotelmReplayResult" None
    add "                    result =" None
    add "                        dotelmReplayResult" None
    add "                in" None

let private recordBranch (add: string -> string option -> unit) (condition: string) =
    add
        ("                            ( dotelmReplayState, Just { number = dotelmReplayNumber"
         + ", state = dotelmReplayState, inputs = dotelmReplayInputsValue"
         + $", result = dotelmReplayResult, recorded = dotelmReplayRecorded"
         + $", now = dotelmReplayNow, condition = {condition} }} )")
        None

let private addGoDecision (add: string -> string option -> unit) (setup: LogicSetup) =
    setup.Checks
    |> List.iteri (fun index check ->
        let keyword = if index = 0 then "if" else "else if"
        add $"                {keyword} not ({check.Expression}) then" None
        recordBranch add $"Just {index + 1}")
    let indent = if setup.Checks.IsEmpty then "                " else "                    "
    if not setup.Checks.IsEmpty then add "                else" None
    add $"{indent}case dotelmReplayRecorded of" None
    add $"{indent}    Just dotelmReplayExpected ->" None
    add $"{indent}        if dotelmReplayNow == dotelmReplayExpected then" None
    add $"{indent}            dotelmReplayGo (dotelmReplayNumber + 1) dotelmReplayNext dotelmReplayRest" None
    add $"{indent}        else" None
    recordBranch add "Nothing"
    add $"{indent}    Nothing ->" None
    recordBranch add "Nothing"

let private comparisonExpression
    (logicName: string)
    (setup: LogicSetup)
    (start: string)
    (firstNumber: int)
    (scans: (int * Scan) list)
    : Expression =
    let lines = ResizeArray<string>()
    let values = ResizeArray<int * string>()
    let add text value = addLine lines values text value |> ignore
    add "let" None
    add "    dotelmReplayStart =" None
    add $"        {start}" (Some start)
    add "    dotelmReplayScans =" None
    addScans add scans
    addInvariantFunctions add setup
    addGoBindings add logicName setup
    addGoDecision add setup
    add "in" None
    add $"dotelmReplayGo {firstNumber} dotelmReplayStart dotelmReplayScans" None
    { Text = String.Join("\n", lines); ValueLines = Map.ofSeq values }

let private addInputList (add: string -> string option -> unit) (inputs: string list) =
    add "    dotelmReplayInputs =" None
    inputs
    |> List.iteri (fun index input ->
        let prefix = if index = 0 then "[ " else ", "
        add $"        {prefix}{input}" (Some input))
    add "        ]" None

let private replayExpression (logicName: string) (state: string) (inputs: string list) : Expression =
    let lines = ResizeArray<string>()
    let values = ResizeArray<int * string>()
    let add text value = addLine lines values text value |> ignore
    add "let" None
    add "    dotelmReplayStart =" None
    add $"        {state}" (Some state)
    addInputList add inputs
    add "    dotelmReplayGo dotelmReplayState dotelmReplayRemaining =" None
    add "        case dotelmReplayRemaining of" None
    add "            [] ->" None
    add "                dotelmReplayState" None
    add "            dotelmReplayInputsValue :: dotelmReplayRest ->" None
    add "                let" None
    add "                    ( dotelmReplayNext, _ ) =" None
    add $"                        {logicName} dotelmReplayInputsValue dotelmReplayState" None
    add "                in" None
    add "                dotelmReplayGo dotelmReplayNext dotelmReplayRest" None
    add "in" None
    add "dotelmReplayGo dotelmReplayStart dotelmReplayInputs" None
    { Text = String.Join("\n", lines); ValueLines = Map.ofSeq values }

let private outputsExpression (logicName: string) (state: string) (inputs: string list) : Expression =
    let lines = ResizeArray<string>()
    let values = ResizeArray<int * string>()
    let add text value = addLine lines values text value |> ignore
    add "let" None
    add "    dotelmReplayStart =" None
    add $"        {state}" (Some state)
    addInputList add inputs
    add "    dotelmReplayGo dotelmReplayState dotelmReplayRemaining dotelmReplayCollected =" None
    add "        case dotelmReplayRemaining of" None
    add "            [] ->" None
    add "                ( dotelmReplayState, List.reverse dotelmReplayCollected )" None
    add "            dotelmReplayInputValue :: dotelmReplayRest ->" None
    add "                let" None
    add "                    ( dotelmReplayNext, dotelmReplayOutput ) =" None
    add $"                        {logicName} dotelmReplayInputValue dotelmReplayState" None
    add "                in" None
    add
        "                dotelmReplayGo dotelmReplayNext dotelmReplayRest (dotelmReplayOutput :: dotelmReplayCollected)"
        None
    add "in" None
    add "dotelmReplayGo dotelmReplayStart dotelmReplayInputs []" None
    { Text = String.Join("\n", lines); ValueLines = Map.ofSeq values }

let private splitTop (text: string) : string list =
    let parts = ResizeArray<string>()
    let mutable depth = 0
    let mutable quote = '\000'
    let mutable escaped = false
    let mutable start = 0
    for index in 0 .. text.Length - 1 do
        let current = text[index]
        if quote <> '\000' then
            if escaped then escaped <- false
            elif current = '\\' then escaped <- true
            elif current = quote then quote <- '\000'
        elif current = '"' || current = '\'' then
            quote <- current
        elif current = '(' || current = '[' || current = '{' then
            depth <- depth + 1
        elif current = ')' || current = ']' || current = '}' then
            depth <- depth - 1
        elif current = ',' && depth = 0 then
            parts.Add(text.Substring(start, index - start))
            start <- index + 1
    parts.Add(text.Substring start)
    List.ofSeq parts

let private parseTuple (text: string) : (string * string) option =
    let trimmed = text.Trim()
    if trimmed.Length >= 2 && trimmed[0] = '(' && trimmed[trimmed.Length - 1] = ')' then
        match splitTop (trimmed.Substring(1, trimmed.Length - 2)) with
        | [ left; right ] -> Some(left.Trim(), right.Trim())
        | _ -> None
    else
        None

let private parseList (text: string) : string list option =
    let trimmed = text.Trim()
    if trimmed.Length >= 2 && trimmed[0] = '[' && trimmed[trimmed.Length - 1] = ']' then
        let inner = trimmed.Substring(1, trimmed.Length - 2).Trim()
        if inner = "" then Some [] else Some(splitTop inner |> List.map (fun item -> item.Trim()))
    else
        None

let private parseMaybe (text: string) : string option option =
    let trimmed = text.Trim()
    if trimmed = "Nothing" then Some None
    elif trimmed.StartsWith("Just ", StringComparison.Ordinal) then Some(Some(trimmed.Substring(5).Trim()))
    else None

let private parseRecord (text: string) : Map<string, string> option =
    let trimmed = text.Trim()
    if trimmed.Length >= 2 && trimmed[0] = '{' && trimmed[trimmed.Length - 1] = '}' then
        let inner = trimmed.Substring(1, trimmed.Length - 2)
        let fields = ResizeArray<string * string>()
        let mutable valid = true
        for part in splitTop inner do
            let field = part.Trim()
            if field <> "" then
                let mark = field.IndexOf(" = ", StringComparison.Ordinal)
                if mark < 0 then
                    valid <- false
                else
                    fields.Add(field.Substring(0, mark).Trim(), field.Substring(mark + 3).Trim())
        if valid then Some(Map.ofSeq fields) else None
    else
        None

let private parseCondition (text: string) : int option option =
    match parseMaybe text with
    | Some None -> Some None
    | Some(Some numberText) ->
        match Int32.TryParse numberText with
        | true, number -> Some(Some number)
        | _ -> None
    | None -> None

let private parseDifference (text: string) : Difference option =
    match parseRecord text with
    | None -> None
    | Some fields ->
        let field name = Map.tryFind name fields
        match
            field "number",
            field "state",
            field "inputs",
            field "result",
            field "recorded",
            field "now",
            field "condition"
        with
        | Some numberText, Some stateBefore, Some inputs, Some result, Some savedText, Some now, Some ruleText ->
            match Int32.TryParse numberText, parseMaybe savedText, parseCondition ruleText with
            | (true, number), Some recorded, Some condition ->
                Some {
                    Number = number
                    StateBefore = stateBefore
                    Inputs = inputs
                    Result = result
                    Recorded = recorded
                    Now = now
                    Condition = condition
                }
            | _ -> None
        | _ -> None

let private parseComparison (text: string) : ChunkResult option =
    match parseTuple text with
    | None -> None
    | Some(finalState, maybeText) ->
        match parseMaybe maybeText with
        | None -> None
        | Some None -> Some(ChunkDone finalState)
        | Some(Some differenceText) -> parseDifference differenceText |> Option.map ChunkDiff

let private diagnose (context: Context) (expression: Expression) (errors: JsonArray) : string =
    let first = errors[0]
    let lineNode = first["line"]
    let value = if isNull lineNode then None else Map.tryFind (lineNode.GetValue<int>()) expression.ValueLines
    let found = str first["found"]
    let start = found.IndexOf '\''
    let finish = found.LastIndexOf '\''
    let unknown =
        if found.StartsWith("unknown value", StringComparison.Ordinal) && start >= 0 && finish > start then
            Some(found.Substring(start + 1, finish - start - 1))
        else
            None
    let unreadable =
        match unknown with
        | Some name -> Some name
        | None -> value
    match unreadable with
    | Some value -> $"The recording contains a value that is not an Elm literal here: {value.Trim()}."
    | None -> $"The logic '{context.Logic.FullName}' does not have the type inputs -> state -> ( state, outputs )."

let private classify (context: Context) (expression: Expression) (node: JsonNode) : RunResult =
    if not (isNull node["value"]) then
        let value = str node["value"]
        let truncated = not (isNull node["truncated"]) && node["truncated"].GetValue<bool>()
        Value(value, truncated)
    elif not (isNull node["errors"]) then
        let errors = node["errors"] :?> JsonArray
        let first = errors[0]
        if not (isNull first["place"]) then Fault first else Refused(diagnose context expression errors)
    else
        Refused(str node["error"])

let private evaluate (context: Context) (expression: Expression) : RunResult =
    let node, cache = Inspect.runOne context.State context.Runner context.Logic.Module expression.Text context.Cache
    context.Cache <- cache
    classify context expression node

let private compareChunk (context: Context) (startState: string) (firstNumber: int) (scans: Scan list) : ChunkResult =
    let numbered = scans |> List.mapi (fun index scan -> firstNumber + index, scan)
    let expression = comparisonExpression context.Logic.Name context.Logic.Setup startState firstNumber numbered
    match evaluate context expression with
    | Value(text, false) ->
        match parseComparison text with
        | Some result -> result
        | None -> ChunkRefused "The replay result could not be read."
    | Value(_, true) -> ChunkRefused "The replay result is larger than 16 KB."
    | Fault fault -> ChunkFault fault
    | Refused message -> ChunkRefused message

let private replayOnly (context: Context) (state: string) (scans: Scan list) : RunResult =
    let inputs = scans |> List.map (fun (scan: Scan) -> scan.Inputs)
    let expression = replayExpression context.Logic.Name state inputs
    evaluate context expression

let private locateFault (context: Context) (startState: string) (scans: Scan list) : Result<int * string, string> =
    let mutable low = 0
    let mutable high = scans.Length
    let mutable goodState = startState
    let mutable problem = None
    while problem.IsNone && high - low > 1 do
        let middle = (low + high) / 2
        let segment = scans |> List.skip low |> List.truncate (middle - low)
        match replayOnly context goodState segment with
        | Value(finalState, false) ->
            low <- middle
            goodState <- finalState
        | Value(_, true) -> problem <- Some "The carried state was larger than 16 KB."
        | Fault _ -> high <- middle
        | Refused message -> problem <- Some message
    match problem with
    | Some message -> Error message
    | None -> Ok(low, goodState)

let private differenceText (recording: Recording) (difference: Difference) : string =
    let scan = List.item (difference.Number - 1) recording.Scans
    let head = [
        $"Scan {difference.Number} at {scan.Time} differs."
        $"State before: {difference.StateBefore}"
        $"Inputs: {difference.Inputs}"
    ]
    match difference.Recorded with
    | Some recorded -> String.Join("\n", head @ [ $"then: {recorded}"; $"now: {difference.Now}" ])
    | None -> String.Join("\n", head @ [ $"the recorded program failed here; now it decides {difference.Now}" ])

let private conditionText (context: Context) (difference: Difference) (number: int) : string =
    let check =
        context.Logic.Setup.Checks
        |> List.tryItem (number - 1)
        |> Option.defaultValue { Kind = "condition"; Text = ""; Place = ""; Expression = "" }
    let source =
        if check.Text.StartsWith(check.Kind, StringComparison.Ordinal) then check.Text else $"{check.Kind} {check.Text}"
    let scan = List.item (difference.Number - 1) context.Recording.Scans
    String.Join(
        "\n",
        [
            $"Broken condition at {check.Place}: {source}"
            $"Scan {difference.Number} at {scan.Time}"
            $"State before: {difference.StateBefore}"
            $"Inputs: {difference.Inputs}"
            $"Result: {difference.Result}"
        ]
    )

let private faultText (fault: JsonNode) (number: int) (time: string) (state: string) (inputs: string) : string =
    let place = str fault["place"]
    let mark = place.LastIndexOf ' '
    let file = if mark < 0 then place else place.Substring(0, mark)
    let definition = if mark < 0 then "" else place.Substring(mark + 1)
    let line = fault["line"].GetValue<int>()
    let column = fault["column"].GetValue<int>()
    let where = if definition = "" then $"{file}:{line}:{column}" else $"{definition} at {file}:{line}:{column}"
    let code = str fault["code"]
    let expected = str fault["expected"]
    let found = str fault["found"]
    let hint = str fault["hint"]
    let detail = $"{code}: expected {expected}; found {found}. {hint}"
    String.Join(
        "\n",
        [ $"Scan {number} at {time} has a fault in {where}."; $"State before: {state}"; $"Inputs: {inputs}"; detail ]
    )

[<Literal>]
let private chunkSize = 250

[<Literal>]
let private outputChunkSize = 50

let rec private compareAfter
    (context: Context)
    (firstNumber: int)
    (startState: string)
    (scans: Scan list)
    : Result<Verdict, string> =
    match scans with
    | [] -> Ok(Same context.Recording.Scans.Length)
    | _ ->
        let chunk = List.truncate chunkSize scans
        let rest = List.skip chunk.Length scans
        match compareChunk context startState firstNumber chunk with
        | ChunkDone finalState -> compareAfter context (firstNumber + chunk.Length) finalState rest
        | ChunkDiff difference ->
            match difference.Condition with
            | Some number -> Ok(HasCondition(conditionText context difference number))
            | None -> Ok(Differs(differenceText context.Recording difference))
        | ChunkRefused message -> Error message
        | ChunkFault fault ->
            match locateFault context startState chunk with
            | Error message -> Error message
            | Ok(index, stateBefore) ->
                let number = firstNumber + index
                let scan = List.item index chunk
                let time = (List.item (number - 1) context.Recording.Scans).Time
                Ok(HasFault(faultText fault number time stateBefore scan.Inputs))

let private createContext state runner logic recording : Context = {
    State = state
    Runner = runner
    Logic = { logic with Setup = prepareSetup state logic }
    Recording = recording
    Cache = Build.empty
}

let private evaluateState
    (state: Inspect.State)
    (runner: Evaluate.Runner)
    (logicName: string)
    (recording: Recording)
    : Result<Verdict, string> =
    if not state.Diagnostics.IsEmpty then
        Error(moduleErrors state state.Diagnostics)
    else
        match findLogic state logicName with
        | Error problem -> Error problem
        | Ok logic ->
            let context = createContext state runner logic recording
            compareAfter context 1 recording.Start recording.Scans

let rec private outputsAfter
    (context: Context)
    (stateText: string)
    (scans: Scan list)
    (outputs: string list)
    : Result<string list, string> =
    match scans with
    | [] -> Ok outputs
    | _ ->
        let chunk = List.truncate outputChunkSize scans
        let rest = List.skip chunk.Length scans
        let expression =
            outputsExpression context.Logic.Name stateText (List.map (fun (scan: Scan) -> scan.Inputs) chunk)
        match evaluate context expression with
        | Value(text, false) ->
            match parseTuple text with
            | Some(finalState, listText) ->
                match parseList listText with
                | Some values when values.Length = chunk.Length ->
                    outputsAfter context finalState rest (outputs @ values)
                | _ -> Error "The replay result could not be read."
            | None -> Error "The replay result could not be read."
        | Value(_, true) -> Error "The new outputs are larger than 16 KB."
        | Fault fault ->
            let found = str fault["found"]
            Error $"The logic has a fault: {found}."
        | Refused message -> Error message

let private newOutputs state runner logicName recording : Result<string list, string> =
    match findLogic state logicName with
    | Error problem -> Error problem
    | Ok logic ->
        let context = createContext state runner logic recording
        outputsAfter context recording.Start recording.Scans []

let private point = { Offset = 0; Line = 1; Column = 1 }
let private nowhere = { Start = point; End = point }

let private recodingFinding
    (path: string)
    (identifier: string)
    (logic: string)
    (code: string)
    (found: string)
    (hint: string)
    : Verification.Finding =
    {
        Kind = Verification.Kind.Unit
        Diagnostic = {
            Id = identifier
            Code = code
            Path = path
            Range = nowhere
            Expected = "the recording decides as the logic does now"
            Found = found
            Hint = hint
            Related = []
        }
        Basis = "replayed recording"
        Dependencies = [ logic ]
        Seed = None
        Arguments = None
        Shrink = None
        Diff = None
        ExceptionReason = None
    }

let private identifierOf (file: KeptFile) = $"{file.Logic}/{file.Name}"

let private approveHint (project: string) (file: KeptFile) =
    $"Run dotelm approve --project {project} --test {identifierOf file} if this is right."

let private keptFinding project file verdict =
    match verdict with
    | Ok(Same count) ->
        recodingFinding
            file.Relative
            (identifierOf file)
            file.Logic
            "V001"
            $"The logic decides the same in all {count} scans."
            ""
    | Ok(Differs text) ->
        recodingFinding file.Relative (identifierOf file) file.Logic "V002" (text + "\n" + approveHint project file) ""
    | Ok(HasCondition text)
    | Ok(HasFault text) -> recodingFinding file.Relative (identifierOf file) file.Logic "V002" text "Correct the logic."
    | Error message -> recodingFinding file.Relative (identifierOf file) file.Logic "V002" message ""

let private evaluateKeptFile project state runner file =
    match parseRecording file.Relative file.Lines |> Result.bind checkValues with
    | Error message -> recodingFinding file.Relative (identifierOf file) file.Logic "V002" message ""
    | Ok recording -> keptFinding project file (evaluateState state runner file.Logic recording)

let private stateFor
    project
    catalog
    assemblies
    (held: Held.Held)
    (reply: DotElm.Compiler.Checking.Session.Reply)
    : Inspect.State =
    {
        Project = project
        Catalog = (fun () -> Ok catalog)
        Held = held
        Files = Project.sourcesReader project
        AllFiles = Project.checksReader project
        Assemblies = assemblies
        Library = Library.load assemblies
        Interfaces = reply.Interfaces
        BuildCache = Build.empty
        Diagnostics = reply.Diagnostics
        Answers = Editing.Answers(held.Snapshot, Project.package)
        Guarded = lazy Map.empty
        Checker = None
        Whole = None
    }

let private keptFiles (project: string) : Flow<Host, string, KeptFile list> = flow {
    let root = project.TrimEnd('/', '\\') + "/tests/recordings"
    let! exists = FileSystem.directoryExists root |> Flow.mapError string
    if not exists then
        return []
    else
        let! folders =
            FileSystem.getDirectories root "*" System.IO.SearchOption.TopDirectoryOnly |> Flow.mapError string
        let! found =
            List.ofArray folders
            |> Flow.traverse (fun folder -> flow {
                let logic = pathLeaf folder
                let! files =
                    FileSystem.getFiles folder "*.jsonl" System.IO.SearchOption.TopDirectoryOnly
                    |> Flow.mapError string
                return!
                    List.ofArray files
                    |> Flow.traverse (fun file -> flow {
                        let! lines = FileSystem.readAllLines file |> Flow.mapError string
                        let linesList = List.ofArray lines
                        let name = pathLeaf file
                        let content =
                            SHA256.HashData(Encoding.UTF8.GetBytes(String.concat "\n" linesList))
                            |> Convert.ToHexString
                        return {
                            Path = file
                            Relative = $"tests/recordings/{logic}/{name}"
                            Logic = logic
                            Name = withoutExtension name
                            Lines = linesList
                            Content = content
                        }
                    })
            })
        return found |> List.concat |> List.sortBy (fun file -> file.Relative)
}

let private logicKey (graph: Core.Functions.Graph) (modules: Map<ModuleId, Core.Module>) (logicName: string) =
    match logicName.LastIndexOf '.' with
    | mark when mark > 0 && mark < logicName.Length - 1 ->
        let moduleName = logicName.Substring(0, mark)
        let functionName = logicName.Substring(mark + 1)
        let parts = moduleName.Split '.' |> List.ofArray
        match modules |> Map.tryFindKey (fun id _ -> id.Package = Project.package && id.Name = parts) with
        | Some id ->
            let name = { Module = id; Name = functionName }
            let code = if graph.Definitions.ContainsKey name then (graph.Fingerprint [ name ]).ToString("x32") else ""
            let owner = modules[id]
            let conditions =
                owner.Conditions
                |> List.filter (fun condition -> condition.Function.Name = functionName)
                |> List.map (fun condition -> $"{condition.Kind}:{condition.Text}")
                |> String.concat "\n"
            let stateType =
                owner.Definitions
                |> List.collect snd
                |> List.tryFind (fun definition -> definition.Name.Name = functionName)
                |> Option.bind (fun definition -> Arrows.split definition.Body.Type |> fst |> List.tryItem 1)
            let invariants =
                match stateType with
                | None -> ""
                | Some target ->
                    modules
                    |> Map.toSeq
                    |> Seq.filter (fun (moduleId, _) -> moduleId.Package = Project.package)
                    |> Seq.collect (fun (_, module') -> module'.Invariants)
                    |> Seq.filter (fun invariant -> invariant.Target = target)
                    |> Seq.map (fun invariant -> invariant.Text)
                    |> String.concat "\n"
            $"{code}\n{conditions}\n{invariants}"
        | None -> ""
    | _ -> ""

/// Repeats recordings under `tests/recordings` and keeps answers by logic fingerprint, so watch does not repeat
/// them when nothing they call changed.
type KeptChecker(project: string, catalog: Bootstrap.Catalog, assemblies: Reflection.Assembly list) =
    let mutable cache: Map<string, string * string * Verification.Finding list> = Map.empty
    member _.Check
        (held: Held.Held)
        (reply: DotElm.Compiler.Checking.Session.Reply)
        (modules: unit -> Map<ModuleId, Core.Module>)
        : Verification.Finding list =
        match Host.run (keptFiles project) with
        | Error message -> [
            recodingFinding "tests/recordings" "recordings" "" "V002" $"The recordings could not be read: {message}" ""
          ]
        | Ok files when files.IsEmpty -> []
        | Ok files ->
            let modules = modules ()
            let definitions =
                modules
                |> Map.toSeq
                |> Seq.collect (fun (_, owner) -> Core.Definitions.ofModule owner)
                |> Seq.map (fun definition -> definition.Name, definition)
                |> Map.ofSeq
            let graph = Core.Functions.Graph definitions
            let pending =
                files
                |> List.filter (fun file ->
                    let key = logicKey graph modules file.Logic
                    match Map.tryFind file.Relative cache with
                    | Some(cachedKey, content, _) when cachedKey = key && content = file.Content -> false
                    | _ -> true)
            if not pending.IsEmpty then
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
                let state = stateFor project catalog assemblies held reply
                for file in pending do
                    let key = logicKey graph modules file.Logic
                    let findings = [ evaluateKeptFile project state runner file ]
                    cache <- cache.Add(file.Relative, (key, file.Content, findings))
            files
            |> List.choose (fun file ->
                Map.tryFind file.Relative cache |> Option.map (fun (_, _, findings) -> findings))
            |> List.concat

let private stateFromProject project catalog assemblies : Result<Inspect.State, string> =
    match Inspect.start project assemblies (fun () -> Ok catalog) with
    | Error problems -> Error(Diagnostics.text problems)
    | Ok initial ->
        match Inspect.scan initial with
        | Error problem -> Error problem
        | Ok state when not state.Diagnostics.IsEmpty -> Error(moduleErrors state state.Diagnostics)
        | Ok state -> Ok state

let private scanJson (scan: Scan) =
    let node = JsonObject()
    node["time"] <- JsonValue.Create(scan.Time: string)
    node["inputs"] <- JsonValue.Create(scan.Inputs: string)
    match scan.Outputs with
    | Some outputs -> node["outputs"] <- JsonValue.Create(outputs: string)
    | None -> ()
    node.ToJsonString()

let private encodeRecording (firstLine: string) (recording: Recording) =
    String.Join("\n", firstLine :: [ for scan in recording.Scans -> scanJson scan ]) + "\n"

let private approveDifference project state runner file recording =
    match newOutputs state runner file.Logic recording with
    | Error message -> Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
    | Ok outputs ->
        let updated = {
            recording with
                Scans = List.map2 (fun scan output -> { scan with Outputs = Some output }) recording.Scans outputs
        }
        match evaluateState state runner file.Logic updated with
        | Ok(Same _) ->
            let firstLine = file.Lines.Head
            let text = encodeRecording firstLine updated
            let written = flow { do! Files.writeAtomic file.Path (Encoding.UTF8.GetBytes text) }
            match Host.run written with
            | Ok() -> Ok(Some file.Relative)
            | Error problem ->
                Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" (string problem) "")
        | Ok(Differs message)
        | Ok(HasCondition message)
        | Ok(HasFault message) -> Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
        | Error message -> Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "")

let private approveFile project state runner file =
    match parseRecording file.Relative file.Lines |> Result.bind checkValues with
    | Error message -> Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
    | Ok recording ->
        match evaluateState state runner file.Logic recording with
        | Ok(Same _) -> Ok None
        | Ok(Differs _) -> approveDifference project state runner file recording
        | Ok(HasCondition message)
        | Ok(HasFault message) ->
            Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "Correct the logic.")
        | Error message -> Error(recodingFinding file.Relative (identifierOf file) file.Logic "V002" message "")

let private selectedRecording selection file =
    match selection with
    | None -> true
    | Some selected ->
        selected = identifierOf file || selected = file.Relative || selected = file.Relative.Replace(".jsonl", "")

/// Whether `dotelm approve --test NAME` names a kept recording rather than an Elm test.
let matchesKept (project: string) (selection: string) : bool =
    match Host.run (keptFiles project) with
    | Ok files -> files |> List.exists (selectedRecording (Some selection))
    | Error _ -> false

/// Writes the new outputs of kept recordings whose decisions changed, but only when the whole recording then passes.
let approve
    (project: string)
    (catalog: Bootstrap.Catalog)
    (assemblies: Reflection.Assembly list)
    (selection: string option)
    : Result<string list * Verification.Finding list, string> =
    match Host.run (keptFiles project) with
    | Error message -> Error message
    | Ok files ->
        let chosen = files |> List.filter (selectedRecording selection)
        if chosen.IsEmpty then
            Ok([], [])
        else
            match stateFromProject project catalog assemblies with
            | Error message -> Error message
            | Ok state ->
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
                let written = ResizeArray<string>()
                let failures = ResizeArray<Verification.Finding>()
                for file in chosen do
                    match approveFile project state runner file with
                    | Ok(Some relative) -> written.Add relative
                    | Ok None -> ()
                    | Error finding -> failures.Add finding
                Ok(List.ofSeq written, List.ofSeq failures)

let private usage = "Usage: dotelm replay FILE --project DIR --logic Module.name"

let private arguments (given: string list) : Result<string * string * string, string> =
    let rec read file project logic remaining =
        match remaining with
        | [] -> file, project, logic
        | "--project" :: value :: rest -> read file (Some value) logic rest
        | "--logic" :: value :: rest -> read file project (Some value) rest
        | value :: rest when not (value.StartsWith("-", StringComparison.Ordinal)) && Option.isNone file ->
            read (Some value) project logic rest
        | _ -> file, project, None
    let file, project, logic = read None None None given
    match file, project, logic with
    | Some file, Some project, Some logic -> Ok(file, project, logic)
    | _ -> Error usage

let private execute file project logicName : Result<Verdict, string> =
    match Host.run (readLines file) with
    | Error message -> Error message
    | Ok lines ->
        match parseRecording file lines |> Result.bind checkValues with
        | Error message -> Error message
        | Ok recording ->
            match Host.run (prepareProject project) with
            | Error message -> Error message
            | Ok(catalog, assemblies) ->
                match stateFromProject project catalog assemblies with
                | Error message -> Error message
                | Ok state ->
                    use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
                    evaluateState state runner logicName recording

let run (console: IConsole) (given: string list) : int =
    match arguments given with
    | Error message ->
        console.WriteErrorLine message
        2
    | Ok(file, project, logicName) ->
        match execute file project logicName with
        | Error message ->
            console.WriteErrorLine message
            2
        | Ok(Same count) ->
            console.WriteLine $"The logic decides the same in all {count} scans."
            0
        | Ok(Differs message)
        | Ok(HasCondition message)
        | Ok(HasFault message) ->
            console.WriteLine message
            1
