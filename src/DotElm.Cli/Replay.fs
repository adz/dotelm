/// `dotelm replay`: runs a control program's logic over a recording, as the logic is now.
module DotElm.Cli.Replay

open System
open System.Reflection
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking

type private Scan = { Time: string; Inputs: string; Outputs: string option }

type private Recording = { Start: string; Scans: Scan list }

type private Logic = { Module: ModuleId; Name: string; FullName: string }

type private Difference = { Number: int; StateBefore: string; Inputs: string; Recorded: string option; Now: string }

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
    | HasFault of string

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
            | Some _ -> Ok { Module = id; Name = functionName; FullName = logicName }
    | _ -> Error "Give the logic as Module.name, such as Tank.scan."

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

let private recordLines
    (lines: ResizeArray<string>)
    (values: ResizeArray<int * string>)
    (logicName: string)
    (firstNumber: int)
    =
    let add text value = addLine lines values text value |> ignore
    add "    dotelmReplayGo dotelmReplayNumber dotelmReplayState dotelmReplayRemaining =" None
    add "        case dotelmReplayRemaining of" None
    add "            [] ->" None
    add "                ( dotelmReplayState, Nothing )" None
    add "            ( dotelmReplayInputsValue, dotelmReplayRecorded ) :: dotelmReplayRest ->" None
    add "                let" None
    add "                    ( dotelmReplayNext, dotelmReplayNow ) =" None
    add $"                        {logicName} dotelmReplayInputsValue dotelmReplayState" None
    add "                in" None
    add "                case dotelmReplayRecorded of" None
    add "                    Just dotelmReplayExpected ->" None
    add "                        if dotelmReplayNow == dotelmReplayExpected then" None
    add "                            dotelmReplayGo (dotelmReplayNumber + 1) dotelmReplayNext dotelmReplayRest" None
    add "                        else" None
    add
        ("                            ( dotelmReplayState, Just { number = dotelmReplayNumber"
         + ", state = dotelmReplayState, inputs = dotelmReplayInputsValue"
         + ", recorded = Just dotelmReplayExpected, now = dotelmReplayNow } )")
        None
    add "                    Nothing ->" None
    add
        ("                        ( dotelmReplayState, Just { number = dotelmReplayNumber"
         + ", state = dotelmReplayState, inputs = dotelmReplayInputsValue"
         + ", recorded = Nothing, now = dotelmReplayNow } )")
        None
    add "in" None
    add $"dotelmReplayGo {firstNumber} dotelmReplayStart dotelmReplayScans" None

let private comparisonExpression
    (logicName: string)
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
    recordLines lines values logicName firstNumber
    { Text = String.Join("\n", lines); ValueLines = Map.ofSeq values }

let private replayExpression (logicName: string) (state: string) (inputs: string list) : Expression =
    let lines = ResizeArray<string>()
    let values = ResizeArray<int * string>()
    let add text value = addLine lines values text value |> ignore
    add "let" None
    add "    dotelmReplayStart =" None
    add $"        {state}" (Some state)
    add "    dotelmReplayInputs =" None
    let mutable index = 0
    for input in inputs do
        let prefix = if index = 0 then "[ " else ", "
        add $"        {prefix}{input}" (Some input)
        index <- index + 1
    add "        ]" None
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

let private parseDifference (text: string) : Difference option =
    match parseRecord text with
    | None -> None
    | Some fields ->
        match
            Map.tryFind "number" fields,
            Map.tryFind "state" fields,
            Map.tryFind "inputs" fields,
            Map.tryFind "recorded" fields,
            Map.tryFind "now" fields
        with
        | Some numberText, Some stateBefore, Some inputs, Some recordedText, Some now ->
            match Int32.TryParse numberText with
            | true, number ->
                match parseMaybe recordedText with
                | Some recorded ->
                    Some { Number = number; StateBefore = stateBefore; Inputs = inputs; Recorded = recorded; Now = now }
                | None -> None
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

let private unknownName (found: string) : string option =
    let start = found.IndexOf '\''
    let finish = found.LastIndexOf '\''
    if found.StartsWith("unknown value", StringComparison.Ordinal) && start >= 0 && finish > start then
        Some(found.Substring(start + 1, finish - start - 1))
    else
        None

let private diagnose (context: Context) (expression: Expression) (errors: JsonArray) : string =
    let first = errors[0]
    let lineNode = first["line"]
    let value = if isNull lineNode then None else Map.tryFind (lineNode.GetValue<int>()) expression.ValueLines
    let unreadable =
        match unknownName (str first["found"]) with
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
    let expression = comparisonExpression context.Logic.Name startState firstNumber numbered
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

let private scanTime (recording: Recording) (number: int) = (List.item (number - 1) recording.Scans).Time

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
        | ChunkDiff difference -> Ok(Differs(differenceText context.Recording difference))
        | ChunkRefused message -> Error message
        | ChunkFault fault ->
            match locateFault context startState chunk with
            | Error message -> Error message
            | Ok(index, stateBefore) ->
                let number = firstNumber + index
                let scan = List.item index chunk
                Ok(HasFault(faultText fault number (scanTime context.Recording number) stateBefore scan.Inputs))

let private replayInProject project catalog assemblies logicName recording : Result<Verdict, string> =
    match Inspect.start project assemblies (fun () -> Ok catalog) with
    | Error problems -> Error(Diagnostics.text problems)
    | Ok initial ->
        match Inspect.scan initial with
        | Error problem -> Error problem
        | Ok state ->
            match findLogic state logicName with
            | Error problem -> Error problem
            | Ok logic ->
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L)
                let context = {
                    State = state
                    Runner = runner
                    Logic = logic
                    Recording = recording
                    Cache = Build.empty
                }
                compareAfter context 1 recording.Start recording.Scans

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
            | Ok(catalog, assemblies) -> replayInProject project catalog assemblies logicName recording

let run (given: string list) : int =
    try
        match arguments given with
        | Error message ->
            eprintfn "%s" message
            2
        | Ok(file, project, logicName) ->
            match execute file project logicName with
            | Error message ->
                eprintfn "%s" message
                2
            | Ok(Same count) ->
                printfn "The logic decides the same in all %d scans." count
                0
            | Ok(Differs message)
            | Ok(HasFault message) ->
                printfn "%s" message
                1
    with error ->
        eprintfn "Replay could not finish: %s." error.Message
        2
