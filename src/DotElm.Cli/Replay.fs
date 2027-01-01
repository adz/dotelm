/// `dotelm replay`: runs a control program's logic over a recording, with every condition watched.
module DotElm.Cli.Replay

open System
open System.Reflection
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.Console
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.RecordingFile
open DotElm.Cli.Sources
open DotElm.Programs

type Verdict =
    | Same of int
    | Differs of string
    | HasCondition of string
    | HasFault of string

type private Logic = { Module: ModuleId; Name: string; FullName: string }

type private Difference = { Number: int; StateBefore: string; Inputs: string; Recorded: string option; Now: string }

type private RunResult =
    | Value of string * bool
    | Fault of JsonNode
    | Refused of string

type private ChunkResult =
    | ChunkDone of string
    | ChunkDiff of Difference
    | ChunkFault of JsonNode
    | ChunkRefused of string

type private Context = { State: Inspect.State; Runner: Evaluate.Runner; Logic: Logic; Recording: Recording }

let private dotted (parts: string list) = String.Join(".", parts)

let private textOf (node: JsonNode) (name: string) =
    if isNull node || isNull node[name] then "" else node[name].GetValue<string>()

let private encodePath (path: string) = path.Replace(" ", "%20")

let private declarations (state: Inspect.State) (source: SourceFile) : Result<JsonNode list, string> =
    let wish = $"editor declared {encodePath source.Path}"
    match Host.run (Native.said state.Project state.Library Project.Part.Program [] wish) with
    | Error problem -> Error problem
    | Ok answer ->
        try
            match JsonNode.Parse answer with
            | :? JsonArray as items ->
                Ok [
                    for item in items do
                        if not (isNull item) then yield item
                ]
            | _ -> Ok []
        with :? JsonException ->
            Error "The compiler's declaration answer could not be read."

let private aliasBodies (declarations: JsonNode list) : Map<string, string> =
    declarations
    |> List.choose (fun declaration ->
        let item = declaration["item"]
        if isNull item then
            None
        elif textOf item "kind" = "type" then
            let written = textOf declaration "type"
            match written.IndexOf(" = ", StringComparison.Ordinal) with
            | mark when mark >= 0 -> Some(textOf item "name", written.Substring(mark + 3))
            | _ -> None
        else
            None)
    |> Map.ofList

let private splitArrows (text: string) : string list =
    let parts = ResizeArray<string>()
    let mutable depth = 0
    let mutable start = 0
    let mutable index = 0
    while index < text.Length do
        match text[index] with
        | '('
        | '['
        | '{' ->
            depth <- depth + 1
            index <- index + 1
        | ')'
        | ']'
        | '}' ->
            depth <- depth - 1
            index <- index + 1
        | '-' when index + 1 < text.Length && text[index + 1] = '>' && depth = 0 ->
            parts.Add(text.Substring(start, index - start))
            start <- index + 2
            index <- index + 2
        | _ -> index <- index + 1
    parts.Add(text.Substring start)
    List.ofSeq parts

let rec private isRecord (aliases: Map<string, string>) (seen: Set<string>) (typeText: string) : bool =
    let trimmed = typeText.Trim()
    if trimmed.StartsWith("{", StringComparison.Ordinal) then
        true
    else
        let token = trimmed.Split([| ' '; '('; ')'; ',' |], StringSplitOptions.RemoveEmptyEntries) |> Array.tryHead
        match token with
        | None -> false
        | Some word ->
            let mark = word.LastIndexOf '.'
            let name = if mark >= 0 then word.Substring(mark + 1) else word
            if Set.contains name seen then
                false
            else
                match Map.tryFind name aliases with
                | Some body -> isRecord aliases (Set.add name seen) body
                | None -> false

let private refusal (declarations: JsonNode list) (functionDeclaration: JsonNode) (logicName: string) =
    let written = textOf functionDeclaration "type"
    let firstLine = written.Split('\n')[0]
    match firstLine.IndexOf(" : ", StringComparison.Ordinal) with
    | mark when mark >= 0 ->
        let kind = firstLine.Substring(mark + 3)
        match splitArrows kind with
        | first :: _ :: _ :: _ :: _ when isRecord (aliasBodies declarations) Set.empty first ->
            Some(
                $"The logic '{logicName}' takes settings as a separate record argument; "
                + "put them inside inputs as inputs.settings and keep inputs -> state -> ( state, outputs )."
            )
        | _ -> None
    | _ -> None

let private moduleOf (state: Inspect.State) (name: string) : ModuleId option =
    let parts = name.Split '.' |> List.ofArray
    state.Sources
    |> List.tryFind (fun source -> source.Id.Package = Project.package && source.Id.Name = parts)
    |> Option.map _.Id

let private findLogic (state: Inspect.State) (logicName: string) : Result<Logic, string> =
    match logicName.LastIndexOf '.' with
    | mark when mark > 0 && mark < logicName.Length - 1 ->
        let moduleName = logicName.Substring(0, mark)
        let functionName = logicName.Substring(mark + 1)
        match moduleOf state moduleName with
        | None -> Error $"There is no module '{moduleName}' in the project."
        | Some id ->
            let source = state.Sources |> List.find (fun item -> item.Id = id)
            match declarations state source with
            | Error problem -> Error problem
            | Ok items ->
                let found =
                    items
                    |> List.tryFind (fun declaration ->
                        let item = declaration["item"]
                        not (isNull item)
                        && (textOf item "kind" = "function" || textOf item "kind" = "value")
                        && textOf item "name" = functionName)
                match found with
                | None -> Error $"There is no logic '{logicName}' in the module '{moduleName}'."
                | Some functionDeclaration ->
                    match refusal items functionDeclaration logicName with
                    | Some message -> Error message
                    | None -> Ok { Module = id; Name = functionName; FullName = logicName }
    | _ -> Error "Give the logic as Module.name, such as Tank.scan."

let private moduleErrors (state: Inspect.State) (diagnostics: Diagnostic list) =
    let names = state.Sources |> List.map (fun source -> source.Path, String.Join(".", source.Id.Name)) |> Map.ofList
    diagnostics
    |> List.groupBy _.Path
    |> List.map (fun (path, items) ->
        let name = Map.tryFind path names |> Option.defaultValue path
        $"The module {name} has errors:\n" + Diagnostics.text items)
    |> String.concat "\n"

let private assemblyOf (folder: string) : Flow<Host, string, Reflection.Assembly option> = flow {
    let! built = ForeignPurity.assembly folder
    match built with
    | None -> return None
    | Some path ->
        let found = Reflection.Assembly.LoadFrom path
        let builtIns = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode
        let wanted = not (List.contains found builtIns) && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false)
        return if wanted then Some found else None
}

let private prepareProject (project: string) : Flow<Host, string, Native.Own * Reflection.Assembly list> = flow {
    let! settings = Settings.read project
    let! listed = Catalogs.listed project settings.Libraries
    let! isLibrary = Catalogs.isLibrary project
    let! assemblies = settings.Libraries |> Flow.traverse assemblyOf
    let builtIns = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode
    let code = List.choose id assemblies
    let library: Native.Own = {
        RepeatedImports = settings.RepeatedImports
        Unwritten = Settings.Unwritten.NotAsked
        Folders = settings.Libraries
        Code = code
        Listed = listed
        IsLibrary = isLibrary
    }
    return library, builtIns @ code
}

let private comparisonExpression (logicName: string) (start: string) (firstNumber: int) (scans: (int * Scan) list) =
    let items =
        scans
        |> List.map (fun (number, scan) ->
            let prefix = if number = firstNumber then "        [ " else "        , "
            let recorded =
                match scan.Outputs with
                | Some outputs -> $"Just {outputs}"
                | None -> "Nothing"
            $"{prefix}( {scan.Inputs}\n          , {recorded}\n          )")
        |> String.concat "\n"
    let recordTail (indent: string) (condition: string) = [
        $"{indent}( dotelmReplayState, Just {{ number = dotelmReplayNumber"
        + ", state = dotelmReplayState, inputs = dotelmReplayInputsValue"
        + $", recorded = {condition}, now = dotelmReplayNow }} )"
    ]
    String.Join(
        "\n",
        [
            "let"
            "    dotelmReplayStart ="
            $"        {start}"
            "    dotelmReplayScans ="
            items
            "        ]"
            "    dotelmReplayGo dotelmReplayNumber dotelmReplayState dotelmReplayRemaining ="
            "        case dotelmReplayRemaining of"
            "            [] ->"
            "                ( dotelmReplayState, Nothing )"
            "            ( dotelmReplayInputsValue, dotelmReplayRecorded ) :: dotelmReplayRest ->"
            "                let"
            "                    ( dotelmReplayNext, dotelmReplayNow ) ="
            $"                        {logicName} dotelmReplayInputsValue dotelmReplayState"
            "                in"
            "                case dotelmReplayRecorded of"
            "                    Just dotelmReplayExpected ->"
            "                        if dotelmReplayNow == dotelmReplayExpected then"
            "                            dotelmReplayGo (dotelmReplayNumber + 1) dotelmReplayNext dotelmReplayRest"
            "                        else"
            yield! recordTail "                            " "Just dotelmReplayExpected"
            "                    Nothing ->"
            yield! recordTail "                        " "Nothing"
            "in"
            $"dotelmReplayGo {firstNumber} dotelmReplayStart dotelmReplayScans"
        ]
    )

let private loopExpression (logicName: string) (state: string) (inputs: string list) (collectOutputs: bool) =
    let inputList =
        inputs
        |> List.mapi (fun index input -> (if index = 0 then "        [ " else "        , ") + input)
        |> fun lines -> String.concat "\n" (lines @ [ "        ]" ])
    let call stateName = "                        " + logicName + " dotelmReplayInputValue " + stateName
    if collectOutputs then
        String.Join(
            "\n",
            [
                "let"
                "    dotelmReplayStart ="
                $"        {state}"
                "    dotelmReplayInputs ="
                inputList
                "    dotelmReplayGo dotelmReplayState dotelmReplayRemaining dotelmReplayCollected ="
                "        case dotelmReplayRemaining of"
                "            [] ->"
                "                ( dotelmReplayState, List.reverse dotelmReplayCollected )"
                "            dotelmReplayInputValue :: dotelmReplayRest ->"
                "                let"
                "                    ( dotelmReplayNext, dotelmReplayOutput ) ="
                call "dotelmReplayState"
                "                in"
                "                dotelmReplayGo dotelmReplayNext dotelmReplayRest "
                + "(dotelmReplayOutput :: dotelmReplayCollected)"
                "in"
                "dotelmReplayGo dotelmReplayStart dotelmReplayInputs []"
            ]
        )
    else
        String.Join(
            "\n",
            [
                "let"
                "    dotelmReplayStart ="
                $"        {state}"
                "    dotelmReplayInputs ="
                inputList
                "    dotelmReplayGo dotelmReplayState dotelmReplayRemaining ="
                "        case dotelmReplayRemaining of"
                "            [] ->"
                "                dotelmReplayState"
                "            dotelmReplayInputValue :: dotelmReplayRest ->"
                "                let"
                "                    ( dotelmReplayNext, _ ) ="
                call "dotelmReplayState"
                "                in"
                "                dotelmReplayGo dotelmReplayNext dotelmReplayRest"
                "in"
                "dotelmReplayGo dotelmReplayStart dotelmReplayInputs"
            ]
        )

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

let private parseDifference (text: string) : Difference option =
    match parseRecord text with
    | None -> None
    | Some fields ->
        let field name = Map.tryFind name fields
        match field "number", field "state", field "inputs", field "recorded", field "now" with
        | Some numberText, Some stateBefore, Some inputs, Some recordedText, Some now ->
            match Int32.TryParse numberText, parseMaybe recordedText with
            | (true, number), Some recorded ->
                Some { Number = number; StateBefore = stateBefore; Inputs = inputs; Recorded = recorded; Now = now }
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

let private str (node: JsonNode) = if isNull node then null else node.GetValue<string>()

let private diagnose (context: Context) (errors: JsonArray) : string =
    let first = errors[0]
    let found = str first["found"]
    let start = found.IndexOf '\''
    let finish = found.LastIndexOf '\''
    let unknown =
        if found.StartsWith("unknown value", StringComparison.Ordinal) && start >= 0 && finish > start then
            Some(found.Substring(start + 1, finish - start - 1))
        else
            None
    match unknown with
    | Some value -> $"The recording contains a value that is not an Elm literal here: {value.Trim()}."
    | None -> $"The logic '{context.Logic.FullName}' does not have the type inputs -> state -> ( state, outputs )."

let private classify (context: Context) (node: JsonNode) : RunResult =
    if not (isNull node["value"]) then
        let value = str node["value"]
        let truncated = not (isNull node["truncated"]) && node["truncated"].GetValue<bool>()
        Value(value, truncated)
    elif not (isNull node["fault"]) then
        Fault node["fault"]
    elif not (isNull node["errors"]) then
        let errors = node["errors"] :?> JsonArray
        let first = errors[0]
        if not (isNull first["place"]) then Fault first else Refused(diagnose context errors)
    else
        Refused(str node["error"])

let private evaluate (context: Context) (expression: string) : RunResult =
    let moduleName = dotted context.Logic.Module.Name
    match
        context.Runner.Evaluate(
            context.State.Project,
            context.State.Library,
            context.State.Sources,
            moduleName,
            expression,
            Verification.defaults.Limits,
            false
        )
    with
    | Error message -> Refused message
    | Ok answer ->
        try
            classify context (JsonNode.Parse answer)
        with :? JsonException ->
            Refused "The replay result could not be read."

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
    evaluate context (loopExpression context.Logic.Name state inputs false)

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

let private splitPlace (place: string) =
    match place.LastIndexOf ' ' with
    | mark when mark >= 0 -> place.Substring(0, mark), place.Substring(mark + 1)
    | _ -> place, ""

let private conditionFaultText (fault: JsonNode) (number: int) (time: string) (state: string) (inputs: string) =
    let file, definition = splitPlace (str fault["place"])
    let line = fault["line"].GetValue<int>()
    let column = fault["column"].GetValue<int>()
    let found = str fault["found"]
    let lines = found.Split('\n')
    let head = lines[0]
    let label =
        match head.IndexOf(": ", StringComparison.Ordinal) with
        | mark when mark > 0 -> head.Substring(0, mark) + " " + head.Substring(mark + 2)
        | _ -> head
    let result =
        lines
        |> Array.tryPick (fun line ->
            if line.StartsWith("result: ", StringComparison.Ordinal) then Some(line.Substring(8)) else None)
        |> Option.map (fun value -> [ $"Result: {value}" ])
        |> Option.defaultValue []
    let where = if definition = "" then $"{file}:{line}:{column}" else $"{file}:{line}:{column} in {definition}"
    String.Join(
        "\n",
        [
            $"Broken condition at {where}: {label}"
            $"Scan {number} at {time}"
            $"State before: {state}"
            $"Inputs: {inputs}"
        ]
        @ result
    )

let private faultText (fault: JsonNode) (number: int) (time: string) (state: string) (inputs: string) : string =
    if str fault["code"] = "F010" then
        conditionFaultText fault number time state inputs
    else
        let file, definition = splitPlace (str fault["place"])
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
            [
                $"Scan {number} at {time} has a fault in {where}."
                $"State before: {state}"
                $"Inputs: {inputs}"
                detail
            ]
        )

[<Literal>]
let private chunkSize = 1000

[<Literal>]
let private outputChunkSize = 50

let rec private compareAfter (context: Context) (firstNumber: int) (startState: string) (scans: Scan list) =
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
                let time = (List.item (number - 1) context.Recording.Scans).Time
                let text = faultText fault number time stateBefore scan.Inputs
                if str fault["code"] = "F010" then Ok(HasCondition text) else Ok(HasFault text)

let private createContext state runner logic recording = {
    State = state
    Runner = runner
    Logic = logic
    Recording = recording
}

let evaluateState
    (state: Inspect.State)
    (runner: Evaluate.Runner)
    (logicName: string)
    (recording: Recording)
    : Result<Verdict, string> =
    match findLogic state logicName with
    | Error problem -> Error problem
    | Ok logic ->
        let context = createContext state runner logic recording
        compareAfter context 1 recording.Start recording.Scans

let rec private outputsAfter (context: Context) (stateText: string) (scans: Scan list) (outputs: string list) =
    match scans with
    | [] -> Ok outputs
    | _ ->
        let chunk = List.truncate outputChunkSize scans
        let rest = List.skip chunk.Length scans
        let expression =
            loopExpression context.Logic.Name stateText (List.map (fun (scan: Scan) -> scan.Inputs) chunk) true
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

let newOutputs state runner logicName recording : Result<string list, string> =
    match findLogic state logicName with
    | Error problem -> Error problem
    | Ok logic ->
        let context = createContext state runner logic recording
        outputsAfter context recording.Start recording.Scans []

let stateFor
    (project: string)
    (library: Native.Own)
    (assemblies: Reflection.Assembly list)
    (sources: SourceFile list)
    (surroundings: Surroundings)
    : Inspect.State =
    {
        Project = project
        Library = library
        ToCheck = library
        Assemblies = assemblies
        Sources = sources
        Surroundings = surroundings
    }

let stateFromProject
    project
    (library: Native.Own)
    (assemblies: Reflection.Assembly list)
    (surroundings: Surroundings)
    : Result<Inspect.State, string> =
    match Host.run (Project.sources project) with
    | Error problem -> Error(string problem)
    | Ok sources ->
        let state = stateFor project library assemblies sources surroundings
        match Host.run (Native.errors project library Project.Part.Program) with
        | Error message -> Error message
        | Ok problems when not problems.IsEmpty -> Error(moduleErrors state problems)
        | Ok _ -> Ok state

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

let private execute file project logicName surroundings : Result<Verdict, string> =
    match Host.run (RecordingFile.readFile file) with
    | Error message -> Error message
    | Ok recording ->
        match Host.run (prepareProject project) with
        | Error message -> Error message
        | Ok(library, assemblies) ->
            match stateFromProject project library assemblies surroundings with
            | Error message -> Error message
            | Ok state ->
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
                evaluateState state runner logicName recording

let run (console: IConsole) (surroundings: Surroundings) (given: string list) : int =
    match arguments given with
    | Error message ->
        console.WriteErrorLine message
        2
    | Ok(file, project, logicName) ->
        match execute file project logicName surroundings with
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
