/// Runs compiled Elm in a process of its own, with limits. The same binary serves one request per line, and the rest
/// of the tool asks it through `Runner`. A fresh load context per request keeps nothing of one run for the next.
module DotElm.Cli.Evaluate

open System
open System.IO
open System.Reflection
open System.Runtime.Loader
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Cli.Host
open DotElm.Cli.Sources
open DotElm.Programs

let private encoding = Json.serializer

let private text (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private truth (value: bool) : JsonNode = JsonValue.Create value
let private arrayOf (items: JsonNode seq) : JsonNode = JsonArray(Array.ofSeq items)

let private objectOf (fields: (string * JsonNode) list) : JsonNode =
    let node = JsonObject()
    for name, value in fields do
        node.Add(name, value)
    node

let private write (output: StreamWriter) (fields: (string * JsonNode) list) =
    output.WriteLine((objectOf fields).ToJsonString encoding)
    output.Flush()

let private readAssemblies folder : Flow<Host, FileSystemError, Map<string, byte array>> = flow {
    let! paths = FileSystem.getFiles folder "*.dll" SearchOption.TopDirectoryOnly
    let! found =
        List.ofSeq paths
        |> Flow.traverse (fun path ->
            FileSystem.readAllBytes path |> Flow.map (fun bytes -> Path.GetFileNameWithoutExtension path, bytes))
    return Map.ofList found
}

type private LoadContext(files: Map<string, byte array>) =
    inherit AssemblyLoadContext("ElmEvaluation", true)

    override this.Load(name: AssemblyName) : Assembly =
        match Map.tryFind name.Name files with
        | Some bytes -> this.LoadFromStream(new MemoryStream(bytes, false))
        | None -> null

let private faultNode (fault: ElmFault) : JsonNode =
    let struct (line, column) = fault.Start
    let node = JsonObject()
    node["code"] <- text fault.Code
    node["place"] <- text fault.Place
    node["line"] <- number line
    node["column"] <- number column
    node["expected"] <- text fault.Expected
    node["found"] <- text fault.Found
    node["fix"] <- text fault.Fix
    node

/// The value a request asks for: the Image's main value, or a named value in a module.
let private valueOf (assembly: Assembly) (image: ElmImage) (moduleName: string option) (valueName: string option) =
    match moduleName, valueName with
    | Some moduleName', Some valueName' ->
        let home = assembly.GetType(moduleName', true)
        let flags = BindingFlags.Public ||| BindingFlags.Static
        let property = home.GetProperty(valueName', flags)
        if not (isNull property) then
            property.GetValue null
        else
            let method' = home.GetMethod(valueName', flags)
            if isNull method' then
                failwith $"The value {moduleName'}.{valueName'} was not found."
            elif method'.IsGenericMethodDefinition then
                // Nothing decides these types. One that could be any number is an `Int`, and of the others there is
                // no value in the result, as in `Nothing`.
                let types = method'.GetGenericArguments() |> Array.map (fun _ -> typeof<int64>)
                method'.MakeGenericMethod(types).Invoke(null, [||])
            else
                method'.Invoke(null, [||])
    | _ -> image.Main

let private answerValue (value: obj) (limit: int) : (string * JsonNode) list =
    let whole = Display.Of value
    let cut = whole.Length > limit
    let shown = if cut then whole.Substring(0, limit) + "…" else whole
    [ "value", text shown; "truncated", truth cut; "bytes", number whole.Length ]

/// One request is one JSON line: `{ "dir": "...", "entry": "...", "limit": n }`, with `module` and `value` naming
/// the value to read when it is not the Image's main value. The folder holds one `.dll` per assembly. The reply is one
/// JSON line, either `value` (cut to the limit) or a `fault`/`error`.
let serve (input: Stream) (output: Stream) : int =
    use reader = new StreamReader(input, UTF8Encoding false, false, 65536, leaveOpen = true)
    use writer = new StreamWriter(output, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")
    let mutable more = true
    while more do
        match reader.ReadLine() with
        | null -> more <- false
        | line ->
            try
                let request = JsonNode.Parse line
                let folder = request["dir"].GetValue<string>()
                let entry = request["entry"].GetValue<string>()
                let limit = request["limit"].GetValue<int>()
                let moduleName = if isNull request["module"] then None else Some(request["module"].GetValue<string>())
                let valueName = if isNull request["value"] then None else Some(request["value"].GetValue<string>())
                let assemblies = readAssemblies folder |> Host.run |> Result.defaultWith (string >> failwith)
                let context = LoadContext assemblies
                let assembly = context.LoadFromAssemblyName(AssemblyName entry)
                let image = Activator.CreateInstance(assembly.GetType("Image", true)) :?> ElmImage
                try
                    image.Start()
                    let value = valueOf assembly image moduleName valueName
                    write writer (answerValue value limit)
                with
                | :? ElmFault as fault -> write writer [ "fault", faultNode fault ]
                | :? TargetInvocationException as wrapped when (wrapped.InnerException :? ElmFault) ->
                    write writer [ "fault", faultNode (wrapped.InnerException :?> ElmFault) ]
                | :? OutOfMemoryException ->
                    write writer [ "error", text "The result was larger than the memory limit." ]
                | problem -> write writer [ "error", text ("The evaluation failed: " + problem.Message) ]
            with problem ->
                write writer [ "error", text ("The request could not be read: " + problem.Message) ]
    0

let private seen = [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64" ]

let private chosen (forChildren: (string * string) list) = [
    for name in seen do
        match forChildren |> List.tryFind (fun (found, _) -> found = name) with
        | Some pair -> yield pair
        | None -> ()
]

type private Span = { Start: int; Text: string }

type private Prepared = {
    Module: string
    Name: string
    Expression: string
    Source: SourceFile
    Modified: SourceFile
    Sources: SourceFile list
    Span: Span
    DeclStart: int
    Synthetic: string
}

let private findExposing (source: string) : (int * int) option =
    let mutable index = 0
    let mutable found = None
    while found.IsNone && index < source.Length do
        let next = source.IndexOf("exposing", index, StringComparison.Ordinal)
        if next < 0 then
            index <- source.Length
        else
            let before = if next > 0 then source[next - 1] else ' '
            let after = if next + 8 < source.Length then source[next + 8] else ' '
            if Char.IsLetterOrDigit before || before = '_' || Char.IsLetterOrDigit after || after = '_' then
                index <- next + 8
            else
                let mutable start = next + 8
                while start < source.Length && Char.IsWhiteSpace source[start] do
                    start <- start + 1
                if start < source.Length && source[start] = '(' then
                    let mutable depth = 0
                    let mutable close = -1
                    let mutable at = start
                    while close < 0 && at < source.Length do
                        if source[at] = '(' then
                            depth <- depth + 1
                        elif source[at] = ')' then
                            depth <- depth - 1
                            if depth = 0 then close <- at
                        at <- at + 1
                    if close >= 0 then found <- Some(start, close) else index <- next + 8
                else
                    index <- next + 8
    found

let private exposeValue (source: SourceFile) (name: string) : string =
    match findExposing source.Text with
    | None -> source.Text
    | Some(start, close) ->
        let inner = source.Text.Substring(start + 1, close - start - 1)
        if inner.Trim() = ".." then
            source.Text
        else
            let before = source.Text.Substring(0, close).TrimEnd()
            let after = source.Text.Substring(close)
            let separator =
                if inner.Trim() = "" || inner.TrimEnd().EndsWith(",", StringComparison.Ordinal) then " " else ", "
            before + separator + name + " " + after

let private freshName (text: string) : string =
    let rec choose number =
        let candidate = $"dotelmEval{number}"
        if text.Contains(candidate, StringComparison.Ordinal) then choose (number + 1) else candidate
    choose 0

let private appendDecl (name: string) (expression: string) : string * int * string =
    let normalized = expression.Replace("\r\n", "\n").Replace('\r', '\n')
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

let private prepare (moduleName: string) (expression: string) (sources: SourceFile list) : Result<Prepared, string> =
    let original =
        sources
        |> List.tryFind (fun source ->
            source.Id.Package = Project.package && String.Join(".", source.Id.Name) = moduleName)
    match original with
    | None -> Error $"There is no module '{moduleName}' in the project."
    | Some source ->
        let name = freshName source.Text
        let exposed = exposeValue source name
        let declaration, startInDecl, normalized = appendDecl name expression
        let prefix = if exposed.EndsWith("\n", StringComparison.Ordinal) then "\n" else "\n\n"
        let declStart = exposed.Length + prefix.Length
        let changed = exposed + prefix + declaration
        let modified = { source with Text = changed }
        let allSources = sources |> List.map (fun item -> if item.Id = source.Id then modified else item)
        Ok {
            Module = moduleName
            Name = name
            Expression = expression
            Source = source
            Modified = modified
            Sources = allSources
            Span = { Start = declStart + startInDecl; Text = normalized }
            DeclStart = declStart
            Synthetic = changed
        }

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
            objectOf [
                "line", number line
                "column", number column
                "code", text item.Code
                "expected", text item.Expected
                "found", text item.Found
                "hint", text item.Hint
                "source", text source
            ]
        )

let private mappedFault (prepared: Prepared) (fault: JsonNode) : JsonNode =
    let code = fault["code"].GetValue<string>()
    let expected = fault["expected"].GetValue<string>()
    let found = fault["found"].GetValue<string>()
    let fix = fault["fix"].GetValue<string>()
    let rawPlace = fault["place"]
    let place = if isNull rawPlace then "" else rawPlace.GetValue<string>()
    let line = fault["line"].GetValue<int>()
    let column = fault["column"].GetValue<int>()
    let node = JsonObject()
    node["code"] <- text code
    node["expected"] <- text expected
    node["found"] <- text found
    node["fix"] <- text fix
    node["hint"] <- text fix
    if place = $"{prepared.Source.Path} {prepared.Module}.{prepared.Name}" then
        let offset = offsetOfLine prepared.Synthetic line column
        match placeIn prepared.Span offset with
        | Some(expressionLine, expressionColumn, source) ->
            node["line"] <- number expressionLine
            node["column"] <- number expressionColumn
            node["source"] <- text source
        | None ->
            node["line"] <- number line
            node["column"] <- number column
    else
        node["line"] <- number line
        node["column"] <- number column
        if place <> "" then node["place"] <- text place
    node

let private programTexts (prepared: Prepared) : (string * string) list =
    prepared.Sources
    |> List.filter (fun source -> source.Path.StartsWith("src/", StringComparison.Ordinal))
    |> List.map (fun source -> source.Path, source.Text)

let private typeOf (project: string) (library: Native.Own) (prepared: Prepared) : string option =
    let path = prepared.Source.Path.Replace(" ", "%20")
    let wish = $"editor hover {path} {prepared.DeclStart}"
    let texts = programTexts prepared
    match Host.run (Native.said project library Project.Part.Program texts wish) with
    | Error _ -> None
    | Ok answer ->
        try
            let parsed = JsonNode.Parse answer
            if isNull parsed || isNull parsed[0] then
                None
            else
                let written = parsed[0].GetValue<string>()
                let firstLine = written.Split('\n')[0]
                match firstLine.IndexOf(" : ", StringComparison.Ordinal) with
                | mark when mark >= 0 -> Some(firstLine.Substring(mark + 3))
                | _ -> Some firstLine
        with
        | :? JsonException -> None
        | :? InvalidOperationException -> None

let private compileAnswer (prepared: Prepared) (diagnostics: Diagnostic list) : JsonNode =
    let isInExpression (item: Diagnostic) =
        item.Path = prepared.Source.Path && item.Range.Start.Offset >= prepared.Span.Start
    let before = diagnostics |> List.filter (isInExpression >> not)
    let inExpression = diagnostics |> List.filter isInExpression
    if not before.IsEmpty then
        objectOf [
            "expression", text prepared.Expression
            "error", text ("The module does not check: " + Diagnostics.text before)
        ]
    else
        match inExpression |> List.choose (mappedDiagnostic prepared.Span) with
        | [] ->
            objectOf [
                "expression", text prepared.Expression
                "error",
                text (
                    "This is not one expression. Give a single Elm expression, without declarations of its own; "
                    + "use let for names."
                )
            ]
        | found -> objectOf [ "expression", text prepared.Expression; "errors", arrayOf found ]

let private resultAnswer (prepared: Prepared) (typeOfResult: unit -> string option) (node: JsonNode) : JsonNode =
    if not (isNull node["value"]) then
        let truncated = not (isNull node["truncated"]) && node["truncated"].GetValue<bool>()
        let bytes = if isNull node["bytes"] then 0 else node["bytes"].GetValue<int>()
        objectOf (
            [
                "expression", text prepared.Expression
                "value", text (node["value"].GetValue<string>())
                "truncated", truth truncated
                "bytes", number bytes
            ]
            @ (match typeOfResult () with
               | Some kind -> [ "type", text kind ]
               | None -> [])
        )
    elif not (isNull node["fault"]) then
        objectOf [ "expression", text prepared.Expression; "fault", mappedFault prepared node["fault"] ]
    else
        let problem = if isNull node["error"] then "The evaluation failed." else node["error"].GetValue<string>()
        objectOf [ "expression", text prepared.Expression; "error", text problem ]

let private writeProgram (folder: string) (bytes: byte array) (library: Native.Own) : Result<unit, string> =
    let work = flow {
        do! FileSystem.writeAllBytes (Path.Combine(folder, "Program.dll")) bytes |> Flow.mapError string
        for assembly in library.Code do
            let location = assembly.Location
            if not (String.IsNullOrEmpty location) then
                let! content = FileSystem.readAllBytes location |> Flow.mapError string
                do!
                    FileSystem.writeAllBytes (Path.Combine(folder, assembly.GetName().Name + ".dll")) content
                    |> Flow.mapError string
        return ()
    }
    Host.run work

/// A warm child process that runs one bundle at a time. A run that faults, errs or times out replaces the process, so
/// nothing of it remains for the next run. It is asked by one thread at a time.
type Runner(seconds: int, memoryBytes: int64, surroundings: Surroundings) =
    let mutable child: Conversation option = None
    let stop () =
        child |> Option.iter (fun running -> (running :> IDisposable).Dispose())
        child <- None
    let start () =
        let program, first =
            if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
                Environment.ProcessPath, [ Path.Combine(AppContext.BaseDirectory, "dotelm.dll") ]
            else
                Path.Combine(AppContext.BaseDirectory, "dotelm"), []
        let made =
            new Conversation(
                {
                    Program = program
                    Arguments = first @ [ "inspect-evaluate" ]
                    // Only what the runtime needs; nothing else of the user's environment reaches untrusted code.
                    Environment = [ yield! chosen surroundings.ForChildren; yield! Limited.memory memoryBytes ]
                    Names = surroundings.Names
                    MemoryBytes = None
                    ReplyCharacters = 64 * 1024 * 1024
                    ErrorBytes = 1024L * 1024L
                }
            )
        child <- Some made
        made

    interface IDisposable with
        member _.Dispose() = stop ()

    member private _.Ask
        (folder: string, entry: string, limit: int, moduleName: string option, valueName: string option)
        : JsonNode =
        let request = JsonObject()
        request["dir"] <- text folder
        request["entry"] <- text entry
        request["limit"] <- number limit
        match moduleName with
        | Some name -> request["module"] <- text name
        | None -> ()
        match valueName with
        | Some name -> request["value"] <- text name
        | None -> ()
        let running = child |> Option.defaultWith start
        match running.Ask(request.ToJsonString encoding, seconds * 1000) with
        | Ok reply ->
            let parsed = JsonNode.Parse reply
            // A fault or an error leaves the evaluator in a state we do not want to trust for the next run.
            if isNull parsed["value"] then stop ()
            parsed
        | Error reason ->
            stop ()
            match reason with
            | Ended.NoReplyInTime -> JsonNode.Parse """{"error":"The evaluation ran out of time."}"""
            | _ -> JsonNode.Parse """{"error":"The evaluator stopped."}"""

    /// Runs one bundle and gives the child's reply. The process is replaced after anything but a clean value.
    member this.Run(folder: string, entry: string, limit: int) : JsonNode = this.Ask(folder, entry, limit, None, None)

    /// Evaluates an expression in a module of a project, in a process of its own. The answer is a JSON object with
    /// `value`/`truncated`/`bytes` and its `type`, or `fault` (mapped to the expression when it is there), or `errors`
    /// (mapped to places in the expression), or `error`. Asking for the type is as slow as making the program, so
    /// `withType` is only for who shows it.
    member this.Evaluate
        (
            project: string,
            library: Native.Own,
            sources: SourceFile list,
            moduleName: string,
            expression: string,
            limits: Verification.Limits,
            withType: bool
        ) : Result<string, string> =
        match prepare moduleName expression sources with
        | Error problem -> Error problem
        | Ok prepared ->
            let texts = programTexts prepared
            match Assembled.watched "Program" project library prepared.Sources texts with
            | Error diagnostics -> Ok((compileAnswer prepared diagnostics).ToJsonString encoding)
            | Ok bytes ->
                let folder = Files.now (Files.newFolder "dotelm-evaluate-")
                try
                    match writeProgram folder bytes library with
                    | Error problem ->
                        Ok(
                            (objectOf [ "expression", text prepared.Expression; "error", text problem ]).ToJsonString
                                encoding
                        )
                    | Ok() ->
                        let answer =
                            this.Ask(folder, "Program", limits.OutputBytes, Some prepared.Module, Some prepared.Name)
                        let typeOfResult () = if withType then typeOf project library prepared else None
                        Ok((resultAnswer prepared typeOfResult answer).ToJsonString encoding)
                finally
                    Files.now (FileSystem.deleteDirectory folder true)
