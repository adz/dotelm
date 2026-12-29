/// Speaks the Language Server Protocol, for editors and for agents that use one. Messages are handled one at a time,
/// in order, so an answer is always about one version of every file. It holds only the texts and asks the compiler.
module DotElm.Cli.LanguageServer

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm.Cli.Sources

exception private Refused of code: int * message: string

let private encoding = Json.serializer
let private text (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private truth (value: bool) : JsonNode = JsonValue.Create value
let private object' (fields: (string * JsonNode) list) : JsonNode =
    let made = JsonObject()
    for name, value in fields do
        made.Add(name, value)
    made
let private array' (items: JsonNode seq) : JsonNode = JsonArray(Array.ofSeq items)

/// One message, or nothing at the end of the input.
let private read (input: Stream) : JsonNode option =
    let header = StringBuilder()
    let mutable ended = false
    while not ended && not (header.ToString().EndsWith "\r\n\r\n") do
        match input.ReadByte() with
        | -1 -> ended <- true
        | found -> header.Append(char found) |> ignore
    if ended then
        None
    else
        let length =
            header.ToString().Split "\r\n"
            |> Array.pick (fun line ->
                if line.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase) then
                    Some(int (line.Substring(15).Trim()))
                else
                    None)
        let body = Array.zeroCreate<byte> length
        input.ReadExactly body
        Some(JsonNode.Parse body)

/// Lines as the protocol counts them: from nothing, with characters in UTF-16.
type private Lines(content: string) =
    let starts = [|
        0
        for index in 0 .. content.Length - 1 do
            if
                content[index] = '\n'
                || (content[index] = '\r' && not (index + 1 < content.Length && content[index + 1] = '\n'))
            then
                index + 1
    |]
    member _.Offset(line: int, character: int) =
        if line >= starts.Length then
            content.Length
        else
            let stop = if line + 1 < starts.Length then starts[line + 1] - 1 else content.Length
            let stop =
                if
                    stop > starts[line]
                    && stop <= content.Length
                    && line + 1 < starts.Length
                    && content[stop - 1] = '\r'
                    && content[stop] = '\n'
                then
                    stop - 1
                else
                    stop
            min (starts[line] + max 0 character) stop
    member _.Place(offset: int) =
        let found = Array.BinarySearch(starts, offset)
        let line = if found >= 0 then found else ~~~found - 1
        object' [ "line", number line; "character", number (offset - starts[line]) ]
    member this.Range(range: SourceRange) =
        object' [ "start", this.Place range.Start.Offset; "end", this.Place range.End.Offset ]

let private sourceFromJson (node: JsonNode) : SourceFile =
    let id = node["id"]
    let package = id["package"].GetValue<string>()
    let names = id["name"].AsArray()
    let path = node["path"].GetValue<string>()
    let content = node["text"].GetValue<string>()
    { Id = { Package = package; Name = [ for part in names -> part.GetValue<string>() ] }; Path = path; Text = content }

let private rangeFromJson (lines: Lines) (range: JsonNode) =
    object' [ "start", lines.Place(range[0].GetValue<int>()); "end", lines.Place(range[3].GetValue<int>()) ]

let private symbolKind (kind: string) =
    match kind with
    | "value" -> 13
    | "function" -> 12
    | "type" -> 10
    | "constructor" -> 22
    | "field" -> 8
    | "module" -> 2
    | _ -> 13

let private completionKind (kind: string) =
    match kind with
    | "value" -> 6
    | "function" -> 3
    | "type" -> 7
    | "constructor" -> 20
    | "field" -> 5
    | "module" -> 9
    | _ -> 6

let private positionOffset (content: string) (line: int) (column: int) =
    if content.Length = 0 then
        0
    else
        let starts = [|
            0
            for index in 0 .. content.Length - 1 do
                if content[index] = '\n' then index + 1
        |]
        let index = min (content.Length - 1) (max 0 line)
        let start = if index < starts.Length then starts[index] else content.Length
        min content.Length (start + max 0 (column - 1))

let private parseNotice (sources: SourceFile list) (line: string) : Diagnostic option =
    let parts = line.Split([| ':' |], 5)
    if parts.Length <> 5 then
        None
    else
        match (Int32.TryParse parts[1], Int32.TryParse parts[2]) with
        | (true, lineNumber), (true, column) ->
            let path = parts[0]
            let kind = parts[3].Trim()
            let rest = parts[4].Trim()
            let code = if kind = "warning" then "N002" else "N001"
            let expected = if code = "N001" then "checked proof conditions" else "one import of each type name"
            let found, hint =
                match rest.IndexOf ". " with
                | mark when mark > 0 -> rest.Substring(0, mark), rest.Substring(mark + 2)
                | _ -> rest, ""
            sources
            |> List.tryFind (fun source -> source.Path = path)
            |> Option.map (fun source ->
                let offset = positionOffset source.Text (lineNumber - 1) column
                let place = { Offset = offset; Line = lineNumber; Column = column }
                {
                    Id = $"{path}:{offset}:{code}"
                    Code = code
                    Path = path
                    Range = { Start = place; End = place }
                    Expected = expected
                    Found = found
                    Hint = hint
                    Related = []
                })
        | _ -> None

type private Server(output: Stream, project: string option) =
    let mutable root = project |> Option.map Path.GetFullPath
    let mutable library: Native.Own option = None
    let mutable areWarned = false
    let mutable files: Project.Reader option = None
    let mutable saved: SourceFile list = []
    let mutable checkedSources: SourceFile list option = None
    let mutable compiler: Staying.Staying option = None
    let opened = Dictionary<ModuleId, string * string>()
    let published = Dictionary<string, string>()
    let lines = ConcurrentDictionary<string, Lines>()
    let mutable watches = false

    let send (message: JsonNode) =
        message.AsObject().Insert(0, "jsonrpc", text "2.0")
        let body = Encoding.UTF8.GetBytes(message.ToJsonString encoding)
        output.Write(Encoding.ASCII.GetBytes $"Content-Length: {body.Length}\r\n\r\n")
        output.Write body
        output.Flush()
    let notify method (parameters: JsonNode) = send (object' [ "method", text method; "params", parameters ])
    let say (message: string) = notify "window/showMessage" (object' [ "type", number 1; "message", text message ])
    let linesOf (source: SourceFile) = lines.GetOrAdd(source.Text, fun content -> Lines content)
    let folder () = Path.Combine(root.Value, "src")
    let moduleOf (uri: string) : ModuleId option =
        match root with
        | None -> None
        | Some _ ->
            let path = Uri(uri).LocalPath
            let relative = Path.GetRelativePath(folder (), path).Replace('\\', '/')
            if
                relative.StartsWith ".."
                || Path.IsPathRooted relative
                || not (relative.EndsWith(".elm", StringComparison.Ordinal))
            then
                None
            else
                Some {
                    Package = Project.package
                    Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray
                }
    let isThere path =
        match FileSystem.fileExists path |> Host.run with
        | Ok there -> there
        | Error problem ->
            say (string problem)
            false
    let uriOf (source: SourceFile) =
        match opened.TryGetValue source.Id with
        | true, (uri, _) -> uri
        | _ ->
            let path =
                if source.Id.Package = Project.package then
                    Path.Combine(root.Value, source.Path)
                else
                    let folders =
                        match library with
                        | Some own -> own.Folders
                        | None -> []
                    let candidates = [
                        yield Path.GetFullPath(Path.Combine(Project.libraries, source.Path))
                        yield Path.GetFullPath(Path.Combine(Project.libraries, "packages", source.Path))
                        yield Path.GetFullPath(Path.Combine(Project.libraries, "test-packages", source.Path))
                        for folder in folders do
                            let prefix = "packages/" + Path.GetFileName(Path.GetFullPath folder) + "/"
                            if source.Path.StartsWith(prefix, StringComparison.Ordinal) then
                                yield Path.GetFullPath(Path.Combine(folder, source.Path.Substring(prefix.Length)))
                        yield Path.GetFullPath source.Path
                    ]
                    match List.tryFind isThere candidates with
                    | Some found -> found
                    | None -> Path.GetFullPath source.Path
            Uri(path).AbsoluteUri
    let locationOf (source: SourceFile) (range: JsonNode) =
        object' [ "uri", text (uriOf source); "range", rangeFromJson (linesOf source) range ]
    let location (place: JsonNode) =
        let source = sourceFromJson place["source"]
        locationOf source place["range"]
    let scan () =
        match files |> Option.map (fun files -> files.Read() |> Host.run) with
        | Some(Ok sources) -> saved <- sources
        | Some(Error problem) -> say (string problem)
        | None -> ()
    let current () = [
        for source in saved do
            if not (opened.ContainsKey source.Id) then source
        for KeyValue(id, (_, content)) in opened do
            { Id = id; Path = "src/" + String.Join("/", id.Name) + ".elm"; Text = content }
    ]
    let textsOf (sources: SourceFile list) = sources |> List.map (fun source -> source.Path, source.Text)
    let start from =
        let rec find (path: string) =
            if isNull path then None
            elif isThere (Path.Combine(path, "elm.json")) then Some path
            else find (Path.GetDirectoryName path)
        if root.IsNone then root <- find from
        match root with
        | Some found when library.IsNone ->
            (let reading = flow {
                let! settings = Settings.read found
                let! listed = Catalogs.listed found settings.Libraries
                let! isLibrary = Catalogs.isLibrary found
                return settings, listed, isLibrary
             }
             match Host.run reading with
             | Ok(settings, listed, isLibrary) ->
                 areWarned <- settings.Unwritten = Settings.Unwritten.Warned
                 library <-
                     Some {
                         RepeatedImports = settings.RepeatedImports
                         // Either way the editor shows them, in the colour that fits.
                         Unwritten = Settings.Unwritten.Refused
                         Folders = settings.Libraries
                         Code = []
                         Listed = listed
                         IsLibrary = isLibrary
                     }
                 files <- Some(Project.sourcesReader found)
                 compiler <- Some(Staying.forEditors found)
                 scan ()
             | Error problems ->
                 root <- None
                 say problems)
        | _ -> ()
    let message (item: Diagnostic) = $"expected {item.Expected}; found {item.Found}. {item.Hint}"
    let ask (sources: SourceFile list) (wish: string) : Result<string, string> =
        match compiler, library with
        | Some compiler, Some own -> compiler.Ask(own, textsOf sources, wish) |> Host.run
        | _ -> Error "The server has no project."
    /// The errors and notices of the program as it is now.
    let itemsOf sources =
        match ask sources "service" with
        | Ok answer ->
            (try
                let said = Told.readEdited answer
                said.Errors @ List.choose (parseNotice sources) said.Notices
             with :? ArgumentException -> [])
        | Error problem ->
            say problem
            []
    let rangeIn source (range: SourceRange) =
        let places = linesOf source
        object' [ "start", places.Place range.Start.Offset; "end", places.Place range.End.Offset ]
    let writeItem (byPath: Map<string, SourceFile>) source (item: Diagnostic) =
        let related (item: Related) =
            Map.tryFind item.Path byPath
            |> Option.map (fun source ->
                object' [
                    "location", object' [ "uri", text (uriOf source); "range", rangeIn source item.Range ]
                    "message", text item.Message
                ])
        let severity =
            match item.Code with
            | _ when MissingLines.isOne item && areWarned -> 2
            | "N001" -> 3
            | "N002" -> 2
            | _ -> 1
        object' [
            "range", rangeIn source item.Range
            "severity", number severity
            "code", text item.Code
            "source", text "elm"
            "message", text (message item)
            "relatedInformation", array' (item.Related |> List.choose related)
        ]
    /// Sends what is wrong in every file for which that isn't what the editor was told last.
    let publish (found: (string * JsonNode) list) =
        let tell uri items =
            notify "textDocument/publishDiagnostics" (object' [ "uri", text uri; "diagnostics", items ])
        let now = found |> List.map fst |> Set.ofList
        for uri in List.ofSeq published.Keys do
            if not (now.Contains uri) then
                published.Remove uri |> ignore
                tell uri (array' [])
        for uri, items in found do
            let written = items.ToJsonString()
            match published.TryGetValue uri with
            | true, before when before = written -> ()
            | _ ->
                published[uri] <- written
                tell uri items
    /// Checks what has changed, and sends the errors of every file whose errors are not what they were.
    let settle () =
        match root, library with
        | Some _, Some _ ->
            let sources = current ()
            if checkedSources <> Some sources then
                checkedSources <- Some sources
                lines.Clear()
                let byPath = Map [ for source in sources -> source.Path, source ]
                itemsOf sources
                |> List.filter (fun item -> byPath.ContainsKey item.Path)
                |> List.groupBy _.Path
                |> List.map (fun (path, items) ->
                    let source = byPath[path]
                    uriOf source, items |> Seq.map (writeItem byPath source) |> array')
                |> publish
        | _ -> ()
    let uriIn (parameters: JsonNode) = parameters["textDocument"].["uri"].GetValue<string>()
    let withPlace (parameters: JsonNode) (step: SourceFile -> int -> JsonNode) =
        match moduleOf (uriIn parameters), current () with
        | Some id, sources ->
            (match sources |> List.tryFind (fun source -> source.Id = id) with
             | Some source ->
                 let position = parameters["position"]
                 let offset =
                     (linesOf source).Offset(position["line"].GetValue<int>(), position["character"].GetValue<int>())
                 step source offset
             | None -> null)
        | _ -> null
    let askEditor (question: string list) : JsonNode =
        match ask (current ()) ("editor " + String.concat " " question) with
        | Ok found ->
            try
                let node = JsonNode.Parse found
                if isNull node then null else node
            with :? JsonException ->
                null
        | Error problem -> failwith problem
    let encodePath (path: string) = path.Replace(" ", "%20")
    let refuse problem = raise (Refused(-32803, problem))
    let rec writeOutline (source: SourceFile) (item: JsonNode) : JsonNode =
        let childItems = item["inside"].AsArray() |> Seq.map (writeOutline source) |> array'
        object' [
            "name", text (item["name"].GetValue<string>())
            "kind", number (symbolKind (item["kind"].GetValue<string>()))
            "range", rangeFromJson (linesOf source) item["whole"]
            "selectionRange", rangeFromJson (linesOf source) item["range"]
            "children", childItems
        ]
    let changesOf (places: JsonNode) (name: string) =
        let entries = [ for place in places.AsArray() -> sourceFromJson place["source"], place["range"] ]
        let groups = entries |> List.groupBy fst
        object' [
            for source, places in groups ->
                uriOf source,
                array' [
                    for _, range in places ->
                        object' [ "range", rangeFromJson (linesOf source) range; "newText", text name ]
                ]
        ]
    let initialize (parameters: JsonNode) : JsonNode =
        let folders = parameters["workspaceFolders"]
        let uri =
            if not (isNull folders) && folders.AsArray().Count > 0 then folders[0].["uri"].GetValue<string>()
            elif not (isNull parameters["rootUri"]) then parameters["rootUri"].GetValue<string>()
            else null
        watches <-
            (try
                parameters["capabilities"]
                    .["workspace"].["didChangeWatchedFiles"].["dynamicRegistration"].GetValue<bool>()
             with :? NullReferenceException ->
                 false)
        if not (isNull uri) then start (Uri(uri).LocalPath)
        elif root.IsSome then start root.Value
        object' [
            "capabilities",
            object' [
                "textDocumentSync", object' [ "openClose", truth true; "change", number 1; "save", truth true ]
                "hoverProvider", truth true
                "definitionProvider", truth true
                "referencesProvider", truth true
                "documentSymbolProvider", truth true
                "workspaceSymbolProvider", truth true
                "documentFormattingProvider", truth true
                "renameProvider", object' [ "prepareProvider", truth true ]
                "completionProvider", object' [ "triggerCharacters", array' [ text "." ] ]
            ]
            "serverInfo", object' [ "name", text "dotelm" ]
        ]
    let hover (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            match askEditor [ "hover"; encodePath source.Path; string offset ] with
            | null -> null
            | found ->
                let code = found[0].GetValue<string>()
                let doc =
                    match found[1] with
                    | documentation when isNull documentation -> ""
                    | documentation -> "\n\n" + documentation.GetValue<string>()
                object' [
                    "contents", object' [ "kind", text "markdown"; "value", text ($"```elm\n{code}\n```" + doc) ]
                    "range", rangeFromJson (linesOf source) found[2]
                ])
    let definition (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            match askEditor [ "definition"; encodePath source.Path; string offset ] with
            | null -> null
            | place -> location place)
    let references (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            let includeDeclaration = parameters["context"].["includeDeclaration"].GetValue<bool>()
            match
                askEditor [
                    "references"
                    encodePath source.Path
                    string offset
                    (if includeDeclaration then "yes" else "no")
                ]
            with
            | null -> array' []
            | places -> places.AsArray() |> Seq.map location |> array')
    let outline (parameters: JsonNode) : JsonNode =
        match moduleOf (uriIn parameters), current () with
        | Some id, sources ->
            (match sources |> List.tryFind (fun source -> source.Id = id) with
             | Some source ->
                 match askEditor [ "outline"; encodePath source.Path ] with
                 | null -> null
                 | outline -> outline.AsArray() |> Seq.map (writeOutline source) |> array'
             | None -> null)
        | _ -> null
    let search (parameters: JsonNode) : JsonNode =
        let query = parameters["query"].GetValue<string>()
        match askEditor [ "search"; encodePath query ] with
        | null -> null
        | found ->
            found.AsArray()
            |> Seq.map (fun pair ->
                let source = sourceFromJson pair[0]
                let item = pair[1]
                object' [
                    "name", text (item["name"].GetValue<string>())
                    "kind", number (symbolKind (item["kind"].GetValue<string>()))
                    "containerName", text (String.Join(".", source.Id.Name))
                    "location", locationOf source item["range"]
                ])
            |> array'
    let complete (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            match askEditor [ "complete"; encodePath source.Path; string offset ] with
            | null -> array' []
            | items ->
                items.AsArray()
                |> Seq.map (fun item ->
                    let detail = item["detail"].GetValue<string>()
                    object' (
                        [
                            "label", text (item["name"].GetValue<string>())
                            "kind", number (completionKind (item["kind"].GetValue<string>()))
                        ]
                        @ (if detail = "" then [] else [ "detail", text detail ])
                    ))
                |> array')
    let renamable (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            match askEditor [ "renamable"; encodePath source.Path; string offset ] with
            | null -> null
            | answer when not (isNull answer["error"]) -> refuse (answer["error"].GetValue<string>())
            | answer -> rangeFromJson (linesOf source) answer["ok"])
    let rename (parameters: JsonNode) : JsonNode =
        withPlace parameters (fun source offset ->
            let name = parameters["newName"].GetValue<string>()
            match askEditor [ "rename"; encodePath source.Path; string offset; name ] with
            | null -> null
            | answer when not (isNull answer["error"]) -> refuse (answer["error"].GetValue<string>())
            | answer -> object' [ "changes", changesOf answer["ok"] name ])
    let format (parameters: JsonNode) : JsonNode =
        match
            moduleOf (uriIn parameters)
            |> Option.bind (fun id ->
                match opened.TryGetValue id with
                | true, (_, content) -> Some content
                | _ -> None)
        with
        | None -> null
        | Some content ->
            let outcome = Format.formatText content |> Host.get
            if outcome.Problem.IsSome || outcome.Left.IsSome || outcome.Text = content then
                null
            else
                let lines = Lines content
                array' [
                    object' [
                        "range", object' [ "start", lines.Place 0; "end", lines.Place content.Length ]
                        "newText", text outcome.Text
                    ]
                ]

    member _.Answer(method: string, parameters: JsonNode) : JsonNode =
        match method with
        | "initialize" -> initialize parameters
        | "shutdown" -> null
        | "textDocument/hover" -> hover parameters
        | "textDocument/definition" -> definition parameters
        | "textDocument/references" -> references parameters
        | "textDocument/documentSymbol" -> outline parameters
        | "workspace/symbol" -> search parameters
        | "textDocument/completion" -> complete parameters
        | "textDocument/prepareRename" -> renamable parameters
        | "textDocument/rename" -> rename parameters
        | "textDocument/formatting" -> format parameters
        | _ -> raise (Refused(-32601, $"This server does not have {method}."))

    member _.Hear(method: string, parameters: JsonNode) =
        match method with
        | "initialized" ->
            if watches then
                let watcher = object' [ "globPattern", text "**/*.elm" ]
                send (
                    object' [
                        "id", text "watch"
                        "method", text "client/registerCapability"
                        "params",
                        object' [
                            "registrations",
                            array' [
                                object' [
                                    "id", text "watch"
                                    "method", text "workspace/didChangeWatchedFiles"
                                    "registerOptions", object' [ "watchers", array' [ watcher ] ]
                                ]
                            ]
                        ]
                    ]
                )
        | "textDocument/didOpen"
        | "textDocument/didChange" ->
            let uri = uriIn parameters
            if method = "textDocument/didOpen" then start (Path.GetDirectoryName(Uri(uri).LocalPath))
            match moduleOf uri with
            | None -> ()
            | Some id ->
                let content =
                    if method = "textDocument/didOpen" then
                        parameters["textDocument"].["text"].GetValue<string>()
                    else
                        let changes = parameters["contentChanges"].AsArray() in
                        changes[changes.Count - 1].["text"].GetValue<string>()
                opened[id] <- (uri, content)
        | "textDocument/didClose" ->
            moduleOf (uriIn parameters) |> Option.iter (fun id -> opened.Remove id |> ignore)
            scan ()
        | "textDocument/didSave"
        | "workspace/didChangeWatchedFiles" -> scan ()
        | _ -> ()

    interface IDisposable with
        member _.Dispose() = compiler |> Option.iter (fun compiler -> (compiler :> IDisposable).Dispose())

    member _.Settle() = settle ()
    member _.Reply(id: JsonNode, result: JsonNode) = send (object' [ "id", id.DeepClone(); "result", result ])
    member _.Fail(id: JsonNode, code: int, message: string) =
        send (object' [ "id", id.DeepClone(); "error", object' [ "code", number code; "message", text message ] ])

/// Nothing for an answer to something this server asked, or a message without sense.
let private methodOf (message: JsonNode) =
    match message["method"] with
    | :? JsonValue as name when name.GetValueKind() = JsonValueKind.String -> name.GetValue<string>()
    | _ -> ""

/// What a message of the editor asks for is done. Gives the exit code when it was the last one.
let private handle (server: Server) (withdrawn: string -> bool) (stopping: bool ref) (message: JsonNode) =
    let id, name = message["id"], methodOf message
    match name with
    | "" -> None
    | "exit" -> Some(if stopping.Value then 0 else 1)
    | _ when isNull id ->
        try
            server.Hear(name, message["params"])
        with problem ->
            Say.asideLine (name + ": " + problem.ToString())
        None
    | _ when withdrawn (id.ToJsonString()) ->
        server.Fail(id, -32800, "Cancelled.")
        None
    | _ ->
        try
            server.Settle()
            let result = server.Answer(name, message["params"])
            if name = "shutdown" then stopping.Value <- true
            server.Reply(id, result)
        with
        | Refused(code, problem) -> server.Fail(id, code, problem)
        | problem ->
            Say.asideLine (name + ": " + problem.ToString())
            server.Fail(id, -32603, problem.Message)
        None

/// Hears what the editor sends, also while something is being answered, so that it can withdraw a question. It ends by
/// itself after the last message, because nothing can interrupt it while it waits for input.
let private listen input withdraw (waiting: Queue<JsonNode option>) =
    let mutable more = true
    while more do
        let found =
            try
                Ok(read input)
            with problem ->
                // Where the next message begins is not known any more.
                Error problem.Message
        match found with
        | Error problem ->
            Say.asideLine $"The editor's message could not be read: {problem}"
            Queue.tryOffer None waiting |> ignore
            more <- false
        | Ok(Some(:? JsonObject as message)) ->
            if methodOf message = "$/cancelRequest" then
                match message["params"] with
                | :? JsonObject as withdrawn when not (isNull withdrawn["id"]) ->
                    withdraw (withdrawn["id"].ToJsonString())
                | _ -> ()
            else
                Queue.tryOffer (Some(message :> JsonNode)) waiting |> ignore
                more <- methodOf message <> "exit"
        | Ok(Some _) -> ()
        | Ok None ->
            Queue.tryOffer None waiting |> ignore
            more <- false

/// Serves one editor until it says to stop, and gives the exit code.
let run (input: Stream) (output: Stream) (project: string option) : int =
    use server = new Server(output, project)
    let withdrawn = ConcurrentDictionary<string, bool>()
    let settle () =
        try
            server.Settle()
        with problem ->
            Say.asideLine (problem.ToString())
    flow {
        let! waiting = Queue.unbounded ()
        let! _ =
            Flow.sync (fun () -> listen input (fun id -> withdrawn[id] <- true) waiting)
            |> Flow.runOn RunOn.DedicatedThread
            |> Flow.fork
        let stopping, exit = ref false, ref None
        while exit.Value.IsNone do
            // Nothing is checked while more is waiting, so fast typing costs one check and not one for each letter.
            let! ready = Dequeue.poll waiting
            if ready.IsNone then settle ()
            let! next =
                match ready with
                | Some found -> Flow.succeed found
                | None -> Dequeue.take waiting
            exit.Value <-
                match next with
                | None -> Some 1
                | Some message -> handle server (withdrawn.TryRemove >> fst) stopping message
        return exit.Value.Value
    }
    |> Flow.scoped
    |> _.RunSynchronously(())
    |> function
        | Exit.Success code -> code
        | Exit.Failure cause -> failwith (Cause.prettyPrint Never.absurd cause)
