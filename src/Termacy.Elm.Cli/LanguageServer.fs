/// Speaks the Language Server Protocol, for editors and for agents that use one. Messages are handled one at a time, in order,
/// so an answer is always about one version of every file.
module Termacy.Elm.Cli.LanguageServer

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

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
    let starts =
        [| 0
           for index in 0 .. content.Length - 1 do
               if
                   content[index] = '\n'
                   || (content[index] = '\r'
                       && not (index + 1 < content.Length && content[index + 1] = '\n'))
               then
                   index + 1 |]

    member _.Offset(line: int, character: int) =
        if line >= starts.Length then
            content.Length
        else
            let stop =
                if line + 1 < starts.Length then
                    starts[line + 1] - 1
                else
                    content.Length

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

type private Server
    (
        output: Stream,
        project: string option,
        libraries: string,
        catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>
    ) =
    let mutable root = project |> Option.map Path.GetFullPath
    let mutable snapshot: Session.Snapshot option = None
    let mutable answers: Editing.Answers option = None
    let mutable version = 0L
    /// What is open, by module, with the name the editor has for it. Its text wins over the file's.
    let opened = Dictionary<ModuleId, string * string>()
    let known = Dictionary<ModuleId, SourceFile>()
    let changed = HashSet<ModuleId>()
    let published = Dictionary<string, string>()
    let lines = ConcurrentDictionary<string, Lines>()
    let mutable watches = false

    let send (message: JsonNode) =
        message.AsObject().Insert(0, "jsonrpc", text "2.0")
        let body = Encoding.UTF8.GetBytes(message.ToJsonString encoding)
        output.Write(Encoding.ASCII.GetBytes $"Content-Length: {body.Length}\r\n\r\n")
        output.Write body
        output.Flush()

    let notify method (parameters: JsonNode) =
        send (object' [ "method", text method; "params", parameters ])

    let say (message: string) =
        notify "window/showMessage" (object' [ "type", number 1; "message", text message ])

    let linesOf (source: SourceFile) =
        lines.GetOrAdd(source.Text, fun content -> Lines content)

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
                Some
                    { Package = Project.package
                      Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray }

    /// A library's file is beside the compiler, or in the library's own folder.
    let uriOf (source: SourceFile) =
        match opened.TryGetValue source.Id with
        | true, (uri, _) -> uri
        | _ ->
            let path =
                if source.Id.Package = Project.package then
                    Path.Combine(root.Value, source.Path)
                else
                    let beside = Path.GetFullPath(Path.Combine(libraries, source.Path))

                    if File.Exists beside then
                        beside
                    else
                        Path.GetFullPath source.Path

            Uri(path).AbsoluteUri

    let location (place: Editing.Place) =
        object'
            [ "uri", text (uriOf place.Source)
              "range", (linesOf place.Source).Range place.Range ]

    let take (source: SourceFile) =
        match known.TryGetValue source.Id with
        | true, before when before = source -> ()
        | _ ->
            known[source.Id] <- source
            changed.Add source.Id |> ignore

    /// Reads the project's files again. What is open stays as the editor has it.
    let scan () =
        if root.IsSome then
            let files = Project.sources root.Value

            for source in files do
                if not (opened.ContainsKey source.Id) then
                    take source

            let present = files |> List.map _.Id |> HashSet

            for id in List.ofSeq known.Keys do
                if not (present.Contains id || opened.ContainsKey id) then
                    known.Remove id |> ignore
                    changed.Add id |> ignore

    let start from =
        // The nearest folder around a path that has an elm.json.
        let rec find (path: string) =
            if isNull path then
                None
            elif File.Exists(Path.Combine(path, "elm.json")) then
                Some path
            else
                find (Path.GetDirectoryName path)

        if root.IsNone then
            root <- find from

        if root.IsSome && snapshot.IsNone then
            match catalog () with
            | Ok catalog ->
                snapshot <- Some(Session.empty catalog)
                scan ()
            | Error problems ->
                root <- None
                say (Diagnostics.text problems)

    let message (item: Diagnostic) =
        $"expected {item.Expected}; found {item.Found}. {item.Hint}"

    /// Checks what has changed, and sends the errors of every file whose errors are not what they were.
    let settle () =
        match snapshot with
        | Some before when changed.Count > 0 || version = 0L ->
            version <- version + 1L

            let edits =
                [ for id in changed do
                      match known.TryGetValue id with
                      | true, source -> Session.Replace source
                      | _ -> Session.Remove id ]

            changed.Clear()
            let after, reply = Session.update version edits before
            snapshot <- Some after
            answers <- Some(Editing.Answers(after, Project.package))
            lines.Clear()
            let byPath = known.Values |> Seq.map (fun source -> source.Path, source) |> dict

            let related (item: Related) =
                match byPath.TryGetValue item.Path with
                | true, source ->
                    Some(
                        object'
                            [ "location", location { Source = source; Range = item.Range }
                              "message", text item.Message ]
                    )
                | _ -> None

            let notices =
                [ for source in known.Values do
                      match Conditions.notice source.Text with
                      | Some notice ->
                          yield
                              { Id = source.Path + ":N001"
                                Code = "N001"
                                Path = source.Path
                                Range = notice.Range
                                Expected = notice.Expected
                                Found = notice.Found
                                Hint = notice.Hint
                                Related = [] }
                      | None -> () ]

            let found =
                (reply.Diagnostics @ notices)
                |> List.filter (fun item -> byPath.ContainsKey item.Path)
                |> List.groupBy _.Path
                |> List.map (fun (path, items) ->
                    let source = byPath[path]

                    uriOf source,
                    items
                    |> Seq.map (fun item ->
                        object'
                            [ "range", (linesOf source).Range item.Range
                              "severity", number (if item.Code = "N001" then 3 else 1)
                              "code", text item.Code
                              "source", text "elm"
                              "message", text (message item)
                              "relatedInformation", array' (item.Related |> List.choose related) ])
                    |> array')

            let now = dict found

            for uri in List.ofSeq published.Keys do
                if not (now.ContainsKey uri) then
                    published.Remove uri |> ignore
                    notify "textDocument/publishDiagnostics" (object' [ "uri", text uri; "diagnostics", array' [] ])

            for uri, items in found do
                let written = items.ToJsonString()

                match published.TryGetValue uri with
                | true, before when before = written -> ()
                | _ ->
                    published[uri] <- written
                    notify "textDocument/publishDiagnostics" (object' [ "uri", text uri; "diagnostics", items ])
        | _ -> ()

    let uriIn (parameters: JsonNode) =
        parameters["textDocument"].["uri"].GetValue<string>()

    /// The module and offset a request is about.
    let place (parameters: JsonNode) =
        let uri = uriIn parameters

        match answers, moduleOf uri with
        | Some answers, Some id ->
            answers.Source id
            |> Option.map (fun source ->
                let position = parameters["position"]

                answers,
                source,
                (linesOf source).Offset(position["line"].GetValue<int>(), position["character"].GetValue<int>()))
        | _ -> None

    let about parameters answer =
        match place parameters with
        | Some found -> answer found
        | None -> null

    let symbolKind kind =
        match kind with
        | Editing.Kind.Value -> 13
        | Editing.Kind.Function -> 12
        | Editing.Kind.Type -> 10
        | Editing.Kind.Constructor -> 22
        | Editing.Kind.Field -> 8
        | Editing.Kind.Module -> 2

    let completionKind kind =
        match kind with
        | Editing.Kind.Value -> 6
        | Editing.Kind.Function -> 3
        | Editing.Kind.Type -> 7
        | Editing.Kind.Constructor -> 20
        | Editing.Kind.Field -> 5
        | Editing.Kind.Module -> 9

    let refuse message = raise (Refused(-32803, message))

    member _.Answer(method: string, parameters: JsonNode) : JsonNode =
        match method with
        | "initialize" ->
            let folders = parameters["workspaceFolders"]

            let uri =
                if not (isNull folders) && folders.AsArray().Count > 0 then
                    folders[0].["uri"].GetValue<string>()
                elif not (isNull parameters["rootUri"]) then
                    parameters["rootUri"].GetValue<string>()
                else
                    null

            watches <-
                (try
                    parameters["capabilities"]
                        .["workspace"].["didChangeWatchedFiles"].["dynamicRegistration"].GetValue<bool>()
                 with :? NullReferenceException ->
                     false)

            if not (isNull uri) then
                start (Uri(uri).LocalPath)
            elif root.IsSome then
                start root.Value

            object'
                [ "capabilities",
                  object'
                      [ "textDocumentSync", object' [ "openClose", truth true; "change", number 1; "save", truth true ]
                        "hoverProvider", truth true
                        "definitionProvider", truth true
                        "referencesProvider", truth true
                        "documentSymbolProvider", truth true
                        "workspaceSymbolProvider", truth true
                        "documentFormattingProvider", truth true
                        "renameProvider", object' [ "prepareProvider", truth true ]
                        "completionProvider", object' [ "triggerCharacters", array' [ text "." ] ] ]
                  "serverInfo", object' [ "name", text "termacy-elm" ] ]
        | "shutdown" -> null
        | "textDocument/hover" ->
            about parameters (fun (answers, source, offset) ->
                match answers.Hover(source.Id, offset) with
                | None -> null
                | Some(code, documentation, range) ->
                    let written =
                        $"```elm\n{code}\n```"
                        + (match documentation with
                           | Some found -> "\n\n" + found
                           | None -> "")

                    object'
                        [ "contents", object' [ "kind", text "markdown"; "value", text written ]
                          "range", (linesOf source).Range range ])
        | "textDocument/definition" ->
            about parameters (fun (answers, source, offset) ->
                match answers.Definition(source.Id, offset) with
                | Some place -> location place
                | None -> null)
        | "textDocument/references" ->
            about parameters (fun (answers, source, offset) ->
                answers.References(source.Id, offset, parameters["context"].["includeDeclaration"].GetValue<bool>())
                |> Seq.map location
                |> array')
        | "textDocument/documentSymbol" ->
            match answers, moduleOf (uriIn parameters) with
            | Some answers, Some id when (answers.Source id).IsSome ->
                let lines = linesOf (answers.Source id).Value

                let rec write (item: Editing.Outline) =
                    object'
                        [ "name", text item.Name
                          "kind", number (symbolKind item.Kind)
                          "range", lines.Range item.Whole
                          "selectionRange", lines.Range item.Range
                          "children", array' (item.Inside |> List.map write) ]

                array' (answers.Outline id |> List.map write)
            | _ -> null
        | "workspace/symbol" ->
            match answers with
            | None -> null
            | Some answers ->
                answers.Search(parameters["query"].GetValue<string>())
                |> Seq.map (fun (source, item) ->
                    object'
                        [ "name", text item.Name
                          "kind", number (symbolKind item.Kind)
                          "containerName", text (String.Join(".", source.Id.Name))
                          "location", location { Source = source; Range = item.Range } ])
                |> array'
        | "textDocument/completion" ->
            about parameters (fun (answers, source, offset) ->
                answers.Complete(source.Id, offset)
                |> Seq.map (fun item ->
                    object'
                        [ "label", text item.Name
                          "kind", number (completionKind item.Kind)
                          if item.Detail <> "" then
                              "detail", text item.Detail ])
                |> array')
        | "textDocument/prepareRename" ->
            about parameters (fun (answers, source, offset) ->
                match answers.Renamable(source.Id, offset) with
                | Ok range -> (linesOf source).Range range
                | Error problem -> refuse problem)
        | "textDocument/rename" ->
            about parameters (fun (answers, source, offset) ->
                let name = parameters["newName"].GetValue<string>()

                match answers.Rename(source.Id, offset, name) with
                | Error problem -> refuse problem
                | Ok places ->
                    object'
                        [ "changes",
                          object'
                              [ for source, places in places |> List.groupBy _.Source do
                                    uriOf source,
                                    array'
                                        [ for place in places ->
                                              object'
                                                  [ "range", (linesOf source).Range place.Range; "newText", text name ] ] ] ])
        | "textDocument/formatting" ->
            match
                moduleOf (uriIn parameters)
                |> Option.bind (fun id ->
                    match opened.TryGetValue id with
                    | true, (_, content) -> Some content
                    | _ -> None)
            with
            | None -> null
            | Some content ->
                let outcome = Format.formatText content

                if outcome.Problem.IsSome || outcome.Left.IsSome || outcome.Text = content then
                    null
                else
                    let lines = Lines content

                    array'
                        [ object'
                              [ "range", object' [ "start", lines.Place 0; "end", lines.Place content.Length ]
                                "newText", text outcome.Text ] ]
        | _ -> raise (Refused(-32601, $"This server does not have {method}."))

    member _.Hear(method: string, parameters: JsonNode) =
        match method with
        | "initialized" ->
            if watches then
                let watcher = object' [ "globPattern", text "**/*.elm" ]

                send (
                    object'
                        [ "id", text "watch"
                          "method", text "client/registerCapability"
                          "params",
                          object'
                              [ "registrations",
                                array'
                                    [ object'
                                          [ "id", text "watch"
                                            "method", text "workspace/didChangeWatchedFiles"
                                            "registerOptions", object' [ "watchers", array' [ watcher ] ] ] ] ] ]
                )
        | "textDocument/didOpen"
        | "textDocument/didChange" ->
            let uri = uriIn parameters

            if method = "textDocument/didOpen" then
                start (Path.GetDirectoryName(Uri(uri).LocalPath))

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

                take
                    { Id = id
                      Path = "src/" + String.Join("/", id.Name) + ".elm"
                      Text = content }
        | "textDocument/didClose" ->
            moduleOf (uriIn parameters)
            |> Option.iter (fun id -> opened.Remove id |> ignore)

            scan ()
        | "textDocument/didSave"
        | "workspace/didChangeWatchedFiles" -> scan ()
        | _ -> ()

    member _.Settle() = settle ()

    member _.Reply(id: JsonNode, result: JsonNode) =
        send (object' [ "id", id.DeepClone(); "result", result ])

    member _.Fail(id: JsonNode, code: int, message: string) =
        send (
            object'
                [ "id", id.DeepClone()
                  "error", object' [ "code", number code; "message", text message ] ]
        )

/// Serves one editor until it says to stop, and gives the exit code.
let run (input: Stream) (output: Stream) (project: string option) (libraries: string) catalog : int =
    let server = Server(output, project, libraries, catalog)
    let waiting = new BlockingCollection<JsonNode option>()
    let cancelled = ConcurrentDictionary<string, bool>()

    let listen () =
        let mutable more = true

        while more do
            let found =
                try
                    read input
                with
                | :? IOException
                | :? JsonException
                | :? KeyNotFoundException -> None

            match found with
            | Some message when
                not (isNull message["method"])
                && message["method"].GetValue<string>() = "$/cancelRequest"
                ->
                cancelled[message["params"].["id"].ToJsonString()] <- true
            | _ -> waiting.Add found

            more <- found.IsSome

    Thread(listen, IsBackground = true).Start()
    let mutable exit = None
    let mutable stopping = false

    while exit.IsNone do
        // Nothing is checked while more is waiting, so fast typing costs one check and not one for each letter.
        let next =
            match waiting.TryTake() with
            | true, found -> found
            | _ ->
                server.Settle()
                waiting.Take()

        match next with
        | None -> exit <- Some 1
        | Some message ->
            let id, method = message["id"], message["method"]

            if isNull method then
                () // An answer to something this server asked.
            elif method.GetValue<string>() = "exit" then
                exit <- Some(if stopping then 0 else 1)
            elif isNull id then
                try
                    server.Hear(method.GetValue<string>(), message["params"])
                with problem ->
                    eprintfn "%s: %O" (method.GetValue<string>()) problem
            elif cancelled.TryRemove(id.ToJsonString()) |> fst then
                server.Fail(id, -32800, "Cancelled.")
            else
                try
                    server.Settle()
                    let result = server.Answer(method.GetValue<string>(), message["params"])

                    if method.GetValue<string>() = "shutdown" then
                        stopping <- true

                    server.Reply(id, result)
                with
                | Refused(code, problem) -> server.Fail(id, code, problem)
                | problem ->
                    eprintfn "%s: %O" (method.GetValue<string>()) problem
                    server.Fail(id, -32603, problem.Message)

    exit.Value
