/// The conversation with a running compiler: one JSON request on a line, one JSON reply on a line.
module Termacy.Elm.Cli.Protocol

open System
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Generate

/// A file's size, last-write time and digest, remembered so a check reads only files that changed.
type FileStamp =
    { Size: int64
      LastWriteTicks: int64
      Digest: string }

type State =
    {
        /// The project the compiler was started with, as a full path. It serves this folder and no other.
        Project: string
        Catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>
        Snapshot: Session.Snapshot
        Version: int64
        Sources: Map<ModuleId, SourceFile>
        /// The digest of each source the compiler has, so a project read can reuse an unchanged file.
        Digests: Map<ModuleId, string>
        /// A file's size, last-write time and digest, so a project check reads only files that changed. Only files at
        /// least two seconds old are remembered, so a just-written file is read again next time.
        Files: Map<string, FileStamp>
        CurrentCatalog: Bootstrap.Catalog
        Library: Library.Library
        BuildCache: Build.Cache
        Loaded: Incremental.Loaded option
    }

type Failure = { Code: string; Message: string }
exception Refused of Failure

let private refuse code message =
    raise (Refused { Code = code; Message = message })

let private dotted (name: string list) = String.Join(".", name)

let digest (text: string) =
    Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))

let private withoutTrailingSeparators (path: string) =
    path.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar)

/// Reads the application's sources again, reading only files whose size or last-write time changed. A file is remembered
/// only once it is at least two seconds old, so a just-written file is always read.
let private projectSources (state: State) (root: string) : SourceFile list * Map<string, FileStamp> =
    let folder = Path.Combine(root, "src")

    if not (Directory.Exists folder) then
        [], state.Files
    else
        let mutable files = state.Files

        let remember (path: string) (info: FileInfo) (text: string) =
            if DateTime.UtcNow - info.LastWriteTimeUtc >= TimeSpan.FromSeconds 2. then
                files <-
                    files.Add(
                        path,
                        { Size = info.Length
                          LastWriteTicks = info.LastWriteTimeUtc.Ticks
                          Digest = digest text }
                    )
            else
                files <- files.Remove path

        let sources =
            [ for path in
                  Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
                  |> Array.sortWith (fun a b -> String.CompareOrdinal(a, b)) do
                  let relative = Path.GetRelativePath(folder, path).Replace('\\', '/')
                  let sourcePath = "src/" + relative

                  let id =
                      { Package = Project.package
                        Name = relative.Substring(0, relative.Length - 4).Split '/' |> List.ofArray }

                  let info = FileInfo path

                  let read () =
                      let text = File.ReadAllText path
                      remember path info text

                      { Id = id
                        Path = sourcePath
                        Text = text }

                  match Map.tryFind path state.Files with
                  | Some stamp when stamp.Size = info.Length && stamp.LastWriteTicks = info.LastWriteTimeUtc.Ticks ->
                      match Map.tryFind id state.Sources with
                      | Some source when source.Path = sourcePath && state.Digests[id] = stamp.Digest -> source
                      | _ -> read ()
                  | _ -> read () ]

        sources, files

/// Reads the compiler's own project. The request must carry the full path; a relative one would be resolved in the
/// compiler's folder, not the client's, so it is refused. A trailing separator does not make two folders different.
let private readProject (state: State) (asked: string) : SourceFile list * Map<string, FileStamp> =
    if not (Path.IsPathFullyQualified asked) then
        refuse "S005" $"A project must be a full path; found {asked}."

    let asked = withoutTrailingSeparators asked
    let served = withoutTrailingSeparators state.Project

    if asked <> served then
        refuse "S005" $"This compiler serves {served}; it cannot check {asked}."

    let sources, files =
        try
            projectSources state served
        with
        | :? UnauthorizedAccessException
        | :? IOException as problem -> refuse "S005" problem.Message

    if sources.IsEmpty then
        let src = Path.Combine(served, "src")
        refuse "S005" $"There are no Elm files under {src}."

    sources, files

/// The edits that bring the compiler's sources in line with these files.
let private editsFor (state: State) (sources: SourceFile list) : Session.Edit list =
    let wanted = sources |> List.map _.Id |> Set.ofList

    [ for KeyValue(id, _) in state.Sources do
          if not (wanted.Contains id) then
              Session.Remove id
      for source in sources do
          if Map.tryFind source.Id state.Sources <> Some source then
              Session.Replace source ]

/// Applies edits to what the compiler keeps by module.
let private applyEdits
    (sources: Map<ModuleId, SourceFile>)
    (digests: Map<ModuleId, string>)
    (edits: Session.Edit list)
    =
    ((sources, digests), edits)
    ||> List.fold (fun (sources, digests) edit ->
        match edit with
        | Session.Replace source -> sources.Add(source.Id, source), digests.Add(source.Id, digest source.Text)
        | Session.Remove id -> sources.Remove id, digests.Remove id
        | Session.Reconfigure _ -> sources, digests)

/// Brings the state forward one version with these edits, and an optional reloaded catalog.
let private step (state: State) (edits: Session.Edit list) (reload: Bootstrap.Catalog option) : State * Session.Reply =
    let catalog, reloadEdits =
        match reload with
        | Some catalog -> catalog, [ Session.Reconfigure catalog ]
        | None -> state.CurrentCatalog, []

    let version = state.Version + 1L
    let snapshot, reply = Session.update version (reloadEdits @ edits) state.Snapshot
    let sources, digests = applyEdits state.Sources state.Digests edits

    { state with
        Snapshot = snapshot
        Version = version
        Sources = sources
        Digests = digests
        CurrentCatalog = catalog },
    reply

let private write (fill: Utf8JsonWriter -> unit) =
    use stream = new MemoryStream()
    // The usual encoder is for text inside a web page, and turns the arrow of every function type into an escape.
    (use writer = new Utf8JsonWriter(stream, Json.writer)
     writer.WriteStartObject()
     writer.WriteNumber("protocol", 1)
     fill writer
     writer.WriteEndObject())

    Encoding.UTF8.GetString(stream.GetBuffer(), 0, int stream.Length)

let private failure (problem: Failure) =
    write (fun writer ->
        writer.WriteStartObject "requestError"
        writer.WriteString("code", problem.Code)
        writer.WriteString("message", problem.Message)
        writer.WriteEndObject())

let private answer
    (withText: bool)
    (sources: Map<ModuleId, SourceFile>)
    (reply: Session.Reply)
    (built: (Build.Work * bool * string list) option)
    =
    let lineAt = Diagnostics.lineAt (sources |> Map.toList |> List.map snd)

    let notices =
        Conditions.notices (sources.Values |> Seq.map (fun source -> source.Path, source.Text))

    write (fun writer ->
        writer.WriteNumber("version", reply.Version)

        if not notices.IsEmpty then
            writer.WriteStartArray "notices"

            for notice in notices do
                writer.WriteStringValue notice

            writer.WriteEndArray()

        writer.WritePropertyName "diagnostics"
        writer.WriteRawValue(Diagnostics.jsonArray lineAt reply.Diagnostics, skipInputValidation = true)
        // The application's modules that this edit reached. The others are as they were.
        writer.WriteStartArray "types"

        for id in reply.Statistics.Inferred do
            match Map.tryFind id reply.Interfaces with
            | Some contract when id.Package = Project.package ->
                for KeyValue(name, info) in contract.Values do
                    writer.WriteStringValue $"{dotted id.Name}.{name} : {TypeText.scheme info.Scheme}"
            | _ -> ()

        writer.WriteEndArray()
        writer.WriteStartObject "work"

        for stage, ids in
            [ "parsed", reply.Statistics.Parsed
              "resolved", reply.Statistics.Resolved
              "inferred", reply.Statistics.Inferred
              "coverage", reply.Statistics.Coverage ] do
            writer.WriteStartArray stage

            for id in ids do
                writer.WriteStringValue(dotted id.Name)

            writer.WriteEndArray()

        match built with
        | Some(work, _, _) ->
            for stage, ids in [ "lowered", work.Lowered; "compiled", work.Compiled ] do
                writer.WriteStartArray stage

                for id in ids do
                    writer.WriteStringValue(dotted id.Name)

                writer.WriteEndArray()
        | None -> ()

        writer.WriteEndObject()

        if withText then
            writer.WriteString(
                "text",
                (if notices.IsEmpty then
                     ""
                 else
                     String.concat "\n" notices + "\n")
                + Diagnostics.text reply.Diagnostics
            )

        match built with
        | Some(_, loaded, errors) ->
            writer.WriteStartObject "build"
            writer.WriteBoolean("loaded", loaded)
            writer.WriteStartArray "errors"

            for error in errors do
                writer.WriteStringValue error

            writer.WriteEndArray()
            writer.WriteEndObject()
        | None -> ())

let private status state =
    write (fun writer ->
        writer.WriteNumber("version", state.Version)
        writer.WriteStartArray "sources"

        for KeyValue(id, source) in state.Sources do
            writer.WriteStartObject()
            writer.WriteString("package", id.Package)
            writer.WriteString("module", dotted id.Name)
            writer.WriteString("path", source.Path)
            writer.WriteEndObject()

        writer.WriteEndArray())

let private property (element: JsonElement) (name: string) kind =
    match element.TryGetProperty name with
    | true, value when List.contains value.ValueKind kind -> value
    | _ -> refuse "S001" "Invalid JSON."

let private text element name =
    let value = property element name [ JsonValueKind.String ]
    // Half of a surrogate pair is valid JSON, but is not text.
    try
        value.GetString()
    with :? InvalidOperationException ->
        refuse "S001" "Invalid JSON."

let private identity element : ModuleId =
    if text element "package" <> Project.package then
        refuse "S001" "Invalid JSON."

    { Package = Project.package
      Name = List.ofArray ((text element "module").Split '.') }

/// The state before anything has been asked, with the libraries already checked. `project` is the one folder it serves.
let startWith
    (project: string)
    (assemblies: Reflection.Assembly list)
    (catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>)
    : Result<State, Diagnostic list> =
    catalog ()
    |> Result.bind (fun found ->
        let snapshot, reply = Session.update 0L [] (Session.empty found)

        if reply.Diagnostics.IsEmpty then
            Ok
                { Project = withoutTrailingSeparators (Path.GetFullPath project)
                  Catalog = catalog
                  Snapshot = snapshot
                  Version = 0L
                  Sources = Map.empty
                  Digests = Map.empty
                  Files = Map.empty
                  CurrentCatalog = found
                  Library = Library.load assemblies
                  BuildCache = Build.empty
                  Loaded = None }
        else
            Error reply.Diagnostics)

let start project catalog =
    startWith project [ typeof<Termacy.Elm.Core.Order>.Assembly ] catalog

let private compile (withText: bool) (state: State) (reply: Session.Reply) name main roots =
    let noWork: Build.Work = { Lowered = []; Compiled = [] }

    let answer work loaded errors =
        state, answer withText state.Sources reply (Some(work, loaded, errors))

    let find (qualified: string) =
        let at = qualified.LastIndexOf '.'

        if at < 1 || at = qualified.Length - 1 then
            Error $"There is no definition {qualified}."
        else
            let home = qualified.Substring(0, at).Split '.' |> List.ofArray

            match
                state.Sources
                |> Map.toSeq
                |> Seq.tryPick (fun (id, _) -> if id.Name = home then Some id else None)
            with
            | Some id ->
                Ok
                    { Module = id
                      Name = qualified.Substring(at + 1) }
            | None -> Error $"There is no definition {qualified}."

    let targets =
        match main, roots with
        | Some main, _ -> find main |> Result.map (fun main -> [], Some main)
        | None, Some roots ->
            (Ok [], roots)
            ||> List.fold (fun found root ->
                match found, find root with
                | Ok found, Ok root -> Ok(found @ [ root ])
                | Error error, _
                | _, Error error -> Error error)
            |> Result.map (fun roots -> roots, None)
        | None, None ->
            Ok(
                [ for KeyValue(id, _) in state.Sources do
                      match Map.tryFind id reply.Interfaces with
                      | Some contract ->
                          for KeyValue(_, info) in contract.Values do
                              if info.Kind = ValueKind.Definition then
                                  info.Name
                      | None -> () ],
                None
            )

    if not reply.Diagnostics.IsEmpty then
        answer noWork false []
    else
        match targets with
        | Error problem -> answer noWork false [ problem ]
        | Ok(roots, main) ->
            match
                Build.incremental
                    name
                    state.Library
                    state.CurrentCatalog
                    state.Snapshot
                    reply.Interfaces
                    roots
                    main
                    state.BuildCache
                    false
            with
            | Error problems -> answer noWork false problems
            | Ok(cache, bundle, work) ->
                let loaded =
                    match state.Loaded with
                    | Some previous -> Incremental.replace previous bundle
                    | None -> Incremental.load bundle

                try
                    loaded.Image.Start()

                    { state with
                        BuildCache = cache
                        Loaded = Some loaded },
                    snd (answer work true [])
                with :? Termacy.Elm.ElmFault as problem ->
                    (loaded :> IDisposable).Dispose()
                    { state with BuildCache = cache }, snd (answer work false [ problem.Message ])

/// The build's name, main and roots, read from a request.
let private buildTargets (root: JsonElement) : string * string option * string list option =
    let name = text root "name"

    if
        not (Text.RegularExpressions.Regex.IsMatch(name, "^[A-Za-z_][A-Za-z0-9_.-]*$"))
        || name.StartsWith("Elm.", StringComparison.Ordinal)
    then
        refuse "S001" "Invalid JSON."

    let main = property root "main" [ JsonValueKind.Null; JsonValueKind.String ]

    let main =
        if main.ValueKind = JsonValueKind.Null then
            None
        else
            Some(text root "main")

    let roots = property root "roots" [ JsonValueKind.Null; JsonValueKind.Array ]

    let roots =
        if roots.ValueKind = JsonValueKind.Null then
            None
        else
            Some
                [ for item in roots.EnumerateArray() do
                      if item.ValueKind <> JsonValueKind.String then
                          refuse "S001" "Invalid JSON."

                      yield item.GetString() ]

    name, main, roots

/// Answers one request. A request that is refused leaves the state exactly as it was.
let handle (state: State) (line: string) : State * string =
    try
        use document =
            try
                JsonDocument.Parse line
            with :? JsonException ->
                refuse "S001" "Invalid JSON."

        let root = document.RootElement

        if root.ValueKind <> JsonValueKind.Object then
            refuse "S001" "Invalid JSON."

        match (property root "protocol" [ JsonValueKind.Number ]).TryGetInt32() with
        | true, 1 -> ()
        | _ -> refuse "S002" "Unsupported protocol version."

        match text root "op" with
        | "status" -> state, status state
        | "check" ->
            let sources, files = readProject state (text root "project")
            let edits = editsFor state sources
            let next, reply = step state edits None
            let next = { next with Files = files }
            next, answer true next.Sources reply None
        | "buildProject" ->
            let sources, files = readProject state (text root "project")
            let edits = editsFor state sources
            let next, reply = step state edits None
            let next = { next with Files = files }
            let name, main, roots = buildTargets root
            compile true next reply name main roots
        | "edit"
        | "build" as operation ->
            match (property root "version" [ JsonValueKind.Number ]).TryGetInt64() with
            | true, version when version = state.Version + 1L -> ()
            | _ -> refuse "S003" "Stale version."

            let edits =
                [ for item in (property root "edits" [ JsonValueKind.Array ]).EnumerateArray() do
                      if item.ValueKind <> JsonValueKind.Object then
                          refuse "S001" "Invalid JSON."

                      match text item "op" with
                      | "replace" ->
                          Session.Replace
                              { Id = identity item
                                Path = text item "path"
                                Text = text item "text" }
                      | "remove" -> Session.Remove(identity item)
                      | _ -> refuse "S001" "Invalid JSON." ]

            let configuration =
                if operation = "build" then
                    Some(buildTargets root)
                else
                    None

            let reload =
                if (property root "reloadCatalog" [ JsonValueKind.True; JsonValueKind.False ]).GetBoolean() then
                    match state.Catalog() with
                    | Ok catalog -> Some catalog
                    | Error problems -> refuse "S004" (Diagnostics.text problems)
                else
                    None

            let next, reply = step state edits reload

            match configuration with
            | None -> next, answer false next.Sources reply None
            | Some(name, main, roots) -> compile false next reply name main roots
        | _ -> refuse "S001" "Invalid JSON."
    with Refused problem ->
        state, failure problem

/// Reads diagnostics back from a reply.
let diagnostics (items: JsonElement) : Diagnostic list =
    let text (item: JsonElement) (name: string) = item.GetProperty(name).GetString()

    let range (item: JsonElement) : SourceRange =
        let position (name: string) =
            let found = item.GetProperty("range").GetProperty name
            let number (name: string) = found.GetProperty(name).GetInt32()

            { Offset = number "offset"
              Line = number "line"
              Column = number "column" }

        { Start = position "start"
          End = position "end" }

    [ for item in items.EnumerateArray() do
          { Id = text item "id"
            Code = text item "code"
            Path = text item "path"
            Range = range item
            Expected = text item "expected"
            Found = text item "found"
            Hint = text item "hint"
            Related =
              [ for related in item.GetProperty("related").EnumerateArray() ->
                    { Path = text related "path"
                      Range = range related
                      Message = text related "message"
                      Origin = None } ] } ]

/// The request that replaces the compiler's modules with these, removing what is not among them.
let private request operation (version: int64) (had: Set<ModuleId>) (sources: SourceFile list) configure : string =
    let wanted = sources |> List.map _.Id |> Set.ofList

    write (fun writer ->
        writer.WriteString("op", (operation: string))
        writer.WriteNumber("version", version)
        writer.WriteBoolean("reloadCatalog", false)
        writer.WriteStartArray "edits"

        let item op (id: ModuleId) rest =
            writer.WriteStartObject()
            writer.WriteString("op", (op: string))
            writer.WriteString("package", id.Package)
            writer.WriteString("module", dotted id.Name)
            rest ()
            writer.WriteEndObject()

        for id in had do
            if not (wanted.Contains id) then
                item "remove" id ignore

        for source in sources do
            item "replace" source.Id (fun () ->
                writer.WriteString("path", source.Path)
                writer.WriteString("text", source.Text))

        writer.WriteEndArray()
        configure writer)

let edit version had sources =
    request "edit" version had sources ignore

/// Checks, builds and loads one version in the resident compiler.
let build version had sources name (main: string option) (roots: string list option) =
    request "build" version had sources (fun writer ->
        writer.WriteString("name", (name: string))

        match main with
        | Some main -> writer.WriteString("main", main)
        | None -> writer.WriteNull "main"

        match roots with
        | None -> writer.WriteNull "roots"
        | Some roots ->
            writer.WriteStartArray "roots"

            for root in roots do
                writer.WriteStringValue root

            writer.WriteEndArray())
