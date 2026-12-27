/// The conversation with a running compiler: one JSON request on a line, one JSON reply on a line.
module DotElm.Cli.Protocol

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Runtime.Loader
open System.Text
open System.Text.Json
open DotElm
open DotElm.Cli.Sources
open Axial
open DotElm.Cli.Host

/// The program of one build, in a context that can be unloaded when a later build replaces it.
type Loaded(context: AssemblyLoadContext, assembly: Reflection.Assembly, image: DotElm.ElmImage) =
    member _.Assembly = assembly
    member _.Image = image
    interface IDisposable with
        member _.Dispose() = context.Unload()

type State = {
    /// The project the compiler was started with, as a full path. It serves this folder and no other.
    Project: string
    Library: Native.Own
    Reload: unit -> Result<Native.Own, Diagnostic list>
    Files: Project.Reader
    Sources: Map<ModuleId, SourceFile>
    Version: int64
    Loaded: Loaded option
}

type Failure = { Code: string; Message: string }
exception Refused of Failure

let private refuse code message = raise (Refused { Code = code; Message = message })
let private dotted (name: string list) = String.Join(".", name)
let private withoutTrailingSeparators (path: string) =
    path.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar)

/// Reads the compiler's own project. The request must carry the full path; a relative one would be resolved in the
/// compiler's folder, not the client's, so it is refused. A trailing separator does not make two folders different.
let private readProject (state: State) (asked: string) : SourceFile list =
    if not (Path.IsPathFullyQualified asked) then refuse "S005" $"A project must be a full path; found {asked}."
    let asked = withoutTrailingSeparators asked
    let served = withoutTrailingSeparators state.Project
    if asked <> served then refuse "S005" $"This compiler serves {served}; it cannot check {asked}."
    let sources =
        match state.Files.Read() |> Host.run with
        | Ok sources -> sources
        | Error problem -> refuse "S005" (string problem)
    if sources.IsEmpty then
        let src = Path.Combine(served, "src")
        refuse "S005" $"There are no Elm files under {src}."
    sources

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
    (version: int64)
    (notices: string list)
    (diagnostics: Diagnostic list)
    (types: string list)
    (built: (bool * string list) option)
    =
    let lineAt = Diagnostics.lineAt (sources |> Map.toSeq |> Seq.map snd |> List.ofSeq)
    write (fun writer ->
        writer.WriteNumber("version", version)
        if not notices.IsEmpty then
            writer.WriteStartArray "notices"
            for notice in notices do
                writer.WriteStringValue notice
            writer.WriteEndArray()
        writer.WritePropertyName "diagnostics"
        writer.WriteRawValue(Diagnostics.jsonArray lineAt diagnostics, skipInputValidation = true)
        writer.WriteStartArray "types"
        for item in types do
            writer.WriteStringValue item
        writer.WriteEndArray()
        if withText then
            writer.WriteString(
                "text",
                (if notices.IsEmpty then "" else String.concat "\n" notices + "\n") + Diagnostics.text diagnostics
            )
        match built with
        | Some(loaded, errors) ->
            writer.WriteStartObject "build"
            writer.WriteBoolean("loaded", loaded)
            writer.WriteStartArray "errors"
            for error in errors do
                writer.WriteStringValue error
            writer.WriteEndArray()
            writer.WriteEndObject()
        | None -> ())

let private status (state: State) =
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

let private memoryProject (state: State) = Path.Combine(state.Project, ".dotelm-protocol")

let private sourceTexts (sources: Map<ModuleId, SourceFile>) = [
    for KeyValue(_, source) in sources -> source.Path, source.Text
]

/// What the compiler says after an edit, from one check of the project.
type private Said = { Errors: Diagnostic list; Notices: string list; Types: string list }

let private readSaid (json: string) : Said =
    use document = JsonDocument.Parse json
    let texts (name: string) = [
        for item in document.RootElement.GetProperty(name).EnumerateArray() -> item.GetString()
    ]
    {
        Errors = document.RootElement.GetProperty("errors").GetString() |> Told.read
        Notices = texts "notices"
        Types = texts "types"
    }

let private asked (state: State) (library: Native.Own) (sources: Map<ModuleId, SourceFile>) (touched: Set<ModuleId>) =
    let changed = [
        for KeyValue(id, source) in sources do
            if touched.Contains id then source.Path
    ]
    let wanted =
        // A command line has room for only so many paths.
        if changed.Length = sources.Count then
            "service --all-types"
        else
            "service" :: List.map (fun (path: string) -> path.Replace(" ", "%20")) changed |> String.concat " "
    Native.said (memoryProject state) library Project.Part.Program (sourceTexts sources) wanted
    // A library that is wrong is told as its errors are, in place of the answer.
    |> Flow.map (fun text ->
        if text.StartsWith '{' then readSaid text else { Errors = Told.read text; Notices = []; Types = [] })

let private changedIds (previous: Map<ModuleId, SourceFile>) (next: Map<ModuleId, SourceFile>) : Set<ModuleId> =
    next
    |> Map.toSeq
    |> Seq.choose (fun (id, source) ->
        match Map.tryFind id previous with
        | Some before when before = source -> None
        | _ -> Some id)
    |> Set.ofSeq

let private startImage (bytes: byte array) : Result<Loaded, string> =
    let context = new AssemblyLoadContext("dotelm-protocol", true)
    let stream = new MemoryStream(bytes, false)
    let assembly = context.LoadFromStream stream
    let image = Activator.CreateInstance(assembly.GetType("Image", true)) :?> DotElm.ElmImage
    let loaded = new Loaded(context, assembly, image)
    try
        image.Start()
        Ok loaded
    with :? DotElm.ElmFault as fault ->
        (loaded :> IDisposable).Dispose()
        Error fault.Message

let private checkReply
    (withText: bool)
    (state: State)
    (library: Native.Own)
    (sources: Map<ModuleId, SourceFile>)
    (version: int64)
    (touched: Set<ModuleId>)
    =
    match asked state library sources touched |> Host.run with
    | Ok said -> answer withText sources version said.Notices said.Errors said.Types None
    | Error reason -> refuse "S004" (reason.Trim())

let private buildReply
    (withText: bool)
    (state: State)
    (library: Native.Own)
    (sources: Map<ModuleId, SourceFile>)
    (version: int64)
    (touched: Set<ModuleId>)
    (name: string)
    =
    let next = { state with Library = library; Sources = sources; Version = version }
    let sourceList = sources |> Map.toSeq |> Seq.map snd |> List.ofSeq
    // The compiler makes the program while it tells of the sources, because most edits have no errors.
    let building =
        Flow.sync (fun () ->
            try
                Ok(Assembled.withTexts name (memoryProject state) library sourceList (sourceTexts sources))
            with
            | Host.GivenUp _
            | Host.Mistaken _ as problem -> Error problem)
    let said, built =
        match Flow.zipPar (asked state library sources touched) building |> Host.run with
        | Ok both -> both
        | Error reason -> refuse "S004" (reason.Trim())
    let notLoaded errors types problems =
        next, answer withText sources version said.Notices errors types (Some(false, problems))
    match said.Errors, built with
    | _ :: _, _ -> notLoaded said.Errors [] []
    | [], Error problem -> raise problem
    | [], Ok(Error errors) -> notLoaded errors [] []
    | [], Ok(Ok bytes) ->
        match startImage bytes with
        | Ok loaded ->
            let reply = answer withText sources version said.Notices [] said.Types (Some(true, []))
            { next with Loaded = Some loaded }, reply
        | Error message -> notLoaded [] said.Types [ message ]

let private reloadLibrary (state: State) =
    match state.Reload() with
    | Ok library -> library
    | Error problems -> refuse "S004" (Diagnostics.text problems)

type private Edit =
    | Replace of ModuleId * string * string
    | Remove of ModuleId

let private applyEdit (sources: Map<ModuleId, SourceFile>) edit =
    match edit with
    | Replace(id, path, text) -> sources.Add(id, { Id = id; Path = path; Text = text })
    | Remove id -> sources.Remove id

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
    if text element "package" <> Project.package then refuse "S001" "Invalid JSON."
    { Package = Project.package; Name = List.ofArray ((text element "module").Split '.') }

let private buildTargets (root: JsonElement) : string * string option * string list option =
    let name = text root "name"
    if
        not (Text.RegularExpressions.Regex.IsMatch(name, "^[A-Za-z_][A-Za-z0-9_.-]*$"))
        || name.StartsWith("Elm.", StringComparison.Ordinal)
    then
        refuse "S001" "Invalid JSON."
    let main = property root "main" [ JsonValueKind.Null; JsonValueKind.String ]
    let main = if main.ValueKind = JsonValueKind.Null then None else Some(text root "main")
    let roots = property root "roots" [ JsonValueKind.Null; JsonValueKind.Array ]
    let roots =
        if roots.ValueKind = JsonValueKind.Null then
            None
        else
            Some [
                for item in roots.EnumerateArray() do
                    if item.ValueKind <> JsonValueKind.String then refuse "S001" "Invalid JSON."
                    yield item.GetString()
            ]
    name, main, roots

let private readEdits (root: JsonElement) : Edit list = [
    for item in (property root "edits" [ JsonValueKind.Array ]).EnumerateArray() do
        if item.ValueKind <> JsonValueKind.Object then refuse "S001" "Invalid JSON."
        match text item "op" with
        | "replace" -> Replace(identity item, text item "path", text item "text")
        | "remove" -> Remove(identity item)
        | _ -> refuse "S001" "Invalid JSON."
]

/// The state before anything has been asked. `project` is the one folder it serves.
let startWith
    (project: string)
    (library: Native.Own)
    (reload: unit -> Result<Native.Own, Diagnostic list>)
    : Result<State, Diagnostic list> =
    let project = withoutTrailingSeparators (Path.GetFullPath project)
    Ok {
        Project = project
        Library = library
        Reload = reload
        Files = Project.sourcesReader project
        Sources = Map.empty
        Version = 0L
        Loaded = None
    }

let start (project: string) (library: Native.Own) : Result<State, Diagnostic list> =
    startWith project library (fun () -> Ok library)

/// Answers one request. A request that is refused leaves the state exactly as it was.
let handle (state: State) (line: string) : State * string =
    try
        use document =
            try
                JsonDocument.Parse line
            with :? JsonException ->
                refuse "S001" "Invalid JSON."
        let root = document.RootElement
        if root.ValueKind <> JsonValueKind.Object then refuse "S001" "Invalid JSON."
        match (property root "protocol" [ JsonValueKind.Number ]).TryGetInt32() with
        | true, 1 -> ()
        | _ -> refuse "S002" "Unsupported protocol version."
        match text root "op" with
        | "status" -> state, status state
        | "check" ->
            let sources = readProject state (text root "project")
            let nextSources = sources |> List.map (fun source -> source.Id, source) |> Map.ofList
            let version = state.Version + 1L
            let touched = changedIds state.Sources nextSources
            let reply = checkReply true state state.Library nextSources version touched
            { state with Sources = nextSources; Version = version }, reply
        | "buildProject" ->
            let sources = readProject state (text root "project")
            let nextSources = sources |> List.map (fun source -> source.Id, source) |> Map.ofList
            let version = state.Version + 1L
            let touched = changedIds state.Sources nextSources
            let name, _, _ = buildTargets root
            let next, reply = buildReply true state state.Library nextSources version touched name
            next, reply
        | "edit"
        | "build" as operation ->
            match (property root "version" [ JsonValueKind.Number ]).TryGetInt64() with
            | true, version when version = state.Version + 1L -> ()
            | _ -> refuse "S003" "Stale version."
            let version = state.Version + 1L
            let edits = readEdits root
            let reload = (property root "reloadCatalog" [ JsonValueKind.True; JsonValueKind.False ]).GetBoolean()
            let library = if reload then reloadLibrary state else state.Library
            let nextSources = List.fold applyEdit state.Sources edits
            let touched = changedIds state.Sources nextSources
            match operation with
            | "edit" ->
                let reply = checkReply false state library nextSources version touched
                { state with Library = library; Sources = nextSources; Version = version }, reply
            | _ ->
                let name, _, _ = buildTargets root
                buildReply false state library nextSources version touched name
        | _ -> refuse "S001" "Invalid JSON."
    with
    | Refused problem -> state, failure problem
    // Whoever asked hears why there is no answer. Without this the connection would only close.
    | Host.GivenUp reason
    | Host.Mistaken reason -> state, failure { Code = "S004"; Message = reason.Trim() }
    | error -> state, failure { Code = "S004"; Message = "The compiler failed: " + error.Message }

/// Reads diagnostics back from a reply.
let diagnostics (items: JsonElement) : Diagnostic list =
    let text (item: JsonElement) (name: string) = item.GetProperty(name).GetString()
    let range (item: JsonElement) : SourceRange =
        let position (name: string) =
            let found = item.GetProperty("range").GetProperty name
            let number (name: string) = found.GetProperty(name).GetInt32()
            { Offset = number "offset"; Line = number "line"; Column = number "column" }
        { Start = position "start"; End = position "end" }
    [
        for item in items.EnumerateArray() do
            {
                Id = text item "id"
                Code = text item "code"
                Path = text item "path"
                Range = range item
                Expected = text item "expected"
                Found = text item "found"
                Hint = text item "hint"
                Related = [
                    for related in item.GetProperty("related").EnumerateArray() ->
                        { Path = text related "path"; Range = range related; Message = text related "message" }
                ]
            }
    ]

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
            if not (wanted.Contains id) then item "remove" id ignore
        for source in sources do
            item "replace" source.Id (fun () ->
                writer.WriteString("path", source.Path)
                writer.WriteString("text", source.Text))
        writer.WriteEndArray()
        configure writer)

let edit version had sources = request "edit" version had sources ignore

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
