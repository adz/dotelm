/// The conversation with a running compiler: one JSON request on a line, one JSON reply on a line.
module Termacy.Elm.Cli.Protocol

open System
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

type State =
    { Catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>
      Snapshot: Session.Snapshot; Version: int64; Sources: Map<ModuleId, SourceFile> }

type Failure = { Code: string; Message: string }
exception Refused of Failure

let private refuse code message = raise (Refused { Code = code; Message = message })
let private dotted (name: string list) = String.Join(".", name)
let digest (text: string) = Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))

let private write (fill: Utf8JsonWriter -> unit) =
    use stream = new MemoryStream()
    // The usual encoder is for text inside a web page, and turns the arrow of every function type into an escape.
    (use writer = new Utf8JsonWriter(stream, JsonWriterOptions(Encoder = Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping))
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

let private answer (sources: Map<ModuleId, SourceFile>) (reply: Session.Reply) =
    let lineAt = Diagnostics.lineAt (sources |> Map.toList |> List.map snd)
    write (fun writer ->
        writer.WriteNumber("version", reply.Version)
        writer.WritePropertyName "diagnostics"
        writer.WriteRawValue(Diagnostics.jsonArray lineAt reply.Diagnostics, skipInputValidation = true)
        // The application's modules that this edit reached. The others are as they were.
        writer.WriteStartArray "types"
        for id in reply.Statistics.Inferred do
            match Map.tryFind id reply.Interfaces with
            | Some contract when id.Package = Project.package ->
                for KeyValue(name, info) in contract.Values do writer.WriteStringValue $"{dotted id.Name}.{name} : {TypeText.scheme info.Scheme}"
            | _ -> ()
        writer.WriteEndArray()
        writer.WriteStartObject "work"
        for stage, ids in
            [ "parsed", reply.Statistics.Parsed; "resolved", reply.Statistics.Resolved
              "inferred", reply.Statistics.Inferred; "coverage", reply.Statistics.Coverage ] do
            writer.WriteStartArray stage
            for id in ids do writer.WriteStringValue(dotted id.Name)
            writer.WriteEndArray()
        writer.WriteEndObject())

let private status state =
    write (fun writer ->
        writer.WriteNumber("version", state.Version)
        writer.WriteStartArray "sources"
        for KeyValue(id, source) in state.Sources do
            writer.WriteStartObject()
            writer.WriteString("package", id.Package)
            writer.WriteString("module", dotted id.Name)
            writer.WriteString("path", source.Path)
            writer.WriteString("digest", digest source.Text)
            writer.WriteEndObject()
        writer.WriteEndArray())

let private property (element: JsonElement) (name: string) kind =
    match element.TryGetProperty name with
    | true, value when List.contains value.ValueKind kind -> value
    | _ -> refuse "Q001" "Invalid JSON."
let private text element name =
    let value = property element name [ JsonValueKind.String ]
    // Half of a surrogate pair is valid JSON, but is not text.
    try value.GetString() with :? InvalidOperationException -> refuse "Q001" "Invalid JSON."
let private identity element : ModuleId =
    if text element "package" <> Project.package then refuse "Q001" "Invalid JSON."
    { Package = Project.package; Name = List.ofArray ((text element "module").Split '.') }

/// The state before anything has been asked, with the libraries already checked.
let start (catalog: unit -> Result<Bootstrap.Catalog, Diagnostic list>) : Result<State, Diagnostic list> =
    catalog () |> Result.bind (fun found ->
        let snapshot, reply = Session.update 0L [] (Session.empty found)
        if reply.Diagnostics.IsEmpty then Ok { Catalog = catalog; Snapshot = snapshot; Version = 0L; Sources = Map.empty }
        else Error reply.Diagnostics)

/// Answers one request. A request that is refused leaves the state exactly as it was.
let handle (state: State) (line: string) : State * string =
    try
        use document = try JsonDocument.Parse line with :? JsonException -> refuse "Q001" "Invalid JSON."
        let root = document.RootElement
        if root.ValueKind <> JsonValueKind.Object then refuse "Q001" "Invalid JSON."
        match (property root "protocol" [ JsonValueKind.Number ]).TryGetInt32() with
        | true, 1 -> ()
        | _ -> refuse "Q002" "Unsupported protocol version."
        match text root "op" with
        | "status" -> state, status state
        | "edit" ->
            match (property root "version" [ JsonValueKind.Number ]).TryGetInt64() with
            | true, version when version = state.Version + 1L -> ()
            | _ -> refuse "Q003" "Stale version."
            let edits =
                [ for item in (property root "edits" [ JsonValueKind.Array ]).EnumerateArray() do
                    if item.ValueKind <> JsonValueKind.Object then refuse "Q001" "Invalid JSON."
                    match text item "op" with
                    | "replace" -> Session.Replace { Id = identity item; Path = text item "path"; Text = text item "text" }
                    | "remove" -> Session.Remove(identity item)
                    | _ -> refuse "Q001" "Invalid JSON." ]
            let reload =
                if (property root "reloadCatalog" [ JsonValueKind.True; JsonValueKind.False ]).GetBoolean() then
                    match state.Catalog() with
                    | Ok catalog -> [ Session.Reconfigure catalog ]
                    | Error problems -> refuse "Q004" (Diagnostics.text problems)
                else []
            let version = state.Version + 1L
            let snapshot, reply = Session.update version (reload @ edits) state.Snapshot
            let sources =
                (state.Sources, edits) ||> List.fold (fun sources edit ->
                    match edit with
                    | Session.Replace source -> sources.Add(source.Id, source)
                    | Session.Remove id -> sources.Remove id
                    | Session.Reconfigure _ -> sources)
            { state with Snapshot = snapshot; Version = version; Sources = sources }, answer sources reply
        | _ -> refuse "Q001" "Invalid JSON."
    with Refused problem -> state, failure problem

/// Reads diagnostics back from a reply.
let diagnostics (items: JsonElement) : Diagnostic list =
    let text (item: JsonElement) (name: string) = item.GetProperty(name).GetString()
    let range (item: JsonElement) : SourceRange =
        let position (name: string) =
            let found = item.GetProperty("range").GetProperty name
            let number (name: string) = found.GetProperty(name).GetInt32()
            { Offset = number "offset"; Line = number "line"; Column = number "column" }
        { Start = position "start"; End = position "end" }
    [ for item in items.EnumerateArray() do
        { Id = text item "id"; Code = text item "code"; Path = text item "path"; Range = range item
          Expected = text item "expected"; Found = text item "found"; Hint = text item "hint"
          Related =
            [ for related in item.GetProperty("related").EnumerateArray() ->
                { Path = text related "path"; Range = range related; Message = text related "message"; Origin = None } ] } ]

/// The request that turns the sources a compiler has, by digest, into these.
let edit (version: int64) (had: Map<ModuleId, string * string>) (sources: SourceFile list) : string =
    let wanted = sources |> List.map _.Id |> Set.ofList
    write (fun writer ->
        writer.WriteString("op", "edit")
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
        for KeyValue(id, _) in had do if not (wanted.Contains id) then item "remove" id ignore
        for source in sources do
            if Map.tryFind source.Id had <> Some(source.Path, digest source.Text) then
                item "replace" source.Id (fun () ->
                    writer.WriteString("path", source.Path)
                    writer.WriteString("text", source.Text))
        writer.WriteEndArray())
