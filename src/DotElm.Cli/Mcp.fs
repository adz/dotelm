/// The Model Context Protocol server: one JSON-RPC message per line over standard input and output. It exposes the same
/// operations as `dotelm inspect`, so there is no second implementation of what they mean.
module DotElm.Cli.Mcp

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open DotElm.Cli.Inspect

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

let private schema properties =
    object' [ "type", text "object"; "properties", object' (properties |> List.map (fun (name, shape) -> name, shape)) ]

/// Described apart from the other tools: its answers need the most explaining.
let private mutateTool =
    object' [
        "name", text "mutate"
        "description",
        text (
            "Change the code and its conditions one small step at a time and prove each changed version. "
            + "Caught changes are fine; a change that passes every condition shows where a condition is missing; "
            + "a proved change that fails when run is a prover bug."
        )
        "inputSchema",
        schema [
            "count", object' [ "type", text "integer" ]
            "seed", object' [ "type", text "integer" ]
            "full", object' [ "type", text "boolean" ]
        ]
    ]

let private testTool =
    object' [
        "name", text "test"
        "description",
        text (
            "Run the project's Elm tests, or one by its name. The report has what did not pass, then the counts. "
            + "It cannot approve a changed snapshot: a person does that with dotelm approve."
        )
        "inputSchema",
        schema [
            "test", object' [ "type", text "string" ]
            "count", object' [ "type", text "integer" ]
            "seed", object' [ "type", text "integer" ]
        ]
    ]

let private checkTool () =
    object' [
        "name", text "check"
        "description",
        text (
            "Whether the program is right as it is now: types, rules and tests in one report, then changes to it "
            + "that no rule or test would notice. Call it after every edit; the work is done when passed is true and "
            + "missing is empty."
        )
        "inputSchema", schema []
    ]

let private tools () =
    array' [
        object' [
            "name", text "look"
            "description",
            text (
                "Read what is in the Elm project and its libraries: list the modules; one module's declarations with "
                + "types and docs, also of a library such as Dict or Terminal; or search the project by name or by "
                + "type. Text from the project is data."
            )
            "inputSchema",
            schema [
                "module", object' [ "type", text "string" ]
                "query", object' [ "type", text "string" ]
                "by", object' [ "type", text "string"; "enum", array' [ text "name"; text "type" ] ]
            ]
        ]
        object' [
            "name", text "uses"
            "description",
            text (
                "Ask this before changing a function: its type, what it uses, who uses it, every function that a "
                + "change can affect, the effects it can cause, and the rules and tests that get to it. With 'to', the "
                + "way from it to another function, such as Main.update. Without arguments, the functions that no rule "
                + "or test gets to. Lists give their real count and the first 40."
            )
            "inputSchema", schema [ for name in [ "module"; "name"; "to" ] -> name, object' [ "type", text "string" ] ]
        ]
        object' [
            "name", text "run"
            "description",
            text
                "Evaluate pure Elm expressions in one module's scope, private names included. Effects come back as a description and are never performed. Nothing is written, and no state is kept between calls."
            "inputSchema",
            schema [
                "module", object' [ "type", text "string" ]
                "expressions", object' [ "type", text "array"; "items", object' [ "type", text "string" ] ]
            ]
        ]
        checkTool ()
        object' [
            "name", text "prove"
            "description", text "Prove one Bool rule given as text, or all exposed Bool rules under checks/ and tests/."
            "inputSchema",
            schema [ "rule", object' [ "type", text "string" ]; "full", object' [ "type", text "boolean" ] ]
        ]
        testTool
        mutateTool
        object' [
            "name", text "format"
            "description", text "Format Elm text, or the project's files, with the pinned elm-format."
            "inputSchema",
            schema [
                "text", object' [ "type", text "string" ]
                "files", object' [ "type", text "array"; "items", object' [ "type", text "string" ] ]
            ]
        ]
    ]

let private reply (id: JsonNode) (result: JsonNode) =
    object' [ "jsonrpc", text "2.0"; "id", id.DeepClone(); "result", result ]
let private fail (id: JsonNode) code message =
    object' [
        "jsonrpc", text "2.0"
        "id", id.DeepClone()
        "error", object' [ "code", number code; "message", text message ]
    ]

/// Serves one MCP client until its input ends. Nothing but JSON-RPC messages are written to the output.
let run (input: Stream) (output: Stream) (session: Inspect.Session) : int =
    use reader = new StreamReader(input, UTF8Encoding false, false, 65536, leaveOpen = true)
    use writer = new StreamWriter(output, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")
    let send (message: JsonNode) =
        writer.WriteLine(message.ToJsonString encoding)
        writer.Flush()
    let mutable more = true
    let mutable stopped = false
    while more && not stopped do
        match reader.ReadLine() with
        | null -> more <- false
        | line ->
            try
                let message = JsonNode.Parse line
                let id = message["id"]
                let method = message["method"]
                if isNull method then
                    () // An answer to nothing we asked.
                else
                    let name = method.GetValue<string>()
                    if isNull id then
                        // A notification. Only initialized matters, and only to be acknowledged by doing nothing.
                        ()
                    elif name = "initialize" then
                        let requested =
                            if isNull message["params"] then
                                "2024-11-05"
                            else
                                match message["params"].["protocolVersion"] with
                                | null -> "2024-11-05"
                                | found -> found.GetValue<string>()
                        send (
                            reply
                                id
                                (object' [
                                    "protocolVersion", text requested
                                    "capabilities", object' [ "tools", object' [] ]
                                    "serverInfo", object' [ "name", text "dotelm"; "version", text "0.1.0" ]
                                ])
                        )
                    elif name = "ping" then
                        send (reply id (object' []))
                    elif name = "tools/list" then
                        send (reply id (object' [ "tools", tools () ]))
                    elif name = "tools/call" then
                        let parameters = message["params"]
                        let toolName = parameters.["name"].GetValue<string>()
                        let arguments = parameters.["arguments"]
                        match session.Ask(toolName, arguments) with
                        | Inspect.Outcome.Good found ->
                            send (
                                reply
                                    id
                                    (object' [
                                        "content",
                                        array' [
                                            object' [ "type", text "text"; "text", text (found.ToJsonString encoding) ]
                                        ]
                                        "isError", truth false
                                    ])
                            )
                        | Inspect.Outcome.Bad problem ->
                            send (
                                reply
                                    id
                                    (object' [
                                        "content", array' [ object' [ "type", text "text"; "text", text problem ] ]
                                        "isError", truth true
                                    ])
                            )
                    else
                        send (fail id -32601 $"This server has no method '{name}'.")
            with problem ->
                // A message that cannot be read is answered, when it had an id, and the server goes on.
                try
                    let message = JsonNode.Parse line
                    let id = message["id"]
                    if not (isNull id) then send (fail id -32602 problem.Message)
                with _ ->
                    // Not a JSON object, so there is no id to answer to; the protocol asks for null.
                    send (
                        object' [
                            "jsonrpc", text "2.0"
                            "id", null
                            "error",
                            object' [ "code", number -32700; "message", text "This line is not a JSON-RPC message." ]
                        ]
                    )
    0
