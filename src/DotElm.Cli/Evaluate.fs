/// Runs compiled Elm in a process of its own, with limits. The same binary serves one request per line, and the rest of the
/// tool asks it through `Runner`. A fresh load context per request keeps nothing of one run for the next.
module DotElm.Cli.Evaluate

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open DotElm
open DotElm.Compiler
open DotElm.Programs

let private encoding = Json.serializer

let private write (output: StreamWriter) (fields: (string * JsonNode) list) =
    let node = JsonObject()
    for name, value in fields do
        node.Add(name, value)
    output.WriteLine(node.ToJsonString encoding)
    output.Flush()

/// One request is one JSON line: `{ "dir": "...", "entry": "...", "limit": n }`. The folder holds one `.dll` per assembly.
/// The reply is one JSON line, either `value` (cut to the limit) or a `fault`/`error`.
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
                let assemblies =
                    [
                        for path in Directory.GetFiles(folder, "*.dll") ->
                            Path.GetFileNameWithoutExtension path, File.ReadAllBytes path
                    ]
                    |> Map.ofList
                let loaded = Incremental.load { Entry = entry; Assemblies = assemblies; References = Map.empty }
                try
                    try
                        loaded.Image.Start()
                        let whole = Display.Of(loaded.Image.Main)
                        let cut = whole.Length > limit
                        let shown = if cut then whole.Substring(0, limit) + "…" else whole
                        write writer [
                            "value", JsonValue.Create shown
                            "truncated", JsonValue.Create cut
                            "bytes", JsonValue.Create whole.Length
                        ]
                    with
                    | :? ElmFault as fault ->
                        let struct (line, column) = fault.Start
                        let node = JsonObject()
                        node["code"] <- fault.Code
                        node["line"] <- line
                        node["column"] <- column
                        node["expected"] <- fault.Expected
                        node["found"] <- fault.Found
                        node["fix"] <- fault.Fix
                        write writer [ "fault", node ]
                    | :? OutOfMemoryException ->
                        write writer [ "error", JsonValue.Create "The result was larger than the memory limit." ]
                    | problem -> write writer [ "error", JsonValue.Create("The evaluation failed: " + problem.Message) ]
                finally
                    try
                        (loaded :> IDisposable).Dispose()
                    with _ ->
                        ()
            with problem ->
                write writer [ "error", JsonValue.Create("The request could not be read: " + problem.Message) ]
    0

let private seen = [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64" ]

/// A warm child process that runs one bundle at a time. A run that faults, errs or times out replaces the process, so nothing
/// of it remains for the next run.
type Runner(seconds: int, memoryBytes: int64) =
    let gate = obj ()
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
                    Environment = [
                        for name in seen do
                            match Environment.GetEnvironmentVariable name with
                            | null -> ()
                            | value -> name, value
                        "DOTNET_GCHeapHardLimit", "0x" + Convert.ToString(memoryBytes, 16)
                        "DOTNET_gcServer", "0"
                    ]
                    MemoryBytes = None
                    ReplyCharacters = 64 * 1024 * 1024
                    ErrorBytes = 1024L * 1024L
                }
            )
        child <- Some made
        made

    interface IDisposable with
        member _.Dispose() = lock gate stop

    /// Runs one bundle and gives the child's reply. The process is replaced after anything but a clean value.
    member _.Run(folder: string, entry: string, limit: int) : JsonNode =
        lock gate (fun () ->
            let request = JsonObject()
            request["dir"] <- folder
            request["entry"] <- entry
            request["limit"] <- limit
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
                | _ -> JsonNode.Parse """{"error":"The evaluator stopped."}""")
