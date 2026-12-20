/// Runs compiled Elm in a process of its own, with limits. The same binary serves one request per line, and the rest of the
/// tool asks it through `Runner`. A fresh load context per request keeps nothing of one run for the next.
module Termacy.Elm.Cli.Evaluate

open System
open System.Collections.Concurrent
open System.Diagnostics
open System.IO
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open Termacy.Elm
open Termacy.Elm.Compiler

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
    use reader =
        new StreamReader(input, UTF8Encoding false, false, 65536, leaveOpen = true)

    use writer =
        new StreamWriter(output, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")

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
                    [ for path in Directory.GetFiles(folder, "*.dll") ->
                          Path.GetFileNameWithoutExtension path, File.ReadAllBytes path ]
                    |> Map.ofList

                let loaded =
                    Incremental.load
                        { Entry = entry
                          Assemblies = assemblies
                          References = Map.empty }

                try
                    try
                        loaded.Image.Start()
                        let whole = Display.Of(loaded.Image.Main)
                        let cut = whole.Length > limit
                        let shown = if cut then whole.Substring(0, limit) + "…" else whole

                        write
                            writer
                            [ "value", JsonValue.Create shown
                              "truncated", JsonValue.Create cut
                              "bytes", JsonValue.Create whole.Length ]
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

/// A warm child process that runs one bundle at a time. A run that faults, errs or times out replaces the process, so nothing
/// of it remains for the next run.
type Runner(seconds: int, memoryBytes: int64) =
    let gate = obj ()
    let mutable child: Process option = None
    let mutable writer: StreamWriter option = None
    let mutable replies: BlockingCollection<string> option = None

    let kill () =
        match child with
        | Some running ->
            try
                if not running.HasExited then
                    running.Kill true
            with _ ->
                ()

            running.Dispose()
        | None -> ()

        child <- None
        writer <- None
        replies <- None

    let start () =
        let launch =
            ProcessStartInfo(
                Environment.ProcessPath,
                RedirectStandardOutput = true,
                RedirectStandardInput = true,
                RedirectStandardError = true
            )

        if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
            launch.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "termacy-elm.dll"))
        else
            launch.FileName <- Path.Combine(AppContext.BaseDirectory, "termacy-elm")

        launch.ArgumentList.Add "inspect-evaluate"
        // Only what the runtime needs is passed on; nothing of the user's environment reaches untrusted code.
        launch.Environment.Clear()

        for name in [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64" ] do
            match Environment.GetEnvironmentVariable name with
            | null -> ()
            | value -> launch.Environment[name] <- value

        launch.Environment["DOTNET_GCHeapHardLimit"] <- "0x" + Convert.ToString(memoryBytes, 16)
        launch.Environment["DOTNET_gcServer"] <- "0"
        let running = Process.Start launch
        let made = new BlockingCollection<string>()

        let listen () =
            try
                while true do
                    let line = running.StandardOutput.ReadLine()
                    if isNull line then made.CompleteAdding() else made.Add line
            with _ ->
                made.CompleteAdding()

        let thread = Thread(listen, IsBackground = true)
        thread.Start()
        // The child writes only JSON to its output, but its standard error must still be drained so it can never fill a buffer.
        let drain () =
            try
                running.StandardError.ReadToEnd() |> ignore
            with _ ->
                ()

        let discarding = Thread(drain, IsBackground = true)
        discarding.Start()
        child <- Some running

        writer <-
            Some(
                new StreamWriter(
                    running.StandardInput.BaseStream,
                    UTF8Encoding false,
                    65536,
                    leaveOpen = true,
                    NewLine = "\n"
                )
            )

        replies <- Some made

    interface IDisposable with
        member _.Dispose() = lock gate kill

    /// Runs one bundle and gives the child's reply. The process is replaced after anything but a clean value.
    member _.Run(folder: string, entry: string, limit: int) : JsonNode =
        lock gate (fun () ->
            match child, writer, replies with
            | Some running, Some output, Some queue when not running.HasExited -> ()
            | _ ->
                kill ()
                start ()

            let request = JsonObject()
            request["dir"] <- folder
            request["entry"] <- entry
            request["limit"] <- limit
            let output = writer.Value
            output.WriteLine(request.ToJsonString encoding)
            output.Flush()
            let mutable reply = ""

            if replies.Value.TryTake(&reply, seconds * 1000) then
                let parsed = JsonNode.Parse reply

                match parsed["value"] with
                | null ->
                    // A fault or an error leaves the evaluator in a state we do not want to trust for the next run.
                    kill ()
                    parsed
                | _ -> parsed
            elif replies.Value.IsCompleted then
                kill ()
                JsonNode.Parse """{"error":"The evaluator stopped."}"""
            else
                kill ()
                JsonNode.Parse """{"error":"The evaluation ran out of time."}""")
