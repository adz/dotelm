module Termacy.Elm.Cli.Program

open System
open System.IO
open System.Text.Json
open System.Threading
open Termacy.Elm.Compiler.Checking

let private usage = """termacy-elm serve --project DIR --pipe NAME [--libraries DIR]
    Keeps a compiler running for the project, until it is stopped with Ctrl+C.
termacy-elm check --project DIR (--pipe NAME | --fresh) [--format text|json] [--libraries DIR]
    Checks DIR/src, with the running compiler or from nothing. Exits with 1 when there are errors in the code.
"""

type private Options = Map<string, string>

let private options (arguments: string list) : Options option =
    let rec read (found: Options) arguments =
        match arguments with
        | [] -> Some found
        | "--fresh" :: rest -> read (found.Add("--fresh", "")) rest
        | ("--project" | "--pipe" | "--libraries" | "--format" as name) :: value :: rest -> read (found.Add(name, value)) rest
        | _ -> None
    read Map.empty arguments

let private catalog (options: Options) () =
    Bootstrap.load (options |> Map.tryFind "--libraries" |> Option.defaultValue Project.libraries)

let private problem (message: string) =
    eprintfn "%s" (message.TrimEnd())
    2

/// Writes a reply's errors in the form asked for. The running compiler only sends JSON.
let private show format (reply: string) =
    use document = JsonDocument.Parse reply
    match document.RootElement.TryGetProperty "requestError" with
    | true, error -> problem $"""{error.GetProperty("code").GetString()}: {error.GetProperty("message").GetString()}"""
    | _ ->
        let diagnostics = document.RootElement.GetProperty "diagnostics"
        if format = "json" then printf "%s" $"{{\"version\":1,\"diagnostics\":{diagnostics.GetRawText()}}}\n"
        else printf "%s" (Diagnostics.text (Protocol.diagnostics diagnostics))
        if diagnostics.GetArrayLength() = 0 then 0 else 1

[<EntryPoint>]
let main arguments =
    match List.ofArray arguments with
    | command :: rest ->
        match command, options rest with
        | "serve", Some options when options.ContainsKey "--project" && options.ContainsKey "--pipe" ->
            match Protocol.start (catalog options) with
            | Error problems -> problem (Diagnostics.text problems)
            | Ok state ->
                use stop = new CancellationTokenSource()
                Console.CancelKeyPress.Add(fun pressed ->
                    pressed.Cancel <- true
                    stop.Cancel())
                (Service.serve options["--pipe"] state (fun () -> printfn "ready") stop.Token).Wait()
                0
        | "check", Some options when options.ContainsKey "--project" && options.ContainsKey "--pipe" <> options.ContainsKey "--fresh" ->
            let format = options |> Map.tryFind "--format" |> Option.defaultValue "text"
            let sources = Project.sources options["--project"]
            if format <> "text" && format <> "json" then problem usage
            elif sources.IsEmpty then problem $"""There are no Elm files under {Path.Combine(options["--project"], "src")}."""
            elif options.ContainsKey "--fresh" then
                match catalog options () with
                | Error problems -> problem (Diagnostics.text problems)
                | Ok catalog ->
                    let reply = Session.check sources catalog
                    printf "%s" (if format = "json" then Diagnostics.json reply.Diagnostics else Diagnostics.text reply.Diagnostics)
                    if reply.Diagnostics.IsEmpty then 0 else 1
            else
                try
                    use client = new Service.Client(options["--pipe"])
                    Service.check client sources |> show format
                with :? IOException | :? TimeoutException ->
                    problem $"""No compiler is running on the pipe "{options["--pipe"]}". Start one with termacy-elm serve."""
        | _ -> problem usage
    | [] -> problem usage
