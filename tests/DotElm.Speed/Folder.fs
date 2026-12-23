/// Measures how long edits take in a project that somebody wrote, where the standard workload is generated.
module DotElm.Speed.Folder

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Compiler.Checking

let private sources folder : SourceFile list =
    let src = Path.Combine(folder, "src")
    [
        for path in Directory.GetFiles(src, "*.elm", SearchOption.AllDirectories) |> Array.sort do
            let name = Path.GetRelativePath(src, path)
            {
                Id = {
                    Package = Project.package
                    Name = Path.ChangeExtension(name, null).Split Path.DirectorySeparatorChar |> List.ofArray
                }
                Path = "src/" + name
                Text = File.ReadAllText path
            }
    ]

/// A line that is neither empty nor part of a comment.
let private codeLines (text: string) =
    let withoutBlocks = Text.RegularExpressions.Regex.Replace(text, @"(?s)\{-.*?-\}", "")
    withoutBlocks.Split '\n'
    |> Array.filter (fun line -> line.Trim() <> "" && not (line.TrimStart().StartsWith "--"))
    |> _.Length

let private summary (times: float list) =
    let sorted = List.sort times |> Array.ofList
    $"%8.1f{sorted[sorted.Length / 2]} median, %.1f{sorted[sorted.Length * 95 / 100]} at the 95th percentile"

/// Adds one definition to each module in turn: private, private and wrong, and public.
let private changes (item: SourceFile) = [
    "inside", { item with Text = item.Text + "\n\nspeedProbe : Int\nspeedProbe =\n    1\n" }
    "wrong", { item with Text = item.Text + "\n\nspeedProbe : Int\nspeedProbe =\n    True\n" }
    match item.Text.IndexOf "exposing", item.Text.IndexOf "\nimport" with
    | start, _ when start > 0 && item.Text.IndexOf('(', start) > 0 ->
        let at = item.Text.IndexOf('(', start) + 1
        let everything = item.Text.Substring(at).TrimStart().StartsWith ".."
        let listed = if everything then item.Text else item.Text.Insert(at, " speedProbe,")
        "public", { item with Text = listed + "\n\nspeedProbe : Int\nspeedProbe =\n    1\n" }
    | _ -> ()
]

/// `ask` sends a line to a running compiler. The project must have no errors.
let run catalog folder (ask: string -> float * JsonDocument) =
    let application = sources folder
    let lines = application |> List.sumBy (fun item -> item.Text.Split('\n').Length)
    let code = application |> List.sumBy (_.Text >> codeLines)
    printfn "%d modules, %d lines, %d without comments and empty lines" application.Length lines code
    let fresh = Session.check application catalog
    if not fresh.Diagnostics.IsEmpty then failwith (Diagnostics.text fresh.Diagnostics)
    let roots = [
        for source in application do
            for KeyValue(_, info) in fresh.Interfaces[source.Id].Values do
                if info.Kind = ValueKind.Definition then String.Join(".", source.Id.Name) + "." + info.Name.Name
    ]
    let mutable version = 0L
    let next () =
        version <- version + 1L
        version
    let check items =
        let time, reply = ask (Protocol.edit (next ()) Set.empty items)
        use reply = reply
        let reply = reply.RootElement
        time,
        reply.GetProperty("diagnostics").GetArrayLength(),
        reply.GetProperty("work").GetProperty("inferred").GetArrayLength()
    let build items =
        let time, reply = ask (Protocol.build (next ()) Set.empty items "Program" None (Some roots))
        use reply = reply
        if not (reply.RootElement.GetProperty("build").GetProperty("loaded").GetBoolean()) then
            failwith $"It did not start: {reply.RootElement}"
        time
    let time, errors, _ = check application
    printfn "%8.1f all types, in the service, %d errors" time errors
    printfn "%8.1f all of it built and loaded, %d functions" (build []) roots.Length
    // Twice through every module, of which only the second counts.
    let results = [
        for round in 1..2 do
            for item in application do
                for name, changed in changes item do
                    let time, errors, modules = check [ changed ]
                    if (errors > 0) <> (name = "wrong") then failwith $"{item.Path}, {name}: {errors} errors"
                    check [ item ] |> ignore
                    if round = 2 then name + ", types", time, modules, item.Path
                    if name <> "wrong" then
                        let time = build [ changed ]
                        build [ item ] |> ignore
                        if round = 2 then name + ", running", time, modules, item.Path
    ]
    for name, found in results |> List.groupBy (fun (name, _, _, _) -> name) do
        printfn "%-16s %s" name (summary [ for _, time, _, _ in found -> time ])
        let _, time, modules, path = found |> List.maxBy (fun (_, time, _, _) -> time)
        printfn "%16s %8.1f slowest, %s, with %d modules checked" "" time path modules
    0
