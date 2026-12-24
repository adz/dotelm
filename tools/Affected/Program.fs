/// Which tests can come out differently from when they last passed: those that reach code or files that changed.
///     affected show       says how many tests there are and how many are affected
///     affected filter     prints them as a filter for dotnet test, "all" for too many, or nothing
///     affected why NAME   says what the tests with this in their name reach
///     affected passed     remembers that every test passes as it was at the last filter
module Affected.Program

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open Affected.Code

let private folder = "tests/DotElm.Tests/bin/Debug/net10.0"
/// A command line can't hold every name.
let private most = 400

let private combined (parts: string seq) =
    String.Join("\n", parts) |> Encoding.UTF8.GetBytes |> SHA256.HashData |> Convert.ToHexString

/// The files that git knows or would add.
let private files () =
    let start = ProcessStartInfo("git", RedirectStandardOutput = true)
    for argument in [ "ls-files"; "-z"; "--cached"; "--others"; "--exclude-standard" ] do
        start.ArgumentList.Add argument
    use git = Process.Start start
    git.StandardOutput.ReadToEnd().Split('\000', StringSplitOptions.RemoveEmptyEntries)
    |> Array.filter File.Exists
    |> Array.distinct
    |> Array.sort

let private contents paths =
    paths |> Seq.map (fun path -> path + " " + Convert.ToHexString(SHA256.HashData(File.ReadAllBytes path))) |> combined

let private isCode (path: string) =
    (path.StartsWith "src/" || path.StartsWith "tests/" || path.StartsWith "tools/")
    && (path.EndsWith ".fs" || path.EndsWith ".cs")

let private isDocument (path: string) = path.EndsWith ".md" && not (path.Contains "/fixtures/")

let private tests () =
    let files = files ()
    let assembly name = Path.Combine(folder, name + ".dll")
    let program =
        Program(
            [ for name in [ "DotElm.Tests"; "dotelm"; "DotElm.Compiler"; "DotElm.Programs" ] -> assembly name ],
            [
                "--internal-check-replay", "DotElm.Compiler.ChecksReplay", "worker"
                "--internal-value-replay", "DotElm.Cli.TestWorker", "serve"
            ]
        )
    // Compiled Elm programs find these by name, so nobody can say which part of them a test uses.
    let libraries = [ for name in [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks" ] -> assembly name ]
    let everywhere =
        combined [
            (let found = Program(libraries, []) in (found.From [] found.Types).Fingerprint)
            files |> Array.filter (fun path -> not (isCode path || isDocument path)) |> contents
        ]
    let sources = lazy (files |> Array.filter isCode |> contents)
    let documents = lazy (files |> Array.filter isDocument |> contents)
    let tool = program.Types |> List.filter (fun item -> item.Module.Assembly.Name.Name = "dotelm")
    let client = lazy (files |> Array.filter (fun path -> path.StartsWith "src/DotElm.Cli.Client/") |> contents)
    let isTest (code: Mono.Cecil.MethodDefinition) =
        code.CustomAttributes
        |> Seq.exists (fun item ->
            item.AttributeType.Name = "FactAttribute" || item.AttributeType.Name = "TheoryAttribute")
    [
        for item in program.Types do
            for code in item.Methods |> Seq.filter isTest do
                let attributes = code.CustomAttributes |> Seq.collect (fun item -> item.GetBlob()) |> Seq.toArray
                // MemberData names the function that gives the cases only in a text.
                let cases =
                    let said = Encoding.UTF8.GetString attributes
                    item.Methods |> Seq.filter (fun other -> said.Contains(other.Name.Replace("get_", "")))
                let starts = Seq.append [ code ] cases
                let first = program.From starts []
                // The program that it starts can be the tool itself.
                let found = if first.Starts then program.From starts tool else first
                let reads (part: string) = found.TestTexts |> Seq.exists (fun text -> text.Contains part)
                item.FullName.Replace('/', '+') + "." + code.Name,
                combined [
                    everywhere
                    found.Fingerprint
                    Convert.ToHexString attributes
                    if first.Starts then client.Value
                    if reads ".fs" || reads ".cs" then sources.Value
                    if reads ".md" || reads "docs" || reads "README" then documents.Value
                ],
                found.Methods
    ]

let private kept = Path.Combine(folder, "passed.json")
/// What `filter` saw. A file that changes while the tests run is not one that passed.
let private running = Path.Combine(folder, "running.json")

let private escaped (name: string) =
    let text = StringBuilder()
    for letter in name do
        if "\\()&|=!~".Contains letter then text.Append '\\' |> ignore
        text.Append letter |> ignore
    text.ToString()

let private remembered () =
    if File.Exists kept then
        JsonSerializer.Deserialize<Dictionary<string, string>>(File.ReadAllText kept)
    else
        Dictionary()

let private remember (all: (string * string * int) list) =
    let now = Dictionary<string, string>()
    for name, text, _ in all do
        now[name] <- text
    File.WriteAllText(running, JsonSerializer.Serialize now)

let private printFilter (affected: string list) =
    if affected.Length > most then
        printfn "all"
    elif not affected.IsEmpty then
        affected |> List.map (fun name -> "FullyQualifiedName=" + escaped name) |> String.concat "|" |> printfn "%s"

let private run arguments =
    let before, all = remembered (), tests ()
    let isAffected (name, now) =
        match before.TryGetValue name with
        | true, old -> old <> now
        | _ -> true
    let affected = [
        for name, now, _ in all do
            if isAffected (name, now) then name
    ]
    match arguments with
    | [| "show" |] ->
        printfn $"{affected.Length} of {all.Length} tests are affected."
        0
    | [| "filter" |] ->
        remember all
        printFilter affected
        0
    | [| "why"; part: string |] ->
        for name, now, methods in all do
            if name.Contains part then
                let state = if isAffected (name, now) then "affected" else "same"
                printfn $"{state}: {name}: reaches {methods} methods, {now.Substring(0, 12)}"
        0
    | _ ->
        eprintfn "affected show | filter | why NAME | passed"
        2

[<EntryPoint>]
let main arguments =
    if arguments = [| "passed" |] then
        File.Move(running, kept, true)
        0
    else
        run arguments
