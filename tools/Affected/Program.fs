/// Which tests can come out differently from when they last passed: those that reach code or files that changed.
///     affected show       says how many tests there are and how many are affected
///     affected filter     prints them as a filter for dotnet test, "all" for every test, or nothing, and to the error
///                         output what `show` says
///     affected why NAME   says what the tests with this in their name reach
///     affected passed     remembers that every test passes as it was at the last filter
///     affected passed F   the same for the tests that passed in F, the results of `dotnet test --logger trx`
/// A test that needs a setting which this computer lacks can't pass here. It is left out, and `show` names it.
/// The copies of this repository share what is remembered, as a test with the same fingerprint passes in each.
module Affected.Program

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open System.Xml.Linq
open Affected.Code

let private folder = "tests/DotElm.Tests/bin/Debug/net10.0"

let private combined (parts: string seq) =
    String.Join("\n", parts) |> Encoding.UTF8.GetBytes |> SHA256.HashData |> Convert.ToHexString

/// The files that git knows or would add.
let private files () =
    let start = ProcessStartInfo("git", RedirectStandardOutput = true)
    for argument in [ "ls-files"; "-z"; "--cached"; "--others"; "--exclude-standard" ] do
        start.ArgumentList.Add argument
    use listing = Process.Start start
    listing.StandardOutput.ReadToEnd().Split('\000', StringSplitOptions.RemoveEmptyEntries)
    |> Array.filter File.Exists
    |> Array.distinct
    |> Array.sort

let private contents paths =
    paths |> Seq.map (fun path -> path + " " + Convert.ToHexString(SHA256.HashData(File.ReadAllBytes path))) |> combined

let private isCode (path: string) =
    (path.StartsWith "src/" || path.StartsWith "tests/" || path.StartsWith "tools/")
    && (path.EndsWith ".fs" || path.EndsWith ".cs")

/// The examples' own tests, which are programs apart from these. Whatever reads them has to name their folder.
let private isExampleTest (path: string) =
    path.StartsWith "examples/" && path.Contains "/tests/" && (path.EndsWith ".fs" || path.EndsWith ".cs")

/// The compiler in Elm. Whatever uses it has to name its folder: here, or among the files of the installed tool.
let private isInElm (path: string) = path.StartsWith "src/DotElm.InElm/"
let private namesInElm (text: string) = text.Contains "DotElm.InElm" || text.Contains "native"

/// Settings that only some computers have. A test that needs one says its name.
let private settings = [ "DOTELM_CORPUS" ]
let private isMissing (setting: string) = String.IsNullOrEmpty(Environment.GetEnvironmentVariable setting)

let private isDocument (path: string) = path.EndsWith ".md" && not (path.Contains "/fixtures/")

/// What answers a command and nothing else. One that is missing here only makes more tests count as affected.
let private commands = [
    for command, name in
        [
            "run", "run"
            "serve", "serve"
            "language-server", "serveEditor"
            "mcp", "serveAgent"
            "--release", "releaseGate"
            "effects", "effects"
            "prove", "proveRules"
            "prove", "explainRules"
            "mutate", "mutate"
            "approve", "approve"
            "test", "test"
            "check", "checkEverything"
            "inspect", "runInspect"
        ] do
        command, "DotElm.Cli.Program", name
    "new", "DotElm.Cli.NewProject", "run"
    "install", "DotElm.Cli.Install", "run"
    "upgrade", "DotElm.Cli.Upgrade", "run"
    "docs", "DotElm.Cli.Docs", "answer"
    "derived", "DotElm.Cli.Docs", "derived"
    "replay", "DotElm.Cli.Replay", "run"
    "format", "DotElm.Cli.Format", "run"
    "convert", "DotElm.Cli.Format", "convert"
    "bind", "DotElm.Cli.Bind", "run"
    "messages", "DotElm.Cli.Messages", "run"
    // These two start it, and nobody else does.
    "inspect", "DotElm.Cli.Evaluate", "serve"
    "mcp", "DotElm.Cli.Evaluate", "serve"
]

/// A command can also come from a page or a script that a test reads.
let private canName = [ ".md"; "docs"; "README"; ".sh"; "scripts" ]

let private wordsOf (texts: string seq) =
    texts |> Seq.collect (fun text -> Regex.Matches(text, "[a-z-]+") |> Seq.map _.Value) |> HashSet

/// What tests reach that start the tool, given what they reach without it. Commands can also be in their attributes.
let private withTool (program: Program) tool starts (first: Reached) (attributes: byte array) =
    let isAbout (text: string) = canName |> List.exists (fun (part: string) -> text.Contains part)
    if Seq.exists isAbout first.TestTexts then
        program.From starts tool
    else
        let words = wordsOf (Seq.append [ Encoding.UTF8.GetString attributes ] first.TestTexts)
        program.Starting starts tool words.Contains

let private tests () =
    let files = files ()
    let assembly name = Path.Combine(folder, name + ".dll")
    let program =
        Program(
            [ for name in [ "DotElm.Tests"; "dotelm"; "DotElm.Programs" ] -> assembly name ],
            [
                "--internal-check-replay", "DotElm.Cli.RuleRuns", "worker"
                "--internal-value-replay", "DotElm.Cli.TestWorker", "serve"
            ],
            ("DotElm.Cli.Program", "answer"),
            commands
        )
    // Compiled Elm programs find these by name, so nobody can say which part of them a test uses.
    let libraries = [ for name in [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks" ] -> assembly name ]
    let everywhere =
        combined [
            (let found = Program(libraries, [], ("", ""), []) in (found.From [] found.Types).Fingerprint)
            files
            |> Array.filter (fun path -> not (isCode path || isDocument path || isInElm path || isExampleTest path))
            |> contents
        ]
    let sources = lazy (files |> Array.filter isCode |> contents)
    let exampleTests = lazy (files |> Array.filter isExampleTest |> contents)
    let inElm = lazy (files |> Array.filter isInElm |> contents)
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
                let found = if first.Starts then withTool program tool starts first attributes else first
                let reads (part: string) = found.TestTexts |> Seq.exists (fun text -> text.Contains part)
                item.FullName.Replace('/', '+') + "." + code.Name,
                combined [
                    everywhere
                    found.Fingerprint
                    Convert.ToHexString attributes
                    if first.Starts then client.Value
                    if found.Texts |> Seq.exists namesInElm then inElm.Value
                    if reads ".fs" || reads ".cs" then sources.Value
                    if reads ".fs" || reads ".cs" || found.Texts |> Seq.exists _.Contains("examples") then
                        exampleTests.Value
                    if reads ".md" || reads "docs" || reads "README" then documents.Value
                ],
                found.Methods,
                settings |> List.filter (fun setting -> isMissing setting && reads setting)
    ]

let private git (arguments: string list) =
    use started = Process.Start(ProcessStartInfo("git", arguments, RedirectStandardOutput = true))
    started.StandardOutput.ReadToEnd().Trim()

let private kept = Path.Combine(git [ "rev-parse"; "--git-common-dir" ], "affected-passed.json")
/// What `filter` saw. A file that changes while the tests run is not one that passed.
let private running = Path.Combine(folder, "running.json")

let private escaped (name: string) =
    let text = StringBuilder()
    for letter in name do
        if "\\()&|=!~".Contains letter then text.Append '\\' |> ignore
        text.Append letter |> ignore
    text.ToString()

/// The fingerprints that each test passed with, the newest first.
let private remembered () =
    if File.Exists kept then
        JsonSerializer.Deserialize<Dictionary<string, string array>>(File.ReadAllText kept)
    else
        Dictionary()

/// A test is remembered as it was in this many versions.
let private versions = 20

/// `isPassed` says of which tests to remember that they pass.
let private remember isPassed =
    let now = JsonSerializer.Deserialize<Dictionary<string, string>>(File.ReadAllText running)
    let all = remembered ()
    for KeyValue(name, text) in now do
        if isPassed name then
            let before =
                match all.TryGetValue name with
                | true, found -> found
                | _ -> [||]
            all[name] <- Array.append [| text |] before |> Array.distinct |> Array.truncate versions
    // Another copy of the repository may read it at any time.
    let written = Path.Combine(folder, "passed.json")
    File.WriteAllText(written, JsonSerializer.Serialize all)
    File.Move(written, kept, true)

/// The tests of which every case passed.
let private passedIn (results: string) =
    let named name (item: XElement) = item.Name.LocalName = name
    let value name (item: XElement) = item.Attribute(XName.Get name).Value
    let items = XDocument.Load(results).Descendants() |> Array.ofSeq
    let names =
        dict [
            for test in items |> Array.filter (named "UnitTest") do
                let code = test.Elements() |> Seq.find (named "TestMethod")
                value "id" test, value "className" code + "." + value "name" code
        ]
    // The name of a case has its arguments, and that of the test has not.
    let cases =
        items
        |> Array.filter (named "UnitTestResult")
        |> Array.map (fun item -> names[value "testId" item], value "outcome" item = "Passed")
    let failed = cases |> Array.filter (snd >> not) |> Array.map fst |> Set.ofArray
    Set.difference (cases |> Array.map fst |> Set.ofArray) failed

/// Names either the tests to run or those to leave out, whichever are fewer: a command line can't hold every name.
let private printFilter (affected: string list) (others: string list) =
    let named sign separator names =
        names |> List.map (fun name -> "FullyQualifiedName" + sign + escaped name) |> String.concat separator
    if affected.IsEmpty then ()
    elif others.IsEmpty then printfn "all"
    elif affected.Length < others.Length then printfn "%s" (named "=" "|" affected)
    else printfn "%s" (named "!=" "&" others)

let private run arguments =
    let before, found = remembered (), tests ()
    let all, leftOut = found |> List.partition (fun (_, _, _, missing) -> missing.IsEmpty)
    let isAffected (name, now) =
        match before.TryGetValue name with
        | true, old -> not (Array.contains now old)
        | _ -> true
    let affected = [
        for name, now, _, _ in all do
            if isAffected (name, now) then name
    ]
    let tell (output: TextWriter) =
        fprintfn output $"{affected.Length} of {all.Length} tests are affected."
        for name, _, _, missing in leftOut do
            let needed = String.concat " and " missing
            fprintfn output $"Left out: {name}. It needs the setting {needed}, which is missing here."
    match arguments with
    | [| "show" |] ->
        tell stdout
        0
    | [| "filter" |] ->
        tell stderr
        File.WriteAllText(running, JsonSerializer.Serialize(dict [ for name, now, _, _ in all -> name, now ]))
        let isLeft = Set.ofList affected
        printFilter affected [
            for name, _, _, _ in found do
                if not (isLeft.Contains name) then name
        ]
        0
    | [| "why"; part: string |] ->
        for name, now, methods, _ in found do
            if name.Contains part then
                let state = if isAffected (name, now) then "affected" else "same"
                printfn $"{state}: {name}: reaches {methods} methods, {now.Substring(0, 12)}"
        0
    | _ ->
        eprintfn "affected show | filter | why NAME | passed"
        2

[<EntryPoint>]
let main arguments =
    match arguments with
    | [| "passed" |] ->
        remember (fun _ -> true)
        0
    | [| "passed"; results |] ->
        remember (passedIn results).Contains
        0
    | _ -> run arguments
