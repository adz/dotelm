module DotElm.Tests.CodesTests

open System
open System.Collections.Generic
open System.IO
open System.Text.RegularExpressions
open DotElm.Tests.Libraries
open Xunit

let private documented () = [
    for line in File.ReadAllLines(Path.Combine(root, "docs/codes.md")) do
        let trimmed = line.Trim()
        if trimmed.StartsWith "|" && not (trimmed.StartsWith "|---") && not (trimmed.StartsWith "| Code") then
            let parts = trimmed.Trim('|').Split('|') |> Array.map _.Trim()
            if parts.Length = 2 then parts[0], parts[1]
]

let private elmHints () =
    let path = Path.Combine(root, "src/DotElm.InElm/src/Codes.elm")
    let hints = ResizeArray<string * string>()
    let mutable current: (string * ResizeArray<string>) option = None
    let finish () =
        match current with
        | Some(code, parts) ->
            hints.Add(code, String.concat "" parts)
            current <- None
        | None -> ()
    let quoted = Regex("\"((?:[^\"\\\\]|\\\\.)*)\"")
    let unescape (text: string) = text.Replace("\\\"", "\"").Replace("\\\\", "\\")
    for line in File.ReadAllLines path do
        let trimmed = line.Trim()
        let start = Regex.Match(trimmed, "^\"([A-Z][0-9]{3})\" ->$")
        if start.Success then
            finish ()
            current <- Some(start.Groups[1].Value, ResizeArray<string>())
        elif trimmed.StartsWith("_ ->", StringComparison.Ordinal) then
            finish ()
        else
            match current with
            | Some(_, parts) ->
                for found in quoted.Matches line do
                    parts.Add(unescape found.Groups[1].Value)
            | None -> ()
    finish ()
    List.ofSeq hints

let private primitiveEntries () =
    let text = File.ReadAllText(Path.Combine(root, "src/DotElm.InElm/src/Proof/Primitives.elm"))
    let start = text.IndexOf("entries :", StringComparison.Ordinal)
    let finish = text.IndexOf("byView :", StringComparison.Ordinal)
    let section = text.Substring(start, finish - start)
    [
        for found in Regex.Matches(section, "\"([^\"]+)\"\\s*,\\s*([A-Za-z]+)") do
            found.Groups[1].Value, found.Groups[2].Value
    ]

let private primitiveDescriptions () =
    let text = File.ReadAllText(Path.Combine(root, "src/DotElm.InElm/src/Proof/Primitives.elm"))
    let start = text.IndexOf("describe :", StringComparison.Ordinal)
    let lines = text.Substring(start).Split '\n'
    let descriptions = Dictionary<string, ResizeArray<string>>()
    let mutable operation: string option = None
    let finish () =
        match operation with
        | Some _ -> operation <- None
        | None -> ()
    let quoted = Regex("\"((?:[^\"\\\\]|\\\\.)*)\"")
    let unescape (text: string) = text.Replace("\\\"", "\"").Replace("\\\\", "\\")
    for line in lines do
        let trimmed = line.Trim()
        let rule = Regex.Match(trimmed, "^([A-Za-z][A-Za-z0-9]*)(?:\\s+[_A-Za-z]+)*\\s+->$")
        let ruleLine =
            line.StartsWith("        ", StringComparison.Ordinal)
            && not (line.StartsWith("            ", StringComparison.Ordinal))
        if ruleLine && rule.Success then
            finish ()
            operation <- Some rule.Groups[1].Value
            descriptions[rule.Groups[1].Value] <- ResizeArray<string>()
        else
            match operation with
            | Some name ->
                for found in quoted.Matches line do
                    descriptions[name].Add(unescape found.Groups[1].Value)
            | None -> ()
    descriptions |> Seq.map (fun pair -> pair.Key, String.concat "" pair.Value) |> Map.ofSeq

[<Fact>]
let ``every code means one thing`` () =
    let duplicated = documented () |> List.groupBy fst |> List.filter (fun (_, meanings) -> meanings.Length > 1)
    Assert.Empty duplicated

[<Fact>]
let ``every code written in the sources is in the table`` () =
    let known = documented () |> List.map fst |> Set.ofList
    let codeLiteral = Regex("\"([A-Z][0-9]{3})\"")
    let missing = ResizeArray<string>()
    for path in Directory.GetFiles(Path.Combine(root, "src"), "*", SearchOption.AllDirectories) do
        let relative = Path.GetRelativePath(root, path).Replace('\\', '/')
        if
            (path.EndsWith(".fs") || path.EndsWith(".cs") || path.EndsWith(".elm"))
            && not (relative.Contains("/bin/") || relative.Contains("/obj/"))
        then
            for found in codeLiteral.Matches(File.ReadAllText path) do
                let code = found.Groups[1].Value
                if not (known.Contains code) then missing.Add $"{path}: {code}"
    Assert.Empty missing

[<Fact>]
let ``the runtime fault says the same Int range`` () =
    let faults = File.ReadAllText(Path.Combine(root, "src/DotElm.Runtime/Faults.cs"))
    let meaning = documented () |> List.find (fst >> (=) "F001") |> snd
    Assert.Contains(meaning, faults)

[<Fact>]
let ``the hint of every checking code agrees with docs/codes.md`` () =
    let documented = documented () |> Map.ofList
    let hints = elmHints () |> Map.ofList
    let checking = [ "R"; "T"; "C"; "G"; "K" ]
    for KeyValue(code, hint) in hints do
        Assert.True(documented.ContainsKey code, $"{code} is not in docs/codes.md")
        Assert.Equal(hint, documented[code])
    for code in documented.Keys do
        if List.contains (code.Substring(0, 1)) checking then
            Assert.True(hints.ContainsKey code, $"src/DotElm.InElm/src/Codes.elm has no hint for {code}")

/// The table of primitives in docs/checks.md is the prover's own table: one row per kernel function, saying how proofs
/// treat it, in the words `Proof/Primitives.elm` gives.
[<Fact>]
let ``docs/checks.md lists every primitive as the prover models it`` () =
    let documented = [
        for line in File.ReadAllLines(Path.Combine(root, "docs/checks.md")) do
            let trimmed = line.Trim()
            if trimmed.StartsWith "| `Elm.Kernel." then
                let parts = trimmed.Trim('|').Split('|') |> Array.map _.Trim()
                if parts.Length = 2 then parts[0].Trim('`'), parts[1]
    ]
    let descriptions = primitiveDescriptions ()
    let expected = [ for view, operation in primitiveEntries () -> view, descriptions[operation] ]
    Assert.Equal<list<string * string>>(expected, documented)

/// Every relative link in the repository's own Markdown points at a file that exists (vendor/ is Elm's, not ours).
[<Fact>]
let ``every link between documents resolves`` () =
    let broken = [
        for file in Directory.EnumerateFiles(root, "*.md", SearchOption.AllDirectories) do
            let relative = Path.GetRelativePath(root, file).Replace('\\', '/')
            let skipped =
                [ "vendor/"; "bin/"; "obj/"; "node_modules/" ]
                |> List.exists (fun part -> relative.StartsWith part || relative.Contains("/" + part))
            if not skipped then
                for link in Regex.Matches(File.ReadAllText file, @"\]\(([^)\s]+)\)") do
                    let target = link.Groups[1].Value.Split('#')[0]
                    let external = Regex.IsMatch(target, "^[a-z]+:")
                    if target <> "" && not external then
                        let path = Path.GetFullPath(Path.Combine(Path.GetDirectoryName file, target))
                        if not (File.Exists path || Directory.Exists path) then relative + ": " + link.Groups[1].Value
    ]
    Assert.Empty broken
