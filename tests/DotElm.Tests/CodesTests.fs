module DotElm.Tests.CodesTests

open System.IO
open System.Text.RegularExpressions
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

[<Fact>]
let ``every code means one thing`` () =
    let duplicated = Codes.all |> List.groupBy fst |> List.filter (fun (_, meanings) -> meanings.Length > 1)
    Assert.Empty duplicated

[<Fact>]
let ``every code written in the sources is in the table`` () =
    let known = Codes.all |> List.map fst |> Set.ofList
    let codeLiteral = Regex("\"([A-Z][0-9]{3})\"")
    let missing = ResizeArray<string>()
    for path in Directory.GetFiles(Path.Combine(root, "src"), "*", SearchOption.AllDirectories) do
        if path.EndsWith(".fs") || path.EndsWith(".cs") then
            for found in codeLiteral.Matches(File.ReadAllText path) do
                let code = found.Groups[1].Value
                if not (known.Contains code) then missing.Add $"{path}: {code}"
    Assert.Empty missing

[<Fact>]
let ``the runtime fault says the same Int range`` () =
    let faults = File.ReadAllText(Path.Combine(root, "src/DotElm.Runtime/Faults.cs"))
    Assert.Contains($"an Int between {IntRange.min} and {IntRange.max}", faults)

[<Fact>]
let ``docs/codes.md agrees with the table`` () =
    let documented = [
        for line in File.ReadAllLines(Path.Combine(root, "docs/codes.md")) do
            let trimmed = line.Trim()
            if trimmed.StartsWith "|" && not (trimmed.StartsWith "|---") && not (trimmed.StartsWith "| Code") then
                let parts = trimmed.Trim('|').Split('|') |> Array.map _.Trim()
                if parts.Length = 2 then parts[0], parts[1]
    ]
    Assert.Equal<list<string * string>>(List.sort Codes.all, List.sort documented)

/// The table of primitives in docs/checks.md is the prover's own table: one row per kernel function, saying how proofs
/// treat it, in the words `ChecksPrimitives.describe` gives.
[<Fact>]
let ``docs/checks.md lists every primitive as the prover models it`` () =
    let documented = [
        for line in File.ReadAllLines(Path.Combine(root, "docs/checks.md")) do
            let trimmed = line.Trim()
            if trimmed.StartsWith "| `Elm.Kernel." then
                let parts = trimmed.Trim('|').Split('|') |> Array.map _.Trim()
                if parts.Length = 2 then parts[0].Trim('`'), parts[1]
    ]
    let expected = [ for entry in ChecksPrimitives.entries -> entry.View, ChecksPrimitives.describe entry.Operation ]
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
                        if not (File.Exists path || Directory.Exists path) then
                            relative + ": " + link.Groups[1].Value
    ]
    Assert.Empty broken
