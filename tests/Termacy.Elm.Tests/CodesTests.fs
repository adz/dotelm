module Termacy.Elm.Tests.CodesTests

open System.IO
open System.Text.RegularExpressions
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.Libraries
open Xunit

[<Fact>]
let ``every code means one thing`` () =
    let duplicated =
        Codes.all
        |> List.groupBy fst
        |> List.filter (fun (_, meanings) -> meanings.Length > 1)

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

                if not (known.Contains code) then
                    missing.Add $"{path}: {code}"

    Assert.Empty missing

[<Fact>]
let ``the runtime fault says the same Int range`` () =
    let faults =
        File.ReadAllText(Path.Combine(root, "src/Termacy.Elm.Runtime/Faults.cs"))

    Assert.Contains($"an Int between {IntRange.min} and {IntRange.max}", faults)

[<Fact>]
let ``docs/codes.md agrees with the table`` () =
    let documented =
        [ for line in File.ReadAllLines(Path.Combine(root, "docs/codes.md")) do
              let trimmed = line.Trim()

              if
                  trimmed.StartsWith "|"
                  && not (trimmed.StartsWith "|---")
                  && not (trimmed.StartsWith "| Code")
              then
                  let parts = trimmed.Trim('|').Split('|') |> Array.map _.Trim()

                  if parts.Length = 2 then
                      parts[0], parts[1] ]

    Assert.Equal<list<string * string>>(List.sort Codes.all, List.sort documented)
