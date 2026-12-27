/// Rules under checks/ that say with `requires` for which arguments they are meant.
module DotElm.Tests.RuleRequirementTests

open System
open System.IO
open System.Text.Json
open DotElm.Cli
open Xunit

let private invoke arguments =
    let code, output, errors = Screen.capture (fun () -> Program.main (List.toArray arguments))
    code, output, errors

let private rules =
    """module Rules exposing (..)


half : Int -> Bool
half n =
    requires n > 0
    n // 2 < n


halfOfNothing : Int -> Bool
halfOfNothing n =
    requires n >= 0
    n // 2 < n


noneLeft : List Int -> Bool
noneLeft items =
    requires items == []
    List.isEmpty items


countsDown : Int -> Bool
countsDown n =
    requires n >= 0
    if n == 0 then
        True

    else
        countsDown (n - 1)


impossible : Int -> Bool
impossible n =
    requires n > 0 && n < 0
    n == 7301


failing : Int -> Bool
failing n =
    requires n + 1 > n
    n < 9223372036854775807


unmet : Int -> Bool
unmet n =
    half n
"""

let private answers () =
    let folder = Directory.CreateTempSubdirectory "dotelm-required-"
    try
        let main = "module Main exposing (one)\n\n\none : Int\none =\n    1\n"
        for path, text in [ "src/Main.elm", main; "checks/Rules.elm", rules ] do
            let path = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let _, output, errors = invoke [ "prove"; "--project"; folder.FullName; "--full"; "--format"; "json" ]
        Assert.True((errors = ""), errors)
        use found = JsonDocument.Parse output
        [
            for item in found.RootElement.GetProperty("diagnostics").EnumerateArray() ->
                item.GetProperty("id").GetString().Split(':', 4)[3],
                (item.GetProperty("code").GetString(), item.GetProperty("found").GetString())
        ]
        |> Map.ofList
    finally
        folder.Delete true

[<Fact>]
let ``a rule is checked only for the arguments that it requires`` () =
    let found = answers ()
    let code name = fst found[name]
    // Q007 is a proof too: it adds that the rule uses nothing from src/.
    let isProved name = code name = "Q001" || code name = "Q007"
    let shown = found |> Map.map (fun _ (code, text) -> code + " " + text[.. min 110 (text.Length - 1)]) |> string
    Assert.True(isProved "half", shown)
    Assert.True(isProved "noneLeft", shown)
    Assert.True((code "halfOfNothing" = "Q002"), shown)
    Assert.Contains("arguments 0", snd found["halfOfNothing"])
    // What no argument meets, or fails itself, proves nothing.
    Assert.False(isProved "impossible", shown)
    Assert.False(isProved "failing", shown)
    Assert.NotEqual<string>("Q002", code "countsDown")
    // A rule that uses another one has to keep to what that one requires.
    Assert.True((code "unmet/requires1 of Rules.half" = "Q002"), shown)
