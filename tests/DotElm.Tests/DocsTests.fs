/// `dotelm docs` tells what the libraries and a project have, and writes the same as pages.
module DotElm.Tests.DocsTests

open System
open System.IO
open DotElm.Tests.Libraries
open Xunit

/// An empty project, so that the repository's own Elm files are not part of the library reference.
let private emptyProject =
    lazy
        (let folder = Directory.CreateTempSubdirectory("dotelm-docs-empty-").FullName
         File.WriteAllText(Path.Combine(folder, "elm.json"), "{}")
         AppDomain.CurrentDomain.ProcessExit.Add(fun _ ->
             try
                 Directory.Delete(folder, true)
             with _ ->
                 ())
         folder)

let private asked arguments =
    let arguments =
        if List.contains "--project" arguments then arguments else [ "--project"; emptyProject.Value ] @ arguments
    VerificationTests.invoke ("docs" :: arguments)

let private answers arguments (expected: string list) =
    let code, output, errors = asked arguments
    Assert.True((code = 0), errors)
    for part in expected do
        Assert.Contains(part, output)
    output

[<Fact>]
let ``every module has a line that says what it is for`` () =
    let output = answers [] [ "Dict"; "  A dictionary mapping unique keys to values.\n"; "dotelm docs MODULE.name" ]
    let modules = output.Split("\n\n")[0]
    for line in modules.Trim().Split '\n' do
        Assert.Contains("  ", line)
    Assert.DoesNotContain("Elm.Kernel", output)

[<Fact>]
let ``a module has a line for each thing with the type that its source has`` () =
    let output =
        answers [ "Dict" ] [
            "\ntype Dict k v\n"
            "\ninsert : comparable -> v -> Dict comparable v -> Dict comparable v\n"
        ]
    // Neither its lists of names for a site nor its insides.
    Assert.DoesNotContain("@docs", output)
    Assert.DoesNotContain("# Build", output)
    Assert.DoesNotContain("balance", output)
    Assert.True(output.Length < 3000, $"{output.Length}")

[<Fact>]
let ``one name has its description and examples`` () =
    answers [ "Dict.get" ] [
        "Dict.get : comparable -> Dict comparable v -> Maybe v\n"
        "get \"Tom\"   animals == Just Cat"
    ]
    |> ignore

[<Fact>]
let ``an operator and a type with its cases are found without their module`` () =
    answers [ "|>" ] [ "Basics.(|>) : a -> (a -> b) -> b\n" ] |> ignore
    answers [ "Maybe.Maybe" ] [ "Just a"; "Nothing" ] |> ignore

[<Fact>]
let ``a search takes words or a type`` () =
    let words = answers [ "--search"; "remove key" ] [ "Dict.remove : " ]
    Assert.StartsWith("Dict.remove", words)
    answers [ "--search"; "String -> Maybe Int" ] [ "String.toInt : String -> Maybe Int\n" ] |> ignore
    answers [ "--search"; "nosuchthing" ] [ "Nothing has nosuchthing." ] |> ignore

[<Fact>]
let ``a wrong name gets the right ones`` () =
    let wrong name (expected: string) =
        let code, _, errors = asked [ name ]
        Assert.Equal(1, code)
        Assert.Contains(expected, errors)
    wrong "Dotelm.Terminal" "Perhaps you mean Terminal."
    wrong "Dict.add" "Dict has no add. It has: Dict, empty, singleton, insert,"

[<Fact>]
let ``the modules of a project are there too, also when they have mistakes`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-docs-"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder.FullName, "elm.json"), "{}")
        File.WriteAllText(
            Path.Combine(folder.FullName, "src/Stock.elm"),
            String.concat "\n" [
                "module Stock exposing (Stock, take)\n"
                "{-| What is on the shelf. More. -}\n"
                "import Dict\n\n"
                "type Stock\n    = Stock Int\n\n"
                "{-| Takes pieces.\n-}"
                "take : Int -> Stock"
                "take =\n    1 + \"a\"\n"
            ]
        )
        let at = [ "--project"; folder.FullName ]
        answers at [ "What is on the shelf.\n" ] |> ignore
        let output = answers ("Stock" :: at) [ "type Stock\n"; "take : Int -> Stock\n" ]
        Assert.DoesNotContain("Stock Int", output)
    finally
        folder.Delete true

/// The comments link as Elm's package site does. That every page is there is a test of all documents.
[<Fact>]
let ``links in the pages lead to other pages or to the site`` () =
    let page name = File.ReadAllText(Path.Combine(root, "docs/library", name + ".md"))
    Assert.Contains("](Maybe.md#withdefault)", page "String")
    Assert.Contains("](Url.Parser.md)", page "Url")
    // Debug names Maybe as if it were a part of its own page.
    Assert.Contains("[`Maybe`](Maybe.md)", page "Debug")
    Assert.Contains("](https://package.elm-lang.org/packages/elm/bytes/latest)", page "File")
    Assert.Contains("[time]: https://package.elm-lang.org/packages/elm/time/latest/", page "Task")

/// They are made: `dotelm docs --out docs/library`.
[<Fact>]
let ``the reference pages are what the sources say`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-docs-"
    try
        let code, _, errors = asked [ "--out"; folder.FullName ]
        Assert.True((code = 0), errors)
        let files place =
            Directory.GetFiles(place, "*.md")
            |> Array.map (fun path -> Path.GetFileName path, File.ReadAllText path)
            |> Map.ofArray
        let made, kept = files folder.FullName, files (Path.Combine(root, "docs/library"))
        Assert.Equal<string list>(List.ofSeq made.Keys, List.ofSeq kept.Keys)
        for KeyValue(name, text) in made do
            Assert.True((kept[name] = text), $"docs/library/{name} is old: run dotelm docs --out docs/library")
    finally
        folder.Delete true

/// `mise run accept` writes it.
[<Fact>]
let ``the page of commands is what the tool says`` () =
    let page = Path.Combine(root, "docs", "commands.md")
    if Environment.GetEnvironmentVariable "DOTELM_ACCEPT" = "1" then File.WriteAllText(page, DotElm.Cli.Usage.page ())
    Assert.Equal(DotElm.Cli.Usage.page (), File.ReadAllText page)
