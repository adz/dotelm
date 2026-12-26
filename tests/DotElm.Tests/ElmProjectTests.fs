/// The Elm version reads the same libraries and finds the same in whole projects: what depends on what, modules that
/// import one another, and every error and interface.
module DotElm.Tests.ElmProjectTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

type Settings = { IsLibrary: bool; LastCounts: bool; Listed: string list option }
type Written = { Name: string list; Path: string; Text: string }
type Outcome = { Errors: Diagnostic list; Interfaces: Interface list }

/// The pinned libraries, with a module that needs others that are not here, as none of them has now.
let private libraries =
    lazy
        (let path = "library-signatures/elm-url.txt"
         files ()
         |> Map.change path (Option.map (fun text -> text + "\nunavailable Far.Away requires elm/far elm/away\n")))

let private checkedLibraries =
    lazy
        (let catalog = build libraries.Value
         catalog, Session.empty catalog |> Session.update 0L [] |> fst)

let private catalogInElm =
    lazy
        (let given, _ = InElm.typesOf "Catalog" "read"
         let read = InElm.call "Catalog" "read" [ ElmValues.toElm given[0] libraries.Value ]
         if read.GetType().Name.StartsWith("Err", StringComparison.Ordinal) then failwith $"{read}"
         read.GetType().GetField("Item0").GetValue read)

let private same settings (sources: SourceFile list) =
    let given, result = InElm.typesOf "Project" "check"
    let written = [ for source in sources -> { Name = source.Id.Name; Path = source.Path; Text = source.Text } ]
    let theirs =
        InElm.call "Project" "check" [
            ElmValues.toElm given[0] settings
            catalogInElm.Value
            ElmValues.toElm given[2] written
        ]
    let catalog, snapshot = checkedLibraries.Value
    let configured =
        catalog
        |> Bootstrap.forProject (if settings.IsLibrary then """{ "type": "package" }""" else "{}")
        |> Bootstrap.withRepeatedImports (
            if settings.LastCounts then RepeatedImports.LastCounts else RepeatedImports.Refused
        )
        |> Bootstrap.withListed settings.Listed
    let _, reply = snapshot |> Session.update 1L (Session.Reconfigure configured :: List.map Session.Replace sources)
    let ours = { Errors = reply.Diagnostics; Interfaces = List.ofSeq reply.Interfaces.Values }
    match ElmValues.difference result "" ours theirs with
    | Some difference ->
        let texts = String.Join("\n", [ for source in sources -> $"-- {source.Path}\n{source.Text}" ])
        failwith $"{difference}\n{settings}\n{texts}"
    | None -> reply

[<Fact>]
let ``the libraries are read and checked the same`` () =
    let reply = same { IsLibrary = false; LastCounts = false; Listed = None } []
    Assert.Empty reply.Diagnostics
    Assert.NotEmpty reply.Interfaces

/// What the catalog says about making programs.
[<Fact>]
let ``what the libraries mean for programs is read the same`` () =
    let theirs = catalogInElm.Value
    let same (name: string) expected =
        let field = theirs.GetType().GetField name
        match ElmValues.difference field.FieldType "" expected (field.GetValue theirs) with
        | Some difference -> failwith $"{name}: {difference}"
        | None -> ()
    let catalog = fst checkedLibraries.Value
    let meanings = Bootstrap.meanings catalog
    Assert.NotEmpty meanings.Operators
    Assert.Contains(meanings.Gifts.Values, _.Named)
    Assert.Contains(meanings.Gifts.Values, fun gift -> not gift.Named && gift.Functions.IsEmpty)
    same "meanings" (box meanings)
    same "contents" (box (Bootstrap.contents catalog))

let private project (texts: string list) = [
    for index, text in List.indexed texts ->
        {
            Id = { Package = "app"; Name = [ $"M{index}" ] }
            Path = $"src/M{index}.elm"
            Text = $"module M{index} exposing (..)\n{text}\n"
        }
]

[<Fact>]
let ``what modules in a circle offer is known to others`` () =
    let sources =
        project [
            "import M1\nvalue = 1"
            "import M0\nvalue = 2"
            "import M0\nimport M1 exposing (..)\nuse = M0.value + M1.missing + value"
        ]
    let reply = same { IsLibrary = false; LastCounts = false; Listed = None } sources
    let codes = reply.Diagnostics |> List.map _.Code |> List.sort
    Assert.Equal<string list>([ "G001"; "R002" ], codes)

[<Fact>]
let ``a setting says whether a type may be imported twice`` () =
    let sources = project [ "import Set exposing (Set)\nimport Dict as Set exposing (Set)\nvalue : Set Int\nvalue = 1" ]
    let once = same { IsLibrary = false; LastCounts = false; Listed = None } sources
    let twice = same { IsLibrary = false; LastCounts = true; Listed = None } sources
    Assert.NotEqual<string list>(once.Diagnostics |> List.map _.Found, twice.Diagnostics |> List.map _.Found)

let private pick (random: Random) (items: 'item array) = items[random.Next items.Length]

let private randomImports random below index = [
    for target in below do
        yield
            pick random [|
                $"import M{target}"
                $"import M{target} exposing (..)"
                $"import M{target} as Other"
                $"import M{target} exposing (absent)"
            |]
    if random.Next 3 = 0 then
        yield
            pick random [|
                "import Json.Decode"
                "import Dict exposing (Dict)"
                "import Html"
                "import Dict exposing (Dict)\nimport Dict as D exposing (Dict)"
                "import Missing.Module"
                "import Far.Away"
                "import Url"
                "import Set"
                "import Elm.Kernel.List"
                "import Elm.JsArray"
                "import Bytes.Encode as Bytes"
                "import Http"
                "import Browser"
                "import"
            |]
    if random.Next 8 = 0 then yield $"import M{index}"
]

/// A module that uses what others here define, or tries to.
let private randomModule (random: Random) (count: int) index =
    let pick items = pick random items
    let sometimes chance = random.Next chance = 0
    let other () = random.Next count
    // Mostly downwards, so that not every project is one large cycle.
    let below = [ for _ in 1 .. random.Next 3 -> if sometimes 12 then other () else random.Next(max 1 index) ]
    let imports = randomImports random below index
    let kind = pick [| "module"; "module"; "module"; "module"; "port module"; "foreign module" |]
    let name = if sometimes 10 then $"M{other ()}" else $"M{index}"
    let shown = pick [| ".."; ".."; "value"; "value, make, Kind(..)"; "Kind" |]
    let value target =
        pick [|
            $"M{target}.value"
            $"M{target}.make 1"
            "value"
            "Other.value"
            $"M{target}.Kind"
            $"M{target}.absent"
        |]
    let uses = [ for target in below -> value target ]
    let body =
        if uses.IsEmpty || sometimes 3 then pick [| "1"; "\"a\""; "[ 'a' ]"; "1 +" |] else pick (Array.ofList uses)
    String.concat "\n" [
        $"{kind} {name} exposing ({shown})"
        yield! imports
        if kind = "foreign module" then
            "value : Int -> String"
            "type Kind"
        else
            "type Kind = Kind " + pick [| "Int"; "M0.Kind"; "Kind"; "(List Other.Kind)" |]
            pick [| "make : Int -> Kind"; "" |]
            "make number = Kind number"
            pick [| "value : Int"; ""; "" |]
            $"value = {body}"
            if kind = "port module" then "port send : Int -> Cmd msg"
        ""
    ]

/// One that only uses what there is, so that errors in others are all that can be wrong with it.
let private soundModule (random: Random) count index =
    let below = if index = 0 then [] else List.distinct [ for _ in 1 .. random.Next 3 -> random.Next index ]
    let uses = [ for target in below -> $"M{target}.make M{target}.value" ]
    String.concat "\n" [
        $"module M{index} exposing (..)"
        for target in below do
            $"import M{target}"
        // Now and then in a circle.
        if index + 1 < count && random.Next 5 = 0 then $"import M{index + 1}"
        "type Kind a = Kind a"
        "make a = Kind a"
        "value = ( " + String.Join(", ", List.truncate 2 (uses @ [ "1"; "'a'" ])) + " )"
        ""
    ]

[<Fact>]
let ``random projects check the same`` () =
    let codes = Collections.Generic.HashSet<string>()
    let mutable fine = 0
    for seed in 1..150 do
        let random = Random seed
        let count = 1 + random.Next 7
        // From none to all of them.
        let sound = random.Next 5
        let sources = [
            for index in 0 .. count - 1 do
                {
                    Id = { Package = "app"; Name = [ $"M{index}" ] }
                    Path = $"src/M{index}.elm"
                    Text =
                        if random.Next 4 < sound then
                            soundModule random count index
                        else
                            randomModule random count index
                }
            // The names of a library's module, which can be used again, and one of elm/core, which cannot.
            for name in [ "Url"; "Set" ] do
                if random.Next 5 = 0 then
                    {
                        Id = { Package = "app"; Name = [ name ] }
                        Path = $"src/{name}.elm"
                        Text = $"module {name} exposing (..)\nvalue = 1\n"
                    }
        ]
        let listed = pick random [| None; None; Some [ "elm/core" ]; Some [ "elm/core"; "elm/json"; "elm/url" ] |]
        let reply = same { IsLibrary = random.Next 2 = 0; LastCounts = random.Next 2 = 0; Listed = listed } sources
        for diagnostic in reply.Diagnostics do
            codes.Add diagnostic.Code |> ignore
        if reply.Diagnostics.IsEmpty then fine <- fine + 1
    // Otherwise the projects say little about how modules depend on one another.
    for code in [ "G001"; "G003"; "P001"; "R001"; "R002"; "R003"; "T001" ] do
        Assert.Contains(code, codes)
    Assert.True(fine > 5, $"only {fine} projects without errors")
