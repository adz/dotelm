module DotElm.Tests.SessionTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Checking.Session
open DotElm.Tests.Libraries
open Xunit

let private app name : ModuleId = { Package = "app"; Name = List.ofArray ((name: string).Split '.') }
let private file name text : SourceFile = { Id = app name; Path = name.Replace('.', '/') + ".elm"; Text = text }
let private put name text = Replace(file name text)

/// Everything about a reply that must not depend on how the project got here.
let private answer (reply: Reply) =
    Diagnostics.text reply.Diagnostics,
    Diagnostics.json (fun _ _ -> None) reply.Diagnostics,
    reply.Interfaces |> Map.map (fun _ contract -> Convert.ToHexString(Interfaces.canonical contract))

/// A project that remembers its sources, so that each reply can be compared with checking them from nothing.
type private Project(catalog) =
    let mutable snapshot = empty catalog
    let mutable sources = Map.empty<ModuleId, SourceFile>
    let mutable version = 0L
    member _.Snapshot = snapshot
    member _.Edit(edits: Edit list) =
        version <- version + 1L
        for edit in edits do
            match edit with
            | Replace source -> sources <- sources.Add(source.Id, source)
            | Remove id -> sources <- sources.Remove id
            | Reconfigure _ -> ()
        let next, reply = update version edits snapshot
        snapshot <- next
        Assert.Equal(version, reply.Version)
        Assert.Equal(
            answer (
                check
                    [
                        for KeyValue(_, source) in sources do
                            source
                    ]
                    catalog
            ),
            answer reply
        )
        reply
let private start sources =
    let project = Project(build (files ()))
    project, project.Edit sources
let private names ids = ids |> List.map (fun (id: ModuleId) -> String.Join(".", id.Name))
let private worked (reply: Reply) =
    Assert.Equal<ModuleId list>(reply.Statistics.Resolved, reply.Statistics.Inferred)
    Assert.Equal<ModuleId list>(reply.Statistics.Resolved, reply.Statistics.Coverage)
    names reply.Statistics.Inferred
let private found (reply: Reply) =
    reply.Diagnostics |> List.map (fun item -> item.Path, item.Code, item.Expected, item.Found)

let private a body = put "A" ("module A exposing (..)\n" + body)
let private chain = [
    a "value : Int\nvalue = 1\n"
    put "B" "module B exposing (..)\nimport A\nshown = [ A.value ]\n"
    put "C" "module C exposing (..)\nimport B\ncount = List.length B.shown\n"
    put "D" "module D exposing (..)\nalone = 1\n"
]

[<Fact>]
let ``a change is followed only as far as it can be noticed`` () =
    let project, first = start chain
    Assert.Empty first.Diagnostics
    Assert.True(first.Statistics.Inferred.Length >= 47)
    Assert.Equal<string list>([], worked (project.Edit(List.take 1 chain)))
    Assert.Equal<string list>([ "A" ], worked (project.Edit [ a "value : Int\nvalue = 2\n" ]))
    Assert.Equal<string list>([ "A" ], worked (project.Edit [ a "-- Moved.\nvalue : Int\nvalue = 2\n" ]))
    Assert.Equal<string list>([ "A"; "B"; "C" ], worked (project.Edit [ a "value : String\nvalue = \"\"\n" ]))
    // B changes but what it offers does not.
    Assert.Equal<string list>(
        [ "B" ],
        worked (project.Edit [ put "B" "module B exposing (..)\nimport A\nshown = [ A.value, A.value ]\n" ])
    )
    Assert.Equal<string list>([ "D" ], worked (project.Edit [ put "D" "module D exposing (..)\nalone = 'x'\n" ]))

[<Fact>]
let ``good, bad and good again gives the same answers as starting over`` () =
    let project, first = start chain
    let broken = project.Edit [ a "value : Int\nvalue = True\n" ]
    Assert.Equal<(string * string * string * string) list>([ "A.elm", "T001", "Int", "Bool" ], found broken)
    Assert.Equal<string list>([ "A"; "B"; "C" ], worked broken)
    // An error elsewhere stays in every reply, whatever was checked this time.
    let both = project.Edit [ put "D" "module D exposing (..)\nalone = 1 + 's'\n" ]
    Assert.Equal<(string * string * string * string) list>(
        [ "A.elm", "T001", "Int", "Bool"; "D.elm", "T001", "number", "Char" ],
        found both
    )
    Assert.Equal<string list>([ "D" ], worked both)
    let syntax = project.Edit [ a "value = (\n" ]
    Assert.Equal<string list>([ "P001"; "T001" ], syntax.Diagnostics |> List.map _.Code)
    Assert.Equal(answer first, answer (project.Edit chain))

[<Fact>]
let ``modules can come and go`` () =
    let project, first = start chain
    let gone = project.Edit [ Remove(app "A") ]
    Assert.Equal<(string * string * string * string) list>(
        [ "B.elm", "R001", "visible module", "unknown module 'A'" ],
        found gone
    )
    Assert.Equal<string list>([ "B"; "C" ], worked gone)
    Assert.Equal(answer first, answer (project.Edit(List.take 1 chain)))
    // A module of one's own goes before a library's, but not before one of elm/core.
    let own =
        project.Edit [
            put "Url" "module Url exposing (..)\nx = 1\n"
            put "D" "module D exposing (..)\nimport Url\ny = Url.x\n"
        ]
    Assert.Empty(found own)
    let clash =
        project.Edit [
            put "Set" "module Set exposing (..)\nx = 1\n"
            put "D" "module D exposing (..)\nimport Set\ny = Set.x\n"
        ]
    Assert.Equal<(string * string * string * string) list>(
        [ "D.elm", "R003", "one module with this name", "'Set' in app, elm/core@1.0.5" ],
        found clash
    )
    let misnamed = project.Edit [ Remove(app "Url"); Remove(app "Set"); put "D" "module E exposing (..)\nalone = 1\n" ]
    Assert.Equal<(string * string * string * string) list>([ "D.elm", "G003", "module D", "module E" ], found misnamed)

[<Fact>]
let ``import cycles are one error each, and hide nothing else`` () =
    let fixture = MarkedSource.read "module A exposing (..)\nimport «B»\nx : Int\nx = «2:True»\n"
    let project, _ = start [ put "Z" "module Z exposing (..)\nimport Z\nz = 1\n" ]
    let reply =
        project.Edit [
            put "A" fixture.Text
            put "B" "module B exposing (..)\nimport A\ny = A.x\n"
            put "C" "module C exposing (..)\nimport B\nz = B.y\n"
        ]
    Assert.Equal<(string * string * string * string) list>(
        [
            "A.elm", "G001", "acyclic module imports", "A -> B -> A"
            "A.elm", "T001", "Int", "Bool"
            "Z.elm", "G001", "acyclic module imports", "Z -> Z"
        ],
        found reply
    )
    let cycle = reply.Diagnostics.Head
    Assert.Equal(fixture.Marks[1], cycle.Range)
    Assert.Equal<(string * int * string) list>(
        [ "B.elm", 2, "Cycle continues here." ],
        cycle.Related |> List.map (fun item -> item.Path, item.Range.Start.Line, item.Message)
    )
    for name in [ "A"; "B"; "C"; "Z" ] do
        Assert.False(published name reply)
    let apart =
        project.Edit [
            put "B" "module B exposing (..)\ny = 1\n"
            put "A" (fixture.Text.Replace("True", "1"))
            put "Z" "module Z exposing (..)\n z = 1\n"
        ]
    Assert.True(published "C" apart)

[<Fact>]
let ``errors follow a declaration that moves`` () =
    let library text = put "A" ("module A exposing (..)\n" + text + "double : Int -> Int\ndouble x = x * 2\n")
    let project, first = start [ library ""; put "B" "module B exposing (..)\nimport A\nbad = A.double True\n" ]
    Assert.Equal<int list>([ 2 ], first.Diagnostics.Head.Related |> List.map _.Range.Start.Line)
    let moved = project.Edit [ library "-- One.\n-- Two.\n" ]
    Assert.Equal<string list>([ "A" ], worked moved)
    Assert.Equal<int list>([ 4 ], moved.Diagnostics.Head.Related |> List.map _.Range.Start.Line)

[<Fact>]
let ``a module is only checked again for libraries that change what its imports mean`` () =
    let files = files ()
    let small = build (files |> Map.remove "library-signatures/elm-url.txt")
    let sources = put "M" "module M exposing (..)\nimport Url\nvalue = 1\n" :: chain
    let _, snapshot = let next, reply = update 1L sources (empty small) in reply, next
    let wider, reply = update 2L [ Reconfigure(build files) ] snapshot
    let isNew (name: string) = name.StartsWith("Url", StringComparison.Ordinal)
    Assert.Equal<string list>([ "M" ], worked reply |> List.filter (isNew >> not))
    Assert.Empty reply.Diagnostics
    let _, reply = update 3L [ Reconfigure small ] wider
    Assert.Equal<string list>([ "M" ], worked reply)
    Assert.Equal<string list>([ "M.elm" ], reply.Diagnostics |> List.map _.Path)

[<Fact>]
let ``changing what repeated imports do checks the project again`` () =
    let catalog = build (files ())
    let _, snapshot = let next, reply = update 1L chain (empty catalog) in reply, next
    let lenient = Bootstrap.withRepeatedImports RepeatedImports.LastCounts catalog
    let _, reply = update 2L [ Reconfigure lenient ] snapshot
    Assert.Equal<string list>([ "A"; "B"; "C"; "D" ], worked reply |> List.sort)

[<Fact>]
let ``a new catalog rechecks what it configures`` () =
    let files = files ()
    let _, snapshot = let next, reply = update 1L chain (empty (build files)) in reply, next
    let same, reply = update 2L [ Reconfigure(build files) ] snapshot
    Assert.Empty(worked reply)
    let commented = build (files |> change "library-signatures/elm-time.txt" "-- The kernel counts" "-- It counts")
    let next, reply = update 3L [ Reconfigure commented ] same
    Assert.Equal<string list>([ "Time" ], worked reply)
    let without = build (files |> change "library-signatures/profile.txt" "import List exposing (List, (::))\n" "")
    let _, reply = update 4L [ Reconfigure without ] next
    Assert.Contains(reply.Diagnostics, fun item -> item.Path = "C.elm" && item.Code = "R001")
    Assert.Throws<ArgumentException>(fun () ->
        update 5L [ Remove { Package = "elm/core@1.0.5"; Name = [ "List" ] } ] next |> ignore)
    |> ignore

    let without =
        build (files |> Map.remove "library-signatures/elm-url.txt" |> Map.remove "library-signatures/elm-http.txt")
    let _, reply = update 6L [ Reconfigure without; put "D" "module D exposing (..)\nimport Url\nalone = 1\n" ] same
    Assert.Equal<(string * string * string * string) list>(
        [ "D.elm", "R001", "visible module", "unknown module 'Url'" ],
        found reply
    )

[<Fact>]
let ``a module with errors is rechecked for its importers only when what it offers changes`` () =
    let project, _ =
        start [ a "value : Int\nvalue = True\n"; put "B" "module B exposing (..)\nimport A\nshown = A.extra\n" ]
    let blocked text = project.Edit [ a text ]
    let moved = blocked "-- Moved.\nvalue : Int\nvalue = True\n"
    Assert.Equal<string list>([ "A" ], worked moved)
    Assert.Equal<string list>([ "A.elm"; "B.elm" ], moved.Diagnostics |> List.map _.Path)
    let added = blocked "value : Int\nvalue = True\nextra = 1\n"
    Assert.Equal<string list>([ "A"; "B" ], worked added)
    Assert.Equal<string list>([ "A.elm" ], added.Diagnostics |> List.map _.Path)

[<Fact>]
let ``snapshots can be continued in different ways at once`` () =
    let project, first = start chain
    let snapshot = project.Snapshot
    let results =
        Array.Parallel.init 16 (fun index ->
            let text = if index % 2 = 0 then "value : String\nvalue = \"\"\n" else "value : Int\nvalue = 'x'\n"
            answer (snd (update 9L [ a text ] snapshot)))
    for index in 0..15 do
        Assert.Equal(results[index % 2], results[index])
    Assert.NotEqual(results[0], results[1])
    Assert.Equal(answer first, answer (snd (update 9L [] snapshot)))

/// Edits a small project at random. `Project.Edit` compares every reply with checking the same sources from nothing.
[<Fact>]
let ``random edits always agree with starting over`` () =
    for seed in 1..1 do
        let random = Random(seed: int)
        let pick (items: 'a list) = items[random.Next items.Length]
        let names = [ "A"; "B"; "C"; "D"; "E" ]
        let source name =
            let imports = names |> List.filter (fun other -> other <> name && random.Next 4 = 0)
            let uses =
                imports |> List.map (fun other -> let member' = pick [ "x"; "y"; "make"; "T" ] in $"{other}.{member'}")
            let exposing = pick [ "(..)"; "(..)"; "(x, y, make, T)"; "(x, y, make, T(..))"; "(x)" ]
            String.Join(
                "\n",
                [
                    yield $"module {name} exposing {exposing}"
                    for item in imports do
                        yield pick [ $"import {item}"; $"import {item} exposing (..)"; $"import {item} exposing (T)" ]
                    yield
                        pick [
                            "type T = T | U Int"
                            "type T = U Int | T"
                            "type alias T = { a : Int, b : String }"
                            "type T = T"
                        ]
                    yield pick [ "x = 1"; "x : Int\nx = 1"; "x = 'c'"; "x : Int\nx = 'c'"; "x = y"; "x = (" ]
                    yield pick [ "y = 2"; "y z = z"; "y = [ x ]" ]
                    yield pick [ "make = T"; "make = y"; "make a = case a of\n    T -> 1" ]
                    yield $"""used = ({String.Join(", ", List.truncate 3 (uses @ [ "1"; "2" ]))})"""
                ]
            )
            + "\n"
        let project, _ =
            start [
                for name in names do
                    put name (source name)
            ]
        for _ in 1..25 do
            let name = pick names
            if random.Next 8 = 0 then
                project.Edit [ Remove(app name) ] |> ignore
            else
                project.Edit [ put name (source name) ] |> ignore
