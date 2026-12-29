/// Whole sessions with the language server, in a process of its own.
module DotElm.Tests.EditorTests

open System
open System.IO
open System.Text.Json
open DotElm.Speed.Editor
open Xunit

let private shapes =
    """module Shapes exposing (Shape(..), Size, area, double)

import Basics

{-| What can be drawn. -}
type Shape
    = Circle Float
    | Square Float

type alias Size = { width : Float, height : Float }

{-| How much paint it takes. -}
area : Shape -> Float
area shape =
    case shape of
        Circle radius -> pi * radius ^ 2
        Square side -> side * side

double : number -> number
double x = x * 2

hidden : Int
hidden = 1
"""
let private main =
    """module Main exposing (..)

import List
import Shapes as S exposing (Shape(..), Size, area)

smile = "😀" ++ String.fromFloat (area (Circle 1))

size : Size
size = Size 1 2

total shapes =
    let
        each shape = area shape * toFloat (S.double 1)
    in
    List.sum (List.map each shapes) + size.width

name { width } = width
"""

/// The same with every line that a check asks for.
let private signed =
    main
        .Replace("\nsmile =", "\nsmile : String\nsmile =")
        .Replace("\ntotal shapes", "\ntotal : List Shape -> Float\ntotal shapes")
        .Replace("\nname {", "\nname : { r | width : width } -> width\nname {")

type private EditorSession(files: (string * string) list, arguments: string list, parameters: string -> obj) =
    let folder = Directory.CreateTempSubdirectory("dotelm #").FullName
    do
        File.WriteAllText(Path.Combine(folder, "elm.json"), "{}")
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        for file, text in files do
            let path = Path.GetFullPath(Path.Combine(folder, "src", file))
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
    let editor = new Editor(folder, arguments)
    member _.Folder = folder
    member _.Editor = editor
    member _.Initialize() = editor.Ask("initialize", parameters folder)
    /// Where the nth use of some text is, as the protocol counts.
    member _.At(file: string, text: string, part: string, nth: int, inside: int) : obj =
        let mutable index = -1
        for _ in 1..nth do
            index <- text.IndexOf(part, index + 1, StringComparison.Ordinal)
        Assert.True(index >= 0, part)
        let before = text.Substring(0, index + inside)
        {|
            textDocument = {| uri = editor.Uri("src/" + file) |}
            position = {|
                line = before |> Seq.filter ((=) '\n') |> Seq.length
                character = before.Length - (before.LastIndexOf '\n' + 1)
            |}
        |}
    /// Errors by file, for as many files as are named.
    member _.Errors(count: int) =
        [
            for _ in 1..count do
                let mutable message = editor.Hear()
                while message.GetProperty("method").GetString() <> "textDocument/publishDiagnostics" do
                    message <- editor.Hear()
                let found = message.GetProperty "params"
                Path.GetFileName(Uri(found.GetProperty("uri").GetString()).LocalPath),
                [
                    for item in found.GetProperty("diagnostics").EnumerateArray() do
                        let start = item.GetProperty("range").GetProperty "start"
                        let line = start.GetProperty("line").GetInt32()
                        let character = start.GetProperty("character").GetInt32()
                        let code = item.GetProperty("code").GetString()
                        $"""{line}:{character} {code}"""
                ]
        ]
        |> List.sort
    interface IDisposable with
        member _.Dispose() =
            (editor :> IDisposable).Dispose()
            Directory.Delete(folder, true)

let private both = [ "Shapes.elm", shapes; "Main.elm", main ]
let private rooted (folder: string) : obj = {| processId = 1; rootUri = Uri(folder).AbsoluteUri; capabilities = {| |} |}
let private ready files =
    let session = new EditorSession(files, [], rooted)
    session.Initialize() |> ignore
    session.Editor.Notify("initialized", {| |})
    session
/// Places as `File.elm line:from-to`, counted from nothing.
let private shown (place: JsonElement) =
    let range = place.GetProperty "range"
    let part (name: string) =
        let found = range.GetProperty name in
        found.GetProperty("line").GetInt32(), found.GetProperty("character").GetInt32()
    let (line, from), (last, until) = part "start", part "end"
    Assert.Equal(line, last)
    let file = Path.GetFileName(Uri(place.GetProperty("uri").GetString()).LocalPath)
    $"{file} {line}:{from}-{until}"
let private textOf (hover: JsonElement) = hover.GetProperty("contents").GetProperty("value").GetString()
let private labels (items: JsonElement) = [
    for item in items.EnumerateArray() -> item.GetProperty("label").GetString()
]

[<Fact>]
let ``commented conditions publish a nonfatal notice at their source line`` () =
    use session =
        ready [
            "Main.elm",
            "module Main exposing (identity)\nidentity : a -> a\nidentity number =\n--@     ensures False\n    number"
        ]
    Assert.Equal<(string * string list) list>([ "Main.elm", [ "3:0 N001" ] ], session.Errors 1)

[<Fact>]
let ``a missing line is told with its place`` () =
    use session = ready [ "Main.elm", "module Main exposing (half)\nhalf n = n // 2\n" ]
    Assert.Equal<(string * string list) list>([ "Main.elm", [ "1:0 L001" ] ], session.Errors 1)

[<Fact>]
let ``hover includes the function conditions rather than only its type`` () =
    let code =
        "module Main exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n    ensures result == number\n    number"
    use session = ready [ "Main.elm", code ]
    let hover = textOf (session.Editor.Ask("textDocument/hover", session.At("Main.elm", code, "keep", 2, 1)))
    Assert.Contains("requires number > 0", hover)
    Assert.Contains("ensures result == number", hover)

[<Fact>]
let ``hover shows types and documentation`` () =
    use session = ready both
    let hover file text part nth inside =
        textOf (session.Editor.Ask("textDocument/hover", session.At(file, text, part, nth, inside)))
    Assert.Equal(
        "```elm\narea : Shapes.Shape -> Float\n```\n\nHow much paint it takes.",
        hover "Main.elm" main "area" 2 1
    )
    Assert.Equal("```elm\ndouble : number -> number\n```", hover "Main.elm" main "S.double" 1 3)
    Assert.Equal("```elm\nmodule Shapes\n```", hover "Main.elm" main "S.double" 1 0)
    Assert.Equal("```elm\neach : Shapes.Shape -> Float\n```", hover "Main.elm" main "each" 2 0)
    Assert.Equal("```elm\nshapes : List Shapes.Shape\n```", hover "Main.elm" main "shapes" 1 0)
    Assert.Equal("```elm\nshape : Shapes.Shape\n```", hover "Main.elm" main "shape *" 1 1)
    Assert.Equal("```elm\ntype alias Size = { height : Float, width : Float }\n```", hover "Main.elm" main "Size 1" 1 1)
    Assert.Equal("```elm\ntype Shape = Circle | Square\n```\n\nWhat can be drawn.", hover "Main.elm" main "Shape(" 1 1)
    Assert.StartsWith(
        "```elm\nmap : (a -> b) -> List a -> List b\n```\n\nApply a function",
        hover "Main.elm" main "List.map" 1 5
    )
    Assert.Equal(
        "```elm\n(*) : number -> number -> number\n```",
        (hover "Main.elm" main "* toFloat" 1 0).Split("\n\n")[0]
    )
    // Something without a name shows the type of the whole expression.
    Assert.Equal("```elm\nFloat\n```", hover "Main.elm" main "size.width" 1 7)
    // Between two names that touch, the second is meant.
    let touching = "module Main exposing (..)\n\na = 1\n\nb = a+a\n"
    session.Editor.Open("src/Main.elm", touching)
    Assert.StartsWith("```elm\n(+) :", hover "Main.elm" touching "+" 1 0)
    session.Editor.Change("src/Main.elm", main)
    // After a character that takes two units of UTF-16.
    Assert.Equal("```elm\nCircle : Float -> Shapes.Shape\n```", hover "Main.elm" main "Circle" 1 0)

[<Fact>]
let ``the libraries that dotelm.json names are found`` () =
    let main = "module Main exposing (..)\n\nimport Plant\n\nnow = Plant.level\n"
    use session =
        ready [
            "Main.elm", main
            "../dotelm.json", """{ "libraries": [ "plant" ] }"""
            "../plant/elm.json",
            """{ "type": "package", "name": "local/plant", "version": "1.0.0", "exposed-modules": [ "Plant" ],
                 "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" } }"""
            "../plant/src/Plant.elm",
            "foreign module Plant exposing (level)\n\nimport Task exposing (Task)\n\n\nlevel : Task String Int\n"
        ]
    let answer = session.Editor.Ask("textDocument/hover", session.At("Main.elm", main, "Plant.level", 1, 7))
    Assert.Contains("level : Platform.Task String Int", textOf answer)

[<Fact>]
let ``definitions and references are found, also in libraries`` () =
    use session = ready both
    let definition file text part nth inside =
        session.Editor.Ask("textDocument/definition", session.At(file, text, part, nth, inside))
    Assert.Equal("Shapes.elm 12:0-4", shown (definition "Main.elm" main "area" 2 1))
    Assert.Equal("Shapes.elm 6:6-12", shown (definition "Main.elm" main "Circle" 1 3))
    Assert.Equal("Shapes.elm 0:7-13", shown (definition "Main.elm" main "Shapes" 1 0))
    Assert.Equal("Main.elm 12:8-12", shown (definition "Main.elm" main "each" 2 0))
    let library = definition "Main.elm" main "List.map" 1 5
    let path = Uri(library.GetProperty("uri").GetString()).LocalPath
    Assert.EndsWith("List.elm", path)
    let line = library.GetProperty("range").GetProperty("start").GetProperty("line").GetInt32()
    Assert.StartsWith("map :", (File.ReadAllLines path)[line])
    Assert.Equal(JsonValueKind.Null, (definition "Main.elm" main "\"" 1 0).ValueKind)

    let references (declaration: bool) part nth =
        let at = JsonSerializer.SerializeToElement(session.At("Main.elm", main, part, nth, 0))
        let places =
            session.Editor.Ask(
                "textDocument/references",
                {|
                    textDocument = at.GetProperty "textDocument"
                    position = at.GetProperty "position"
                    context = {| includeDeclaration = declaration |}
                |}
            )
        [ for place in places.EnumerateArray() -> shown place ]
    Assert.Equal<string list>(
        [
            "Shapes.elm 0:41-45"
            "Shapes.elm 12:0-4"
            "Shapes.elm 13:0-4"
            "Main.elm 3:46-50"
            "Main.elm 5:34-38"
            "Main.elm 12:21-25"
        ],
        references true "area" 2
    )
    Assert.Equal<string list>(
        [ "Shapes.elm 0:41-45"; "Main.elm 3:46-50"; "Main.elm 5:34-38"; "Main.elm 12:21-25" ],
        references false "area" 2
    )
    // A record's type and its constructor are one thing.
    Assert.Equal(5, (references true "Size" 1).Length)

/// Each rule is read with the names that it uses, so a name is read several times. It is still one name.
[<Fact>]
let ``a name for the rules is found in all of them`` () =
    let text =
        "module Main exposing (..)\n\nscan level =\n    returns ( next, on )\n    let\n        isLow = level < 30\n"
        + "    ensures not on || not isLow\n    ensures next == on || isLow\n    ( level > 30, level > 30 )\n"
    use session = ready [ "Main.elm", text ]
    let references part nth =
        let at = JsonSerializer.SerializeToElement(session.At("Main.elm", text, part, nth, 0))
        let places =
            session.Editor.Ask(
                "textDocument/references",
                {|
                    textDocument = at.GetProperty "textDocument"
                    position = at.GetProperty "position"
                    context = {| includeDeclaration = true |}
                |}
            )
        [ for place in places.EnumerateArray() -> shown place ] |> List.sort
    for nth in 1..3 do
        Assert.Equal<string list>([ "Main.elm 5:8-13"; "Main.elm 6:26-31"; "Main.elm 7:26-31" ], references "isLow" nth)
    Assert.Equal<string list>([ "Main.elm 3:14-18"; "Main.elm 7:12-16" ], references "next" 2)

[<Fact>]
let ``files and the project have outlines`` () =
    use session = ready both
    let outline =
        session.Editor.Ask(
            "textDocument/documentSymbol",
            {| textDocument = {| uri = session.Editor.Uri "src/Shapes.elm" |} |}
        )
    let rec write (item: JsonElement) =
        let line (name: string) (side: string) = item.GetProperty(name).GetProperty(side).GetProperty("line").GetInt32()
        let inside = [ for child in item.GetProperty("children").EnumerateArray() -> write child ]
        let name = item.GetProperty("name").GetString()
        let start = line "range" "start"
        let finish = line "range" "end"
        let selection = line "selectionRange" "start"
        let joined = String.Join(", ", inside)
        $"{name} {start}-{finish}@{selection}" + (if inside.IsEmpty then "" else $"({joined})")
    Assert.Equal<string list>(
        [
            "Shape 5-7@5(Circle 6-6@6, Square 7-7@7)"
            "Size 9-9@9"
            "area 12-16@13"
            "double 18-19@19"
            "hidden 21-22@22"
        ],
        [ for item in outline.EnumerateArray() -> write item ]
    )
    let found = session.Editor.Ask("workspace/symbol", {| query = "SI" |})
    Assert.Equal<string list>(
        [ "Main.size"; "Shapes.Size" ],
        [
            for item in found.EnumerateArray() ->
                let container = item.GetProperty("containerName").GetString()
                let name = item.GetProperty("name").GetString()
                $"{container}.{name}"
        ]
        |> List.sort
    )

[<Fact>]
let ``renaming changes every place, or says why it cannot`` () =
    use session = ready both
    let rename file text part nth (name: string) =
        let at = JsonSerializer.SerializeToElement(session.At(file, text, part, nth, 0))
        let reply =
            session.Editor.Reply(
                session.Editor.Post(
                    "textDocument/rename",
                    {|
                        textDocument = at.GetProperty "textDocument"
                        position = at.GetProperty "position"
                        newName = name
                    |}
                )
            )
        match reply.TryGetProperty "error" with
        | true, error -> error.GetProperty("message").GetString()
        | _ ->
            let apply (text: string) (edits: JsonElement) =
                let lines = text.Split '\n'
                for edit in
                    edits.EnumerateArray()
                    |> Seq.sortByDescending (fun edit ->
                        let start = edit.GetProperty("range").GetProperty "start" in
                        start.GetProperty("line").GetInt32(), start.GetProperty("character").GetInt32()) do
                    let place (side: string) =
                        let found = edit.GetProperty("range").GetProperty side in
                        found.GetProperty("line").GetInt32(), found.GetProperty("character").GetInt32()
                    let (line, from), (_, until) = place "start", place "end"
                    lines[line] <-
                        lines[line].Substring(0, from)
                        + edit.GetProperty("newText").GetString()
                        + lines[line].Substring until
                String.Join("\n", lines)
            String.Join(
                "|",
                [
                    for change in reply.GetProperty("result").GetProperty("changes").EnumerateObject() do
                        let file = Path.GetFileName(Uri(change.Name).LocalPath)
                        file + ":" + apply (both |> List.find (fst >> (=) file) |> snd) change.Value
                ]
                |> List.sort
            )
    Assert.Equal(
        "Main.elm:" + main.Replace("area", "paint") + "|Shapes.elm:" + shapes.Replace("area", "paint"),
        rename "Main.elm" main "area" 2 "paint"
    )
    Assert.Equal(
        "Main.elm:" + main.Replace("Size", "Extent") + "|Shapes.elm:" + shapes.Replace("Size", "Extent"),
        rename "Shapes.elm" shapes "Size" 2 "Extent"
    )
    Assert.Equal("Main.elm:" + main.Replace("each", "one"), rename "Main.elm" main "each" 1 "one")
    Assert.Equal(
        "Main.elm:" + main.Replace("double", "twice") + "|Shapes.elm:" + shapes.Replace("double", "twice"),
        rename "Shapes.elm" shapes "double" 3 "twice"
    )

    Assert.Equal(
        "'Area' cannot replace 'area': a name here is letters, digits and _, starting with a small letter.",
        rename "Main.elm" main "area" 2 "Area"
    )
    Assert.Contains("cannot replace", rename "Main.elm" main "area" 2 "a b")
    Assert.Equal("'width' is also a field's name in a pattern here.", rename "Main.elm" main "width" 3 "breadth")
    Assert.StartsWith("sum belongs to elm/core@", rename "Main.elm" main "sum" 1 "add")
    Assert.Equal("A module is named by its file. Move the file to rename it.", rename "Main.elm" main "S.double" 1 "T")
    Assert.Equal("'case' already means something where 'each' is used.", rename "Main.elm" main "each" 1 "case")
    Assert.StartsWith("This would be an error: src/Main.elm:11:1: R004", rename "Main.elm" main "total" 1 "size")

[<Fact>]
let ``a name that would be taken for another is refused`` () =
    let text = "module Main exposing (..)\n\nhidden = 1\n\nback = negate 1\n"
    use session = ready [ "Main.elm", text ]
    let at = JsonSerializer.SerializeToElement(session.At("Main.elm", text, "hidden", 1, 0))
    let reply =
        session.Editor.Reply(
            session.Editor.Post(
                "textDocument/rename",
                {|
                    textDocument = at.GetProperty "textDocument"
                    position = at.GetProperty "position"
                    newName = "negate"
                |}
            )
        )
    Assert.Equal(
        "'negate' already means something where 'hidden' is used.",
        reply.GetProperty("error").GetProperty("message").GetString()
    )

[<Fact>]
let ``renaming is refused while a file that may use the name cannot be read`` () =
    let shapes = "module Shapes exposing (..)\n\ndouble n = n * 2\n"
    let main = "module Main exposing (..)\n\nimport Shapes\n\nfour = (Shapes.double 2\n"
    use session = ready [ "Shapes.elm", shapes; "Main.elm", main ]
    let at = JsonSerializer.SerializeToElement(session.At("Shapes.elm", shapes, "double", 1, 0))
    let reply =
        session.Editor.Reply(
            session.Editor.Post(
                "textDocument/rename",
                {|
                    textDocument = at.GetProperty "textDocument"
                    position = at.GetProperty "position"
                    newName = "twice"
                |}
            )
        )
    Assert.Equal(
        "src/Main.elm cannot be read completely. Correct its syntax first.",
        reply.GetProperty("error").GetProperty("message").GetString()
    )

[<Fact>]
let ``completion works in the middle of a change`` () =
    use session = ready both
    let complete (unfinished: string) =
        let text = main + unfinished.Replace("|", "")
        session.Editor.Change("src/Main.elm", text)
        let at = main.Length + unfinished.IndexOf '|'
        let before = text.Substring(0, at)
        session.Editor.Ask(
            "textDocument/completion",
            {|
                textDocument = {| uri = session.Editor.Uri "src/Main.elm" |}
                position = {|
                    line = before |> Seq.filter ((=) '\n') |> Seq.length
                    character = at - (before.LastIndexOf '\n' + 1)
                |}
            |}
        )
    session.Editor.Open("src/Main.elm", main)
    let has wanted found =
        for name in wanted do
            Assert.Contains(name, (found: string list))
    let lacks unwanted found =
        for name in unwanted do
            Assert.DoesNotContain(name, (found: string list))

    let found = labels (complete "\nnew inner =\n    let other = 1 in |\n")
    has [ "inner"; "other"; "total"; "Circle"; "area"; "S"; "List"; "negate"; "Just" ] found
    lacks [ "double"; "hidden"; "each"; "completion"; "map" ] found
    Assert.Equal<string list>(
        [ "Circle"; "Shape"; "Size"; "Square"; "area"; "double" ],
        labels (complete "\nnew = S.|\n") |> List.sortWith (fun a b -> String.CompareOrdinal(a, b))
    )
    Assert.Equal<string list>([ "height"; "width" ], labels (complete "\nnew = size.|\n"))
    Assert.Equal<string list>([ "height"; "width" ], labels (complete "\nnew = size.wi|\n"))
    has [ "length"; "fromInt" ] (labels (complete "\nnew = case String.le| of\n"))
    has [ "Size"; "Shape"; "Int" ] (labels (complete "\nnew : |\nnew = 1\n"))
    let text = "module Main exposing (..)\nimport Shapes exposing (ar"
    session.Editor.Change("src/Main.elm", text)
    has
        [ "area"; "Shape" ]
        (labels (
            session.Editor.Ask(
                "textDocument/completion",
                {|
                    textDocument = {| uri = session.Editor.Uri "src/Main.elm" |}
                    position = {| line = 1; character = 26 |}
                |}
            )
        ))
    session.Editor.Change("src/Main.elm", "module Main exposing (..)\nimport Sh\n")
    has
        [ "Shapes"; "Json.Decode" ]
        (labels (
            session.Editor.Ask(
                "textDocument/completion",
                {|
                    textDocument = {| uri = session.Editor.Uri "src/Main.elm" |}
                    position = {| line = 1; character = 7 |}
                |}
            )
        ))

[<Fact>]
let ``errors follow the text as it is typed, and files as they come and go`` () =
    use session = ready [ "Shapes.elm", shapes; "Main.elm", signed ]
    let editor = session.Editor
    let path name = Path.Combine(session.Folder, "src", name)
    editor.Open("src/Shapes.elm", shapes)
    // Nothing was wrong, so nothing is said until something is.
    // A change that is right in itself, and wrong for who uses it.
    editor.Change(
        "src/Shapes.elm",
        shapes.Replace("double : number -> number\ndouble x = x * 2", "double : a -> String\ndouble x = \"\"")
    )
    Assert.Equal<(string * string list) list>([ "Main.elm", [ "14:42 T001" ] ], session.Errors 1)
    // A file that cannot be read. What is said is about the text on the screen and not the one on the disk. Who uses it is
    // told nothing, because what it offers is not known.
    editor.Change("src/Shapes.elm", shapes + "\nbroken = (1\n")
    let found = session.Errors 2
    Assert.Equal(("Main.elm", []), found[0])
    Assert.Equal("Shapes.elm", fst found[1])
    Assert.NotEmpty(snd found[1])
    // What can still be read is still answered.
    Assert.StartsWith(
        "```elm\narea : Shapes.Shape -> Float",
        textOf (editor.Ask("textDocument/hover", session.At("Main.elm", signed, "area", 2, 1)))
    )
    editor.Change("src/Shapes.elm", shapes)
    Assert.Equal<(string * string list) list>([ "Shapes.elm", [] ], session.Errors 1)
    // Closing without saving brings the file back.
    editor.Change("src/Shapes.elm", "module Shapes exposing (..)\nx = 1\n")
    Assert.Equal("Main.elm", fst (session.Errors 1).Head)
    editor.Notify("textDocument/didClose", {| textDocument = {| uri = editor.Uri "src/Shapes.elm" |} |})
    Assert.Equal<(string * string list) list>([ "Main.elm", [] ], session.Errors 1)

    let watched = fun () -> editor.Notify("workspace/didChangeWatchedFiles", {| changes = [||] |})
    File.WriteAllText(path "Extra.elm", "module Extra exposing (..)\nx : Int\nx = 'a'\n")
    watched ()
    Assert.Equal<(string * string list) list>([ "Extra.elm", [ "2:4 T001" ] ], session.Errors 1)
    // The file under an open one may change, and what is on the screen still counts.
    editor.Open("src/Shapes.elm", shapes)
    File.WriteAllText(path "Shapes.elm", "module Shapes exposing (..)\nx = 1\n")
    File.Delete(path "Extra.elm")
    watched ()
    Assert.Equal<(string * string list) list>([ "Extra.elm", [] ], session.Errors 1)
    Assert.Equal((0, ""), editor.Leave())

[<Fact>]
let ``requests are answered about the latest text, or not at all`` () =
    use session = ready both
    let editor = session.Editor
    editor.Open("src/Main.elm", main)
    let text version = "module Main exposing (..)\n" + String('\n', version) + $"value{version} = {version}\n"
    let outline = {| textDocument = {| uri = editor.Uri "src/Main.elm" |} |}
    let asked = [
        for version in 1..40 do
            editor.Change("src/Main.elm", text version)
            version, editor.Post("textDocument/documentSymbol", outline)
    ]
    for version, id in asked do
        let item = editor.Reply(id).GetProperty("result").EnumerateArray() |> Seq.exactlyOne
        Assert.Equal($"value{version}", item.GetProperty("name").GetString())
        Assert.Equal(version + 1, item.GetProperty("range").GetProperty("start").GetProperty("line").GetInt32())
    let first = editor.Post("workspace/symbol", {| query = "" |})
    let second = editor.Post("textDocument/nonsense", {| |})
    editor.Notify("$/cancelRequest", {| id = 100000 |})
    Assert.True(editor.Reply(first).TryGetProperty("result") |> fst)
    Assert.Equal(-32601, editor.Reply(second).GetProperty("error").GetProperty("code").GetInt32())
    Assert.Equal((0, ""), editor.Leave())

[<Fact>]
let ``the project is found from a file, and watched if the editor can`` () =
    use session =
        new EditorSession(
            both,
            [],
            fun _ -> {|
                processId = 1
                rootUri = null
                capabilities = {| workspace = {| didChangeWatchedFiles = {| dynamicRegistration = true |} |} |}
            |}
        )
    let abilities = session.Initialize().GetProperty "capabilities"
    Assert.True(abilities.GetProperty("hoverProvider").GetBoolean())
    session.Editor.Notify("initialized", {| |})
    Assert.Equal("client/registerCapability", session.Editor.Hear().GetProperty("method").GetString())
    session.Editor.Open("src/Main.elm", main.Replace("Size 1 2", "Size 1 'a'"))
    Assert.Equal<(string * string list) list>([ "Main.elm", [ "8:14 T001" ] ], session.Errors 1)

[<Fact>]
let ``formatting a document returns one whole-file edit`` () =
    use session = ready both
    let editor = session.Editor
    let text = "module Main exposing (..)\n\n\nf x=x+1\n"
    editor.Open("src/Main.elm", text)
    let whole =
        editor.Ask(
            "textDocument/formatting",
            {| textDocument = {| uri = editor.Uri "src/Main.elm" |}; options = {| tabSize = 4; insertSpaces = true |} |}
        )
    let edits = whole.EnumerateArray() |> Seq.toList
    let edit = Assert.Single edits
    Assert.Contains("f x =\n    x + 1", edit.GetProperty("newText").GetString())
