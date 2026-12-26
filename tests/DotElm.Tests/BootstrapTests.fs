module DotElm.Tests.BootstrapTests

open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

[<Fact>]
let ``every library module checks, and offers the types its documentation promises`` () =
    let results = checkAll (build (files ())) []
    Assert.True((errors results).IsEmpty, Diagnostics.text (errors results))
    Assert.True(results.Interfaces.Count >= 43)
    for home, name, expected in
        [
            "List", "map", "(a -> b) -> List a -> List b"
            "Dict", "get", "comparable -> Dict.Dict comparable a -> Maybe.Maybe a"
            "Array", "indexedMap", "(Int -> a -> b) -> Array.Array a -> Array.Array b"
            "Bytes.Decode", "loop", "a -> (a -> Bytes.Decode.Decoder (Bytes.Decode.Step a b)) -> Bytes.Decode.Decoder b"
            "Json.Decode", "andThen", "(a -> Json.Decode.Decoder b) -> Json.Decode.Decoder a -> Json.Decode.Decoder b"
            "Random", "step", "Random.Generator a -> Random.Seed -> (a, Random.Seed)"
            "Time", "every", "Float -> (Time.Posix -> a) -> Platform.Sub.Sub a"
            "Http",
            "task",
            "{ body : Http.Body, headers : List Http.Header, method : String, resolver : Http.Resolver a b, timeout : Maybe.Maybe Float, url : String } -> Platform.Task a b"
        ] do
        Assert.Equal(
            $"{home}.{name} : {expected}",
            $"{home}.{name} : {TypeText.scheme (contract home results).Values[name].Scheme}"
        )

// ---- A damaged catalog

let private bytesFile, httpFile, timeFile, jsonFile =
    "library-signatures/elm-bytes.txt",
    "library-signatures/elm-http.txt",
    "library-signatures/elm-time.txt",
    "library-signatures/elm-json.txt"
let private says path line expected found (problems: Diagnostic list) =
    match problems with
    | problem :: _ ->
        Assert.Equal(("K002", path, expected, found), (problem.Code, problem.Path, problem.Expected, problem.Found))
        Assert.Equal(line, problem.Range.Start.Line)
    | [] -> failwith "the catalog was accepted"
let private lineOf (text: string) path (files: Map<string, string>) =
    1 + (files[path].Split '\n' |> Array.findIndex (fun line -> line.StartsWith(text, System.StringComparison.Ordinal)))

[<Fact>]
let ``loading names the entry that is wrong`` () =
    let files = files ()
    let at text path = lineOf text path files
    let damaged path before after = change path before after files |> problemsOf
    damaged timeFile "Elm.Kernel.Time.here : ()" "Elm.Kernel.Time.here : Zone"
    |> says
        timeFile
        (at "Elm.Kernel.Time.here" timeFile)
        "fully qualified type"
        "unknown type 'Zone', where a declared type should be"
    damaged timeFile "    in Time.here\n" "    in Time.here Time.every\n"
    |> says timeFile (at "Elm.Kernel.Time.here" timeFile) "declaration that uses Elm.Kernel.Time.here" "'Time.every'"
    damaged timeFile "    in Time.here\n" ""
    |> says timeFile (at "Elm.Kernel.Time.here" timeFile) "declarations that use Elm.Kernel.Time.here" "none"
    damaged httpFile "in Http.stringPart" "in Http.stringPart Http.filePart"
    |> says
        httpFile
        (at "Elm.Kernel.Http.pair#filePart" httpFile)
        "one signature for Elm.Kernel.Http.pair in Http.filePart"
        "2 signatures"
    damaged timeFile "manager Time\n" "" |> says timeFile 2 "manager Time" "no entry"
    damaged timeFile "package elm/time 1.0.0" "package elm/time 1.0.1"
    |> says timeFile 2 "elm/time 1.0.1" "elm/time 1.0.0"
    damaged timeFile "\nmanager Time" "\nmanger Time" |> says timeFile 2 "manager Time" "no entry"
    damaged "vendor/elm-time/elm.json" "1.0.0 <= v < 2.0.0" "1.1.0 <= v < 2.0.0"
    |> says timeFile 2 "elm/core 1.1.0 <= v < 2.0.0" "1.0.5"
    damaged "vendor/elm-time/elm.json" "1.0.0 <= v < 2.0.0" "1.0.0 <= v < 1.0.5"
    |> says timeFile 2 "elm/core 1.0.0 <= v < 1.0.5" "1.0.5"
    damaged "vendor/elm-time/src/Time.elm" "type Posix = Posix Int" "type Posix = Posix Float"
    |> List.head
    |> fun problem ->
        Assert.StartsWith("source with SHA-256 ea4cd2d4", problem.Expected)
        Assert.Equal(at "module Time" timeFile, problem.Range.Start.Line)
    files.Remove "vendor/elm-time/src/Time.elm"
    |> problemsOf
    |> says timeFile (at "module Time" timeFile) "source file vendor/elm-time/src/Time.elm" "no such file"
    let profile = "library-signatures/profile.txt"
    damaged profile "slot subscription : Local" "slot subscriptions : Local"
    |> says httpFile (at "manager Http" httpFile) "known effect slot" "'subscription'"
    damaged profile "contents Set.Set " "contents Sets.Set "
    |> says profile (at "contents Set.Set" profile) "pinned module" "'Sets.Set'"
    damaged profile "List.List Array.Array" "List.List Array.Arrays"
    |> says profile (at "payload containers" profile) "declared type" "'Array.Arrays'"
    damaged profile "primitive Char = Char.Char\n" "" |> says profile 1 "primitive Char" "no entry"
    let emptied = problemsOf (files.Add(timeFile, ""))
    Assert.Contains(
        emptied,
        fun problem -> problem.Path = timeFile && problem.Expected = "package entry" && problem.Found = "nothing"
    )

let private failures files = checkAll (build files) [] |> errors

[<Fact>]
let ``a signature is trusted only where it is listed, and a wrong one shows`` () =
    let files = files ()
    let kernelErrors =
        change
            timeFile
            "Elm.Kernel.Time.here : () -> Platform.Task x Time.Zone\n    given customZone : (Basics.Int -> List.List era -> zone) -> () -> Platform.Task x zone\n    in Time.here\n"
            ""
            files
        |> failures
    Assert.Equal<(string * string * string) list>(
        [ "K001", "catalog signature", "Elm.Kernel.Time.here" ],
        kernelErrors |> List.map (fun item -> item.Code, item.Expected, item.Found)
    )
    let mismatch expected found path (diagnostics: Diagnostic list) =
        let first = diagnostics |> List.find (fun item -> item.Path = path)
        Assert.Equal(("T001", expected, found), (first.Code, first.Expected, first.Found))
    change
        "library-signatures/elm-core.txt"
        "Elm.Kernel.String.length : String.String -> Basics.Int"
        "Elm.Kernel.String.length : String.String -> String.String"
        files
    |> failures
    |> mismatch "String -> Int" "String -> String" "vendor/elm-core/src/String.elm"
    // The two kinds of bag, and bodies and parts, are the same JavaScript but not the same type.
    let core = "library-signatures/elm-core.txt"
    files
    |> change
        core
        "batch#command : List.List (Platform.Cmd.Cmd msg) -> Platform.Cmd.Cmd msg\n    in Platform.Cmd.batch"
        "batch#command : List.List (Platform.Sub.Sub msg) -> Platform.Sub.Sub msg\n    in Platform.Cmd.batch"
    |> failures
    |> mismatch
        "List (Platform.Cmd.Cmd a) -> Platform.Cmd.Cmd a"
        "List (Platform.Sub.Sub b) -> Platform.Sub.Sub b"
        "vendor/elm-core/src/Platform/Cmd.elm"
    files
    |> change httpFile "String.String -> String.String -> Http.Part" "String.String -> String.String -> Http.Body"
    |> failures
    |> mismatch "String -> String -> Http.Part" "String -> String -> Http.Body" "vendor/elm-http/src/Http.elm"

[<Fact>]
let ``private library code is checked too`` () =
    let encode = "vendor/elm-bytes/src/Bytes/Encode.elm"
    let found =
        files ()
        |> changeSource bytesFile encode "Elm.Kernel.Bytes.write_i8  mb offset n" "Elm.Kernel.Bytes.write_i8  mb True n"
        |> failures
    Assert.Equal<(string * string * string * string) list>(
        [ encode, "T001", "Int", "Bool" ],
        found |> List.map (fun item -> item.Path, item.Code, item.Expected, item.Found)
    )

// ---- Applications beside the libraries

let private judge marked =
    let fixture = MarkedSource.read marked
    let results = checkAll (build (files ())) [ fixture.Text ]
    fixture, errorsIn "Main" results
let private rejects marked expected =
    let fixture, result = judge marked
    CheckingFixtures.sameErrorsIn "Main.elm" fixture expected result
let private accepts marked = rejects marked []
let private error = CheckingFixtures.error

/// Models and people guess names. The advice then says which there are, so that nobody has to go and look.
[<Theory>]
[<InlineData("import Json", "x = 1", "Perhaps you mean Json.Decode, Json.Encode.")>]
[<InlineData("import Data.Dict", "x = 1", "Perhaps you mean Dict.")>]
[<InlineData("import Env", "x = 1", "These can be imported: Array, Basics, Bitwise,")>]
[<InlineData("", "x = Dict.empty", "Add this line to the imports: import Dict")>]
[<InlineData("", "x = Dicts.empty", "Perhaps you mean Dict.")>]
[<InlineData("import Platform", "x = Platform.none", "Or look in Platform.Cmd, Platform.Sub.")>]
[<InlineData("import File", "x = File.read", "exposes: decoder, lastModified,")>]
let ``a wrong name for a module gets the right one`` (import: string, body: string, advice: string) =
    let source = Libraries.moduleOf $"module Main exposing (..)\n{import}\n{body}\n"
    let _, reply = Session.empty Libraries.catalog.Value |> Session.update 1L [ Session.Replace source ]
    let error = Assert.Single reply.Diagnostics
    Assert.Contains(advice, error.Hint)

[<Fact>]
let ``an application has no library privileges`` () =
    rejects "«effect module Main where { command = X } exposing (..)»\ntype X a = X\n" [
        error 1 "R010" "ordinary application module" "effect module"
    ]
    rejects "module Main exposing (..)\nx = «Elm.Kernel.Basics.add»\n" [
        error 1 "R010" "public Elm value" "kernel value"
    ]
    rejects "module Main exposing (..)\nimport «Elm.Kernel.Basics»\nx = 1\n" [
        error 1 "R010" "public Elm module" "kernel module"
    ]
    rejects "module Main exposing (..)\nimport «Elm.JsArray»\nx = 1\n" [
        error 1 "R001" "visible module" "unexposed module 'Elm.JsArray'"
    ]
    rejects "module Main exposing (..)\nimport «Nowhere»\nx : Int\nx = «2:True»\n" [
        error 1 "R001" "visible module" "unknown module 'Nowhere'"
        error 2 "T001" "Int" "Bool"
    ]
    accepts
        "module Main exposing (..)\ntype Token = Token\nsame : Token -> Token\nsame token = case token of\n    Token -> Token\n"

[<Fact>]
let ``ports carry only what can cross them`` () =
    let app body = "port module Main exposing (..)\nimport Array exposing (Array)\nimport Json.Encode\n" + body
    accepts (
        app
            "port send : String -> Cmd msg\nport receive : (Int -> msg) -> Sub msg\nport all : { a : List (Array Float), b : (Bool, (), Json.Encode.Value), c : Maybe Int } -> Cmd msg\n"
    )
    let payload found = error 1 "R011" "closed serialisable port payload" found
    rejects (app "type Choice = Choice\nport send : «Choice -> Cmd msg»\n") [ payload "Main.Choice" ]
    rejects (app "port send : «Char -> Cmd msg»\n") [ payload "Char" ]
    rejects (app "port send : «a -> Cmd msg»\n") [ payload "a" ]
    rejects (app "port send : «{ r | x : Int } -> Cmd msg»\n") [ payload "{ r | x : Int }" ]
    rejects (app "port receive : «((Int -> Int) -> msg) -> Sub msg»\n") [ payload "Int -> Int" ]
    rejects (app "port send : «String -> Cmd String»\n") [
        error 1 "R011" "supported port shape" "String -> Platform.Cmd.Cmd String"
    ]
    rejects "module Main exposing (..)\n«port send : String -> Cmd msg»\n" [
        error 1 "R011" "port module" "ordinary module"
    ]

[<Fact>]
let ``one failed import leaves the rest of a project checked`` () =
    let results =
        checkAll (build (files ())) [
            "module A exposing (..)\nwrong = 1 + \"a\"\nfine = 1\n"
            "module B exposing (..)\nimport A\nuse = A.wrong\nother : Int\nother = True\n"
            "module C exposing (..)\nimport B\nuse = B.use\n"
            "module D exposing (..)\nd : Int\nd = False\n"
            "module E exposing (..)\nimport D\nimport List\nlength = List.length []\n"
        ]
    let summary name = errorsIn name results |> List.map (fun item -> item.Code, item.Expected, item.Found)
    Assert.Equal<(string * string * string) list>([ "T001", "number", "String" ], summary "A")
    Assert.Equal<(string * string * string) list>([ "T001", "Int", "Bool" ], summary "B")
    Assert.Empty(summary "C")
    Assert.Equal<bool list>(
        [ false; false; false; false; true ],
        [ "A"; "B"; "C"; "D"; "E" ] |> List.map (fun name -> published name results)
    )

[<Fact>]
let ``the outdated test suite shipped with the JSON library is rejected`` () =
    let files = files ()
    let results =
        checkAll (build files) [
            System.IO.File.ReadAllText(System.IO.Path.Combine(root, "vendor/elm-json/tests/Json.elm"))
            "module Test exposing (..)\nimport Expect\ntype Test = Test\ndescribe : String -> List Test -> Test\ndescribe _ _ = Test\ntest : String -> (() -> Expect.Expectation) -> Test\ntest _ _ = Test\n"
            "module Expect exposing (..)\ntype Expectation = Expectation\nequal : a -> a -> Expectation\nequal _ _ = Expectation\npass : Expectation\npass = Expectation\nfail : String -> Expectation\nfail _ = Expectation\n"
        ]
    let found =
        errorsIn "Test.Json" results
        |> List.map (fun item -> item.Range.Start.Line, item.Code, item.Expected, item.Found)
    // It was written when a failed decoder gave a String.
    Assert.Equal<(int * string * string * string) list>(
        [
            53, "T001", "Result.Result String a", "Result.Result Json.Decode.Error (Dict.Dict String Float)"
            75, "T001", "String", "Json.Decode.Error"
            82, "T001", "String", "Json.Decode.Error"
        ],
        found
    )

[<Fact>]
let ``libraries are configured by data, so renaming everything in it changes nothing`` () =
    let rename (text: string) =
        [ "subscription", "parcel"; "command", "route"; "MySub", "Engine"; "MyCmd", "Lorry" ]
        |> List.fold
            (fun (text: string) (before, after) ->
                System.Text.RegularExpressions.Regex.Replace(text, $@"\b{before}\b", after))
            text
    let before = files ()
    let after = before |> Map.map (fun _ text -> rename text)
    let hash (text: string) =
        System.Convert.ToHexStringLower(
            System.Security.Cryptography.SHA256.HashData(System.Text.Encoding.UTF8.GetBytes text)
        )
    let repinned =
        after
        |> Map.map (fun path text ->
            if path.StartsWith "library-signatures/" then
                before |> Map.fold (fun (text: string) source old -> text.Replace(hash old, hash after[source])) text
            else
                text)
    let schemes files =
        let results = checkAll (build files) []
        Assert.True((errors results).IsEmpty, Diagnostics.text (errors results))
        [
            for KeyValue(id, contract) in results.Interfaces do
                for KeyValue(name, info) in contract.Values do
                    $"{id.Name}.{name} : {TypeText.scheme info.Scheme}"
        ]
    Assert.Equal<string list>(schemes before, schemes repinned)
    // And nothing in the compiler itself mentions what those names stand for.
    for path in
        System.IO.Directory.GetFiles(
            System.IO.Path.Combine(root, "src/DotElm.Compiler"),
            "*.fs",
            System.IO.SearchOption.AllDirectories
        ) do
        Assert.DoesNotMatch(
            @"\b(Cmd|Sub|Task|Http|Posix|Router|onEffects|subscriptions|command|subscription)\b",
            System.IO.File.ReadAllText path
        )

[<Fact>]
let ``the key of a module changes only with what configures it`` () =
    let files = files ()
    let key package files =
        System.Convert.ToHexString(Bootstrap.policyKey (build files) { Package = package; Name = [ "X" ] })
    let elsewhere = files |> change timeFile "-- The kernel counts" "-- It counts"
    Assert.Equal(key "app" files, key "app" elsewhere)
    Assert.Equal(key "elm/url@1.0.0" files, key "elm/url@1.0.0" elsewhere)
    Assert.NotEqual<string>(key "elm/time@1.0.0" files, key "elm/time@1.0.0" elsewhere)
    Assert.NotEqual<string>(
        key "app" files,
        files |> change "library-signatures/profile.txt" "import Tuple\n" "" |> key "app"
    )

[<Fact>]
let ``a requires inside an if is one error, not three`` () =
    let source =
        "module Main exposing (f)\nf : Int -> Int\nf n =\n    if n > 0 then\n        requires n > 0\n        n\n    else\n        n\n"
    let reply = Session.check [ moduleOf source ] (build (files ()))
    Assert.Equal<string list>([ "R018" ], reply.Diagnostics |> List.map _.Code)
