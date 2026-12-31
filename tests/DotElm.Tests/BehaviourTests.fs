/// What programs do: order, laziness, polymorphism, recursion and deep nesting.
module DotElm.Tests.BehaviourTests

open System
open System.Threading
open DotElm.Tests.Generated
open Xunit

/// The values expected below, written as `Debug.toString` writes them.
[<NoEquality; NoComparison>]
type private Value =
    | Int of int64
    | Float of float
    | Bool of bool
    | Char of int
    | String of string
    | Unit
    | Tuple of Value list
    | List of Value list
    | Case of string * Value list
    | Record of Map<string, Value>
    | Function of arity: int * (Value list -> Value)

/// As `Debug.toString` writes it.
let rec private show value =
    let quoted quote (text: string) =
        let inside =
            text
            |> String.collect (fun unit ->
                match unit with
                | '\\' -> "\\\\"
                | '\n' -> "\\n"
                | '\t' -> "\\t"
                | '\r' -> "\\r"
                | _ when string unit = quote -> "\\" + quote
                | _ -> string unit)
        quote + inside + quote
    match value with
    | Int number -> string number
    | Float number -> DotElm.Display.Real number
    | Bool item -> string item
    | Char code -> quoted "'" (Char.ConvertFromUtf32 code)
    | String text -> quoted "\"" text
    | Unit -> "()"
    | Tuple items -> "(" + String.Join(",", List.map show items) + ")"
    | List items -> "[" + String.Join(",", List.map show items) + "]"
    | Case(name, items) ->
        String.Join(
            " ",
            name
            :: [
                for item in items ->
                    match item with
                    | Case(_, _ :: _) -> $"({show item})"
                    | Char 32 -> "(' ')"
                    | _ -> show item
            ]
        )
    | Record fields when fields.IsEmpty -> "{}"
    | Record fields ->
        "{ " + String.Join(", ", [ for KeyValue(name, item) in fields -> $"{name} = {show item}" ]) + " }"
    | Function _ -> "<function>"

let private listening = AsyncLocal<ResizeArray<string>>()
/// `Debug.log` has one place to write to. Other tests run beside these, and what they write goes where it went.
let private place =
    lazy
        (let before = DotElm.Core.Debugging.Log
         DotElm.Core.Debugging.Log <-
             fun line ->
                 match listening.Value with
                 | null -> before.Invoke line
                 | heard -> heard.Add line)

/// Does the work, and gives with its result every line that `Debug.log` wrote in it.
let private hearing (work: unit -> 'A) =
    place.Force()
    let heard = ResizeArray<string>()
    listening.Value <- heard
    try
        let result = work ()
        result, List.ofSeq heard
    finally
        listening.Value <- null

/// Runs `it` in module M and hears every `Debug.log` as it happens.
let private givesInOrders (expected: Value, _log: string, compiledLog: string) body =
    let shown, lines = hearing (fun () -> (program body).Show("M", "it"))
    let heard = lines |> List.map (fun line -> line.Substring(0, line.IndexOf ':'))
    Assert.Equal((show expected, compiledLog), (shown, String.Join("", heard)))

/// The order is the same too.
let private gives (expected, log) body = givesInOrders (expected, log, log) body

[<Fact>]
let ``empty record patterns match records without binding fields`` () =
    let body =
        """
keep {} = 7

it =
    let
        {} = { ignored = True }
    in
    ( keep {}
    , (\{} -> 8) { ignored = False }
    , case { label = "record" } of
        {} -> 9
    )
"""
    Assert.Equal("(7,8,9)", (program body).Show("M", "it"))

[<Theory>]
[<InlineData("Int",
             "999",
             "let\n                    _ = Debug.log \"identity\" inner.identity\n"
             + "                in\n                found",
             "done",
             "identity: Identity 999")>]
[<InlineData("Int", "999", "Debug.toString inner.identity", "Identity 999", "")>]
[<InlineData("Float", "0 / 0", "if inner.identity == inner.identity then \"same\" else \"different\"", "same", "")>]
[<InlineData("Float", "0 / 0", "if inner.identity /= inner.identity then \"different\" else \"same\"", "same", "")>]
let ``generic observers see the wrapper in a nested record taken from a tuple`` kind argument observe expected log =
    let body =
        $"""module Observe exposing (it)

type Identity = Identity {kind}

it : metadata -> String
it metadata =
    let
        innerValue = {{ identity = Identity ({argument}) }}
        outerValue = {{ name = "test", inner = innerValue, extra = metadata }}
        members = [ ( 0, outerValue ), ( 1, outerValue ) ]

        sibling entry found =
            let
                member = Tuple.second entry
                inner = member.inner
            in
                {observe}
    in
    List.foldl sibling "done" members
"""
    let answer, heard =
        hearing (fun () ->
            let image = running [ Libraries.source "Observe" body ]
            let run = image.Assembly.GetType("Observe").GetMethod("it").MakeGenericMethod(typeof<bool>)
            run.Invoke(null, [| true |]) :?> string)
    let logs = if log = "" then [] else [ log; log ]
    Assert.Equal((expected, logs), (answer, heard))

[<Fact>]
let ``a task working out a view logs the constructor in a nested record`` () =
    let view =
        """module View exposing (view)

import Html


type Label = Label Int


view =
    let
        inner = { label = Label 321 }
        outer = { name = "sample", inner = inner, size = 3 }
        entries = [ ( 0, outer ), ( 1, outer ) ]

        visit entry count =
            let
                member = Tuple.second entry
                details = member.inner
                _ = Debug.log "label" details.label
            in
            count + 1

        countFound = List.foldl visit 0 entries
    in
    Html.text "done"
"""
    let main =
        """module Main exposing (main)

import Task exposing (Task)
import View


main : Task String ()
main =
    let
        _ = View.view
    in
    Task.succeed ()
"""
    let image = finished [ Libraries.source "Main" main; Libraries.source "View" view ] "Main.main" |> Generated.Running
    let code, heard = hearing (fun () -> DotElm.Host.Run(image.Program, DotElm.Services.None).GetAwaiter().GetResult())
    Assert.Equal(0, code)
    Assert.Equal<string list>([ "label: Label 321"; "label: Label 321" ], heard)

let private logged = "t name x = Debug.log name x\n"

[<Fact>]
let ``the loops for lists call their function in the order of elm/core's own code`` () =
    let list items = String.Join("", List.map string items)
    let cases = [ for number in [ 1..9 ] @ [ 2100 ] -> $"    {number} -> \"{number}\"\n" ]
    let logged = logged + "named x = case x of\n" + String.Join("", cases) + "    _ -> \"?\"\n"
    for size in [ 0; 1; 2; 3; 4; 5; 9 ] do
        let up, down = list [ 1..size ], list (List.rev [ 1..size ])
        let sum = int64 (List.sum [ 1..size ])
        let body = logged + $"s x = t (named x) x\nxs = List.range 1 {size}\n"
        gives (Int(sum + int64 size), down) (body + "it = List.map (\\x -> s x + 1) xs |> List.reverse |> List.sum")
        gives
            (Int(sum - (if size > 1 then 2L else 0L)), down)
            (body + "it = List.filter (\\x -> s x /= 2) xs |> List.reverse |> List.sum")
        gives (Int sum, down) (body + "it = List.foldr (\\x y -> s x + y) 0 xs")
        gives (Int sum, up) (body + "it = List.foldl (\\x y -> s x + y) 0 xs")
        // A function that takes one argument and gives another function.
        gives (Int sum, up) (body + "it = List.foldl (\\x -> let f y = s x + y in f) 0 xs")
        gives (Int sum, down) (body + "it = List.foldr (\\x -> let f y = s x + y in f) 0 xs")
        gives (Int(int64 size), "") (body + "it = List.length (List.reverse xs)")
        gives (Int sum, up) (body + "it = List.foldr (\\x y -> s x + y) 0 (List.reverse xs)")
    // Beyond 2,000 items elm/core goes another way.
    let long = logged + "xs = List.range 1 2500\ns x = if x == 1 || x == 2100 then t (named x) x else x\n"
    gives (Int 3126250L, "21001") (long + "it = List.map s xs |> List.reverse |> List.sum")
    gives (Int 3126250L, "21001") (long + "it = List.filter (\\x -> s x > 0) xs |> List.reverse |> List.sum")

[<Fact>]
let ``functions in one loop take each item through all of them`` () =
    let body = logged + "named x = if x == 1 then \"1\" else if x == 2 then \"2\" else \"3\"\n"
    let row =
        "it = List.range 1 3 |> List.map (\\x -> t (named x) x) |> List.filter (\\x -> t \"f\" x /= 2) |> List.sum"
    givesInOrders (Int 4L, "321fff", "1f2f3f") (body + row)

[<Fact>]
let ``what runs, runs once and in order`` () =
    // Arguments, operands, fields and updates go in the order they are written, whatever the fields are called.
    gives (Int 6L, "abc") (logged + "f a b c = a + b + c\nit = f (t \"a\" 1) (t \"b\" 2) (t \"c\" 3)")
    // Also when the function takes fewer, and gives another function.
    gives (Int 6L, "abcf") (logged + "f a b = t \"f\" (\\c -> a + b + c)\nit = f (t \"a\" 1) (t \"b\" 2) (t \"c\" 3)")
    gives (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za") (logged + "it = { z = t \"z\" 1, a = t \"a\" 2 }")
    gives
        (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za")
        (logged + "type alias R = { z : Int, a : Int }\nit = R (t \"z\" 1) (t \"a\" 2)")
    gives
        (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za")
        (logged + "type alias R = { z : Int, a : Int }\nit = (t \"z\" 1 |> R) (t \"a\" 2)")
    gives
        (Value.Record(Map [ "a", Int 4L; "b", Int 0L; "z", Int 3L ]), "za")
        (logged + "r = { a = 1, b = 0, z = 2 }\nit = { r | z = t \"z\" 3, a = t \"a\" 4 }")
    // A subject is looked at once, and only the branch that applies runs.
    gives
        (Int 2L, "sb")
        (logged
         + "it = case t \"s\" (Just 2) of\n        Nothing -> t \"a\" 1\n        Just 1 -> t \"c\" 1\n        Just n -> t \"b\" n")
    gives (Int 1L, "ca") (logged + "it = if t \"c\" True then t \"a\" 1 else t \"b\" 2")

[<Fact>]
let ``only an operator between its sides can skip the right one`` () =
    gives (Bool false, "a") (logged + "it = t \"a\" False && t \"b\" True")
    gives (Bool true, "a") (logged + "it = t \"a\" True || t \"b\" False")
    gives (Bool true, "ab") (logged + "it = t \"a\" True && t \"b\" True")
    gives (Bool false, "ab") (logged + "it = (&&) (t \"a\" False) (t \"b\" True)")
    gives (Bool true, "ab") (logged + "both f a b = f a b\nit = both (||) (t \"a\" True) (t \"b\" False)")

[<Fact>]
let ``patterns choose the first branch that fits`` () =
    let rows =
        "f a b = case (a, b) of\n        (Just 1, _) -> 1\n        (_, [ x, 2 ]) -> x\n        (Nothing, x :: _) -> x + 100\n        (Just n, _) -> n\n        _ -> 0\n"
    gives
        (List [ Int 1L; Int 7L; Int 107L; Int 5L; Int 0L; Int 9L ], "")
        (rows
         + "it = [ f (Just 1) [ 7, 2 ], f (Just 3) [ 7, 2 ], f Nothing [ 7, 3 ], f (Just 5) [], f Nothing [], f (Just 9) [ 1, 2, 3 ] ]")
    gives
        (List [ String "ab"; String "b"; String "?"; String "?" ], "")
        "f x = case x of\n        ('a', \"x\") -> \"ab\"\n        ('b', _) -> \"b\"\n        _ -> \"?\"\nit = [ f ('a', \"x\"), f ('b', \"x\"), f ('a', \"y\"), f ('c', \"x\") ]"
    gives
        (Tuple [ Tuple [ Int 1L; String "x" ]; String "x"; Int 4L ], "")
        "type Box a = Box a { n : Int }\nopen (Box ((_, x) as all) { n }) = (all, x, n)\nit = open (Box (1, \"x\") { n = 4 })"
    gives
        (Tuple [ Tuple [ Int 1L; String "x" ]; String "x"; Int 4L ], "")
        "type Box a = Box a { n : Int }\nit =\n    let\n        (Box ((_, x) as all) { n }) = Box (1, \"x\") { n = 4 }\n    in\n    (all, x, n)"

[<Fact>]
let ``one definition works at several types`` () =
    gives (Tuple [ Bool true; String "s" ], "") "it =\n    let\n        same x = x\n    in\n    (same True, same \"s\")"
    gives (Tuple [ Int 3L; Float 2.5 ], "") "it =\n    let\n        one = 1\n    in\n    (one + 2, one + 1.5)"
    gives
        (Tuple [ Int 1L; Float 1.5; Bool true ], "")
        "it =\n    let\n        (f, n) = (\\x -> x, 1)\n    in\n    (f n, n + 0.5, f True)"
    gives
        (List [ Tuple [ Int 5L; String "a" ]; Tuple [ Int 5L; String "b" ] ], "")
        "pair x =\n    let\n        with y = (x, y)\n    in\n    [ with \"a\", with \"b\" ]\nit = pair 5"
    gives
        (Tuple [ Int 1L; Float 1. ], "")
        "f x =\n    let\n        n = 1\n        g y = y + n\n    in\n    (g 0, g 0.0)\nit = f ()"
    gives
        (Tuple [ Value.Record(Map [ "a", Int 1L; "x", Int 2L ]); Value.Record(Map [ "x", Int 2L; "z", Bool true ]) ], "")
        "up r = { r | x = r.x + 1 }\nit = (up { a = 1, x = 1 }, up { x = 1, z = True })"

[<Fact>]
let ``a value with type variables is worked out once for each type`` () =
    gives
        (Tuple [ Int 3L; Int 3L; Float 3. ], "nn")
        (logged + "it : ( Int, Int, Float )\nit =\n    let\n        n = t \"n\" 3\n    in\n    (n, n, n + 0.0)")
    gives (Int 0L, "n") (logged + "it =\n    let\n        n = t \"n\" 3\n    in\n    0")
    gives (Int 0L, "n") (logged + "it =\n    let\n        _ = t \"n\" []\n    in\n    0")

[<Fact>]
let ``functions can refer to one another`` () =
    gives
        (Tuple [ Bool true; Bool false ], "")
        "it =\n    let\n        even n = if n == 0 then True else odd (n - 1)\n        odd n = if n == 0 then False else even (n - 1)\n    in\n    (even 10, odd 10)"
    gives
        (Int 3L, "")
        "type Stream = Stream Int (() -> Stream)\nthrees = Stream 3 (\\_ -> threes)\nnext (Stream _ f) = f ()\nhead (Stream n _) = n\nit = head (next (next threes))"
    // Each refers to the other at its own types, which need not be all of the other's.
    gives
        (Int 4L, "")
        "f n x = if n == 0 then 4 else g (n - 1) x []\ng n x y = if n == 0 then f 0 x else f (n - 1) x\nit = f 5 'a' + 0"

[<Fact>]
let ``nesting can be deeper than a stack`` () =
    let count = 10_000
    let chain = String.Join(" + ", Array.create count "1")
    gives (Int(int64 count), "") ("it = " + chain)
    // Written out, each level is indented further, so the text of a deep program is far larger than the program.
    let list = String.Join(" :: ", Array.create 1000 "1") + " :: []"
    let choices = String.Join("", [ for index in 1..1000 -> $"if x == {index} then {index} else " ]) + "0"
    gives (Int 1000L, "") ("f x = " + choices + "\nit = f 1000")

[<Fact>]
let ``signs and undecided types are settled`` () =
    gives (List [ Int -5L; Int 5L; Int Int64.MinValue ], "") "n = 5\nit = [ -5, -(-n), -9223372036854775808 ]"
    gives (Float Double.NegativeInfinity, "") "it = 1 / -0.0"
    // Nothing says which records this accessor is for.
    gives (Int 1L, "") "it = List.length [ .name ]"
