// These replace the log of the whole process, so they take turns.
[<Xunit.Collection("log")>]
module DotElm.Tests.InliningTests

open System
open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.Libraries
open DotElm.Tests.Evaluator
open Xunit

let private app name = { Package = "app"; Name = [ name ] }

let private file name text = { Id = app name; Path = $"src/{name}.elm"; Text = $"module {name} exposing (..)\n" + text }

let private steps =
    file
        "Steps"
        """type Step a = Done a Int | Failed String
andThen : (a -> Int -> Step b) -> Step a -> Step b
andThen next step =
    case step of
        Done value at -> next value at
        Failed why -> Failed why
map : (a -> b) -> Step a -> Step b
map change step =
    case step of
        Done value at -> Done (change value) at
        Failed why -> Failed why
twice : (a -> a) -> a -> a
twice change value = change (change value)
both : (a -> b) -> (a -> c) -> a -> ( b, c )
both first second value =
    let
        one = first value
    in
    ( one, second value )
"""

let private inM body = file "M" ("import Steps exposing (..)\nt name x = Debug.log name x\n" + body)

let private problems interfaces modules = [
    for KeyValue(_, item) in modules do
        for problem in CoreCheck.run interfaces item do
            let text = $"{problem.Path}: {problem.Message}"
            text.Substring(0, min 300 text.Length)
]

let private textOf body =
    let modules, interfaces = coreOf [ steps; inM body ]
    let written = Inlining.run modules
    Assert.Equal<string list>([], problems interfaces written)
    CoreText.write written[app "M"]

/// The value of `it` and what was logged on the way are the same in the core as written and in compiled code.
let private same body =
    let heard = ResizeArray<string>()
    let modules, interfaces = coreOf [ steps; inM body ]
    Assert.Equal<string list>([], problems interfaces (Inlining.run modules))
    let it = { Module = app "M"; Name = "it" }
    let expected = show (Evaluator(modules.Values, heard.Add).Value it), String.Join(" ", heard)
    let image = Generated.image (Bootstrap.contents catalog.Value) modules [ it ]
    Assert.Equal("", String.Join("\n", Generated.verify image))
    heard.Clear()
    DotElm.Core.Debugging.Log <- fun line -> heard.Add(line.Substring(0, line.IndexOf ':'))
    let program = Generated.Running image
    program.Start()
    Assert.Equal(expected, (program.Show("M", "it"), String.Join(" ", heard)))
    expected

[<Fact>]
let ``every library module still holds together`` () =
    let modules, interfaces = coreOf []
    Assert.Equal<string list>([], problems interfaces (Inlining.run modules))

[<Fact>]
let ``a function given to a small function is written out`` () =
    let text =
        textOf
            """it : Step Int -> Step Int
it step =
    step |> andThen (\value at -> Done (value + 1) at) |> map (\n -> n * 2)
"""
    Assert.DoesNotContain("andThen", text)
    Assert.DoesNotContain("map", text)

/// Programs whose `it` is worked out by an evaluator of the core as written and by compiled code.
let private programs = [
    // Everything is worked out once, in the order of the program.
    """it = t "step" (Done 1 2) |> andThen (\value at -> Done (t "inside" value + at) (t "after" at))
"""
    """it = Failed "no" |> andThen (\value at -> Done (t "never" value + at) at)
"""
    // A function that takes one argument and gives a function for the rest.
    """add a b = Done (t "add" (a + b)) b
it = Done 1 2 |> andThen (\value -> add (t "held" value))
"""
    """pick n = if n > 0 then \at -> Done at n else \at -> Failed "none"
it = Done 1 2 |> andThen (\value -> pick (t "pick" value))
"""
    // Arguments that a function has already are worked out before the call, even when nothing calls it.
    """add a b c = Done (a + b) c
it = t "step" (Failed "no") |> andThen (add (t "held" 1))
"""
    """add a b c = Done (a + b) c
it = t "step" (Done 5 6) |> andThen (add (t "held" 1))
"""
    """it = Done 1 2 |> andThen Done |> map Just |> map (Tuple.pair (t "held" 7))
"""
    // Used twice, so it is a function still.
    """it = twice (\n -> t "once" (n * 3)) 5
"""
    """it = both (\n -> t "first" n) (\n -> t "second" [ n ]) (t "value" 5)
"""
    // The same names inside and outside, and one inside the other.
    """it =
    let
        value = 10
        at = 20
    in
    Done 1 2
        |> andThen
            (\v a ->
                Done v a
                    |> andThen (\w b -> Done ( value + v, at + w ) (a + b))
                    |> map (\( x, y ) -> x * 100 + y + value)
            )
"""
    // Other types than the function was written with.
    """it = ( Done "a" 1 |> map String.length, Done { x = 1 } 1 |> map .x, Done [ 1.5 ] 1 |> map List.length )
"""
    """it = Just 3 |> Maybe.map (\n -> n + 1) |> Maybe.andThen (\n -> if n > 3 then Just [ n ] else Nothing)
"""
]

[<Fact>]
let ``values and the order of calls stay the same`` () = Assert.All(programs, fun body -> same body |> ignore)

[<Fact>]
let ``an edit of the small function reaches the modules where it was written out`` () =
    let build (before: string, after: string) =
        let changed = { steps with Text = steps.Text.Replace(before, after) }
        fst (coreOf [ changed; inM "it = Done 1 2 |> andThen (\\value at -> Done value at)\n" ])
    let first = build ("Steps exposing", "Steps  exposing")
    let caller = first[app "M"]
    let text modules =
        let written = Inlining.run modules
        CoreText.write written[app "M"]
    let before = text first
    Assert.Equal(before, text first)
    let once, again = Inlining.run first, Inlining.run first
    Assert.Same(once[app "M"], again[app "M"])
    // Other edits of that module leave the caller as it was.
    let beside = build ("type Step a", "unused n = n + 1\ntype Step a")
    let after = Inlining.run (beside.Add(app "M", caller))
    Assert.Same(once[app "M"], after[app "M"])
    // The caller itself is the same object, as in a compiler that keeps running.
    let second = build ("Failed why -> Failed why\nmap", "Failed why -> Failed \"changed\"\nmap")
    Assert.Contains("changed", text (second.Add(app "M", caller)))
