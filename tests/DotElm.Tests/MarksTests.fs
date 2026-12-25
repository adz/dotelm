/// A finished program writes into values that nobody else has. It must give what one that always copies gives.
module DotElm.Tests.MarksTests

open System.IO
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries
open Xunit

let private text = File.ReadAllText(Path.Combine(root, "tests/elm/marks/Holders.elm"))
let private seeds = [ 1..150 ]
let private names = "special" :: [ for seed in seeds -> $"work{seed}" ]

let private started emit home text names =
    let modules = GenerateTests.lower [ GenerateTests.source home text ]
    let roots: GlobalName list = [ for name in names -> { Module = GenerateTests.appModule home; Name = name } ]
    match emit "Program" Generated.library (Bootstrap.contents GenerateTests.catalog.Value) modules roots None with
    | Error(problems: string list) -> failwith (String.concat "\n" problems)
    | Ok image -> Generated.Running(GenerateTests.verified image)

let private answers emit =
    let works = seeds |> List.map (fun seed -> $"\n\n\nwork{seed} : String\nwork{seed} =\n    work {seed * 7919}\n")
    let running = started emit "Holders" (text + System.String.Concat works) names
    running.Start()
    names |> List.map (fun name -> running.Show("Holders", name))

[<Fact>]
let ``a program that changes values in place gives what one that copies gives`` () =
    let copied, changed = answers Emit.run, answers Emit.finished
    for name, copied, changed in List.zip3 names copied changed do
        if copied <> changed then
            let lines (text: string) = text.Split "\\n"
            let version = Array.zip (lines copied) (lines changed) |> Array.findIndex (fun (one, other) -> one <> other)
            failwith $"Seed or program {name}, line {version}:\n{(lines copied)[version]}\n{(lines changed)[version]}"

/// Counts in the array of a record. The helper says nothing about its types, so it takes any record with these fields,
/// and it reads the array twice.
let private counting =
    """module Counting exposing (..)

import Array


work : String
work =
    let
        add n model =
            let
                place =
                    modBy 1000 n
            in
            { model
                | counts = Array.set place (Maybe.withDefault 0 (Array.get place model.counts) + 1) model.counts
                , total = model.total + 1
            }

        done =
            List.foldl add { counts = Array.repeat 1000 0, total = 0 } (List.range 1 20000)
    in
    String.fromInt (done.total + Array.foldl (+) 0 done.counts)
"""

[<Fact>]
let ``a helper without annotation changes the array of a record in place`` () =
    let taken emit =
        let running = started emit "Counting" counting [ "work" ]
        let before = System.GC.GetAllocatedBytesForCurrentThread()
        running.Start()
        let taken = System.GC.GetAllocatedBytesForCurrentThread() - before
        Assert.Equal("\"40000\"", running.Show("Counting", "work"))
        taken
    let copied, changed = taken Emit.run, taken Emit.finished
    Assert.True(changed * 4L < copied, $"{changed} bytes in place, and {copied} with copies")

[<Fact>]
let ``a function for any record is valid .NET code when only .NET calls it`` () =
    let text =
        """module Anything exposing (..)


type alias Counted a =
    { a | total : Int, inner : { left : Int } }


next : Counted a -> ( Counted a, { left : Int } )
next model =
    ( { model | total = model.total + 1 }, model.inner )
"""
    started Emit.finished "Anything" text [ "next" ] |> ignore
