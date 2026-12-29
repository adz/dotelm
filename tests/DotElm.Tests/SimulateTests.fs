/// `Simulate`, as a project uses it in its own tests.
module DotElm.Tests.SimulateTests

open System.IO
open DotElm.Tests.NewTests
open Xunit

let private orders add =
    $"""module Orders exposing (add, all)

import FileSystem
import Files
import Task exposing (Task)


add : String -> Task String ()
add name =
    {add}


all : Task String (List String)
all =
    Files.readLines "orders" |> Task.mapError FileSystem.describe
"""

let private suite body =
    $"""module OrdersTest exposing (suite)

import FileSystem
import Files
import Orders
import Simulate
import Task exposing (Task)
import Test exposing (Test)


suite : Test
suite =
{body}


save : String -> Task String String
save name =
    Orders.add name |> Task.map (\_ -> name)
"""

let private survives =
    "    Simulate.test \"a confirmed order survives a power cut\" <| do
        confirmed <- Simulate.powerCutDuring [ save \"tea\", save \"coffee\" ]
        saved <- Orders.all
        Simulate.check \"nothing confirmed is lost\"
            (List.all (\\name -> List.member name saved) confirmed)"

let private testedWith options (imports: string) add body code (expected: string list) =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        dotelm shop [ "install"; "dotelm/filesystem" ] |> expect 0 ""
        dotelm shop [ "install"; "dotelm/simulate" ] |> expect 0 ""
        if imports.Contains "import Jobs" then dotelm shop [ "install"; "dotelm/control" ] |> expect 0 ""
        File.WriteAllText(
            Path.Combine(shop, "src", "Orders.elm"),
            (orders add).Replace("import FileSystem\nimport Files\n", imports)
        )
        File.WriteAllText(
            Path.Combine(shop, "tests", "OrdersTest.elm"),
            (suite body).Replace("import FileSystem\nimport Files\n", imports)
        )
        let answer = dotelm shop ([ "test"; "--project"; "." ] @ options)
        for text in expected do
            expect code text answer)

let private tested add body code expected = testedWith [] "import FileSystem\nimport Files\n" add body code expected

[<Fact>]
let ``a confirmed line survives a power cut`` () =
    tested "Files.appendLine \"orders\" name |> Task.mapError FileSystem.describe" survives 0 [ "passed" ]

/// The whole text is written again each time, and read before that, but the second order forgets the first.
[<Fact>]
let ``a confirmed order that gets lost is found, with the seed and what happened`` () =
    tested "Files.writeAllTextAtomic \"orders\" (name ++ \"\\n\") |> Task.mapError FileSystem.describe" survives 1 [
        "nothing confirmed is lost"
        "Seed 1. What happened:"
        "rename a temporary file to orders"
        "flush the folder of the program"
        "the power goes off"
        "the computer starts again"
    ]

/// Seed 1 runs first then too, but only to count the changes, and it isn't what is told.
[<Fact>]
let ``a number to begin with gives other moments for the power cut`` () =
    testedWith
        [ "--seed"; "1000" ]
        "import FileSystem\nimport Files\n"
        "Files.writeAllTextAtomic \"orders\" (name ++ \"\\n\") |> Task.mapError FileSystem.describe"
        survives
        1
        [ "Seed 10"; "the power goes off" ]

/// Here a person reads that the order is saved, and only then it is.
[<Fact>]
let ``what is told on the terminal belongs to what happened`` () =
    let told =
        "    Simulate.test \"what was told is true\" <| do
        nothing <- Terminal.readLine
        told <- Simulate.powerCutDuring [ Orders.add \"tea\", Orders.add \"coffee\" ]
        saved <- Orders.all
        Simulate.check \"told and not saved\" (nothing == Nothing && List.length told <= List.length saved)"
    let withTerminal = testedWith [] "import FileSystem\nimport Files\nimport Terminal\n"
    let keep = "Files.appendLine \"orders\" name |> Task.mapError FileSystem.describe"
    let replace = "Files.writeAllTextAtomic \"orders\" (name ++ \"\\n\") |> Task.mapError FileSystem.describe"
    withTerminal (keep + " |> Task.andThen (\\_ -> Terminal.writeLine \"Saved.\")") told 0 [ "passed" ]
    withTerminal ("Terminal.writeLine \"Saved.\" |> Task.andThen (\\_ -> " + replace + ")") told 1 [
        "told and not saved"
        "show \"Saved.\""
    ]

/// Reading all orders and writing them again goes well alone. With two at once the last one wins, in some orders.
[<Fact>]
let ``an order that two at once lose is found, and one line each never loses one`` () =
    let both =
        "    Simulate.test \"both orders are there\" <| do
        Jobs.together [ Orders.add \"tea\", Orders.add \"coffee\" ]
        saved <- Orders.all
        Simulate.check \"an order is lost\" (List.sort saved == [ \"coffee\", \"tea\" ])"
    let withJobs = testedWith [] "import FileSystem\nimport Files\nimport Jobs\n"
    withJobs "Files.appendLine \"orders\" name |> Task.mapError FileSystem.describe" both 0 [ "passed" ]
    let writesAll =
        "Files.readLines \"orders\"
        |> Task.onError (\\_ -> Task.succeed [])
        |> Task.andThen (\\before -> Files.writeAllTextAtomic \"orders\" (String.join \"\\n\" (before ++ [ name ])))
        |> Task.mapError FileSystem.describe"
    withJobs writesAll both 1 [ "an order is lost"; "What happened:" ]

[<Fact>]
let ``what has no simulated version is named`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        dotelm shop [ "install"; "dotelm/connection" ] |> expect 0 ""
        dotelm shop [ "install"; "dotelm/simulate" ] |> expect 0 ""
        File.WriteAllText(
            Path.Combine(shop, "tests", "NetworkTest.elm"),
            """module NetworkTest exposing (suite)

import Connection
import Simulate
import Task
import Test exposing (Test)


suite : Test
suite =
    Simulate.test "a connection" (Connection.tcp "127.0.0.1" 9 100 |> Task.map (\_ -> ()))
"""
        )
        dotelm shop [ "test"; "--project"; "." ]
        |> expect 1 "There is no simulated Axial.Network.INetwork yet, so Simulate can't run this task.")

/// This goes wrong as soon as one order is confirmed, so nothing of the second belongs in the story.
[<Fact>]
let ``of all failures the one with the shortest story is told`` () =
    let nothing =
        "    Simulate.test \"nothing is ever confirmed\" <| do
        confirmed <- Simulate.powerCutDuring [ save \"tea\", save \"coffee\" ]
        Simulate.check \"there is none\" (List.isEmpty confirmed)"
    let story = [
        "make a temporary file"
        "write to a temporary file"
        "flush a temporary file"
        "rename a temporary file to tea"
        "flush the folder of the program"
        "the power goes off"
    ]
    let expected = story |> List.map (fun line -> "        " + line) |> String.concat "\n"
    tested "Files.writeAllTextAtomic name name |> Task.mapError FileSystem.describe" nothing 1 [
        "What happened:\n\n" + expected
    ]

[<Fact>]
let ``a failure that nobody handles fails the test, and so does a power cut that cannot be`` () =
    tested "Task.fail (\"no \" ++ name)" survives 1 [ "no tea" ]
    let overflow =
        "Task.succeed () |> Task.andThen (\\_ -> Task.fail (String.fromInt (9223372036854775807 + String.length name)))"
    tested overflow survives 1 [ "The program stopped."; "Seed 1. What happened:" ]
    let unchecked =
        "    Simulate.test \"nothing happens\" <| do
        _ <- Simulate.powerCutDuring [ save \"tea\" ]
        Task.succeed ()"
    tested "Task.succeed ()" unchecked 1 [ "nothing was changed there" ]
