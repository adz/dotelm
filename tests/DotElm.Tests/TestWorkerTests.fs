[<DotElm.Tests.SideBySide>]
module DotElm.Tests.TestWorkerTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json.Nodes
open DotElm.Cli
open DotElm.Tests.VerificationTests
open Xunit

let private writeForeign (library: string) =
    Directory.CreateDirectory(Path.Combine(library, "src")) |> ignore
    File.WriteAllText(
        Path.Combine(library, "elm.json"),
        """{
"type":"package", "name":"demo/things", "version":"1.0.0", "exposed-modules":["Verification"],
"dependencies":{"elm/core":"1.0.0 <= v < 2.0.0"}}
    """
    )
    File.WriteAllText(
        Path.Combine(library, "src/Verification.elm"),
        """foreign module Verification exposing (..)
crash : () -> Bool
crash = pure
die : () -> Bool
die = pure
hang : () -> Bool
hang = pure
flood : () -> Bool
flood = pure
memory : () -> Bool
memory = pure
environment : () -> Bool
environment = pure
children : String -> Bool
children = pure
    """
    )

let private foreign folder =
    let library = Path.Combine(folder, "test-library")
    writeForeign library
    [ "--library"; library; "--assembly"; typeof<WorkerFixtures.Adversary>.Assembly.Location ]

let private workerLibrary =
    lazy
        (let place = Directory.CreateTempSubdirectory("dotelm-worker-library-").FullName
         AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> if Directory.Exists place then Directory.Delete(place, true))
         let folder = Path.Combine(place, "test-library")
         writeForeign folder
         DotElm.Tests.Libraries.withLibraries [ folder ] [
             typeof<DotElm.Core.Order>.Assembly
             typeof<WorkerFixtures.Adversary>.Assembly
         ])

let private run evaluationMilliseconds folder =
    // These test isolation, not the CLI's default waiting time. Workers are never shared.
    let settings = {
        Verification.defaults with
            Limits = { Verification.defaults.Limits with EvaluationMilliseconds = evaluationMilliseconds }
    }
    let assemblies = [ typeof<DotElm.Core.Order>.Assembly; typeof<WorkerFixtures.Adversary>.Assembly ]
    let sources = (Project.checksReader folder).Read() |> DotElm.Cli.Host.run |> Result.defaultWith (string >> failwith)
    let report = TestSuite.run workerLibrary.Value assemblies (TestSurroundings.current ()) folder None settings sources
    Verification.exitCode report, Verification.json report, ""

let private source expression =
    "module Spec exposing (suite)\nimport Expect\nimport Test exposing (describe, test)\nimport Verification\n"
    + "recursive : Int -> Int\nrecursive n = if n < 0 then 0 else 1 + recursive (n + 1)\n"
    + "endless n = endless n\nsuite = describe \"safety\"\n"
    + "    [ test \"broken\" (\\_ -> "
    + expression
    + ")\n    , test \"after\" (\\_ -> Expect.pass)\n    ]\n"

let private results (text: string) =
    JsonNode.Parse(text).["results"].AsArray() |> Seq.map (fun item -> item["id"].GetValue<string>(), item) |> Map.ofSeq

/// Every case is a test of one suite, each followed by a test that must still pass.
let private unsafe budget (cases: (string * string * string) list) =
    let tests =
        cases
        |> List.mapi (fun number (expression, _, _) ->
            $"test \"broken{number}\" (\\_ -> {expression})\n    , test \"after{number}\" (\\_ -> Expect.pass)")
        |> String.concat "\n    , "
    let text = (source "Expect.pass").Replace("test \"broken\" (\\_ -> Expect.pass)", tests)
    project text (fun folder ->
        let code, output, errors = run budget folder
        Assert.True((code = 1), output + errors)
        let found = results output
        for number, (expression, expected, detail) in List.indexed cases do
            let broken = found[$"Spec.suite/safety/broken{number}"]
            let told = broken["found"].GetValue<string>()
            Assert.True(
                (broken["code"].GetValue<string>() = expected && told.Contains detail),
                expression + ": " + told
            )
            Assert.Equal("V001", found[$"Spec.suite/safety/after{number}"].["code"].GetValue<string>()))

[<Fact>]
let ``an unsafe leaf fails with its own code without hiding its sibling`` () =
    unsafe Verification.defaults.Limits.EvaluationMilliseconds [
        "Expect.true \"False\" False", "V002", "False"
        "Debug.todo \"fault\"", "V003", "F006"
        "Expect.true \"crash\" (Verification.crash ())", "V003", "thrown in isolated worker"
        "Expect.true \"died\" (Verification.die ())", "V003", "stopped unexpectedly"
        "Expect.equal 0 (recursive 0)", "V003", "F007"
        "Expect.true \"flood\" (Verification.flood ())", "V004", "output limit"
        "Expect.true \"memory\" (Verification.memory ())", "V004", "memory limit"
    ]

[<Fact>]
let ``a leaf that never ends fails at the time limit without hiding its sibling`` () =
    unsafe 1000 [
        "endless 0", "V004", "time limit"
        "Expect.true \"hang\" (Verification.hang ())", "V004", "time limit"
    ]

[<Fact>]
let ``a timeout kills and reaps the worker descendants`` () =
    project (source "Expect.pass") (fun folder ->
        let path = Path.Combine(folder, "children.txt")
        let expression =
            "Expect.true \"children\" (Verification.children " + System.Text.Json.JsonSerializer.Serialize path + ")"
        File.WriteAllText(Path.Combine(folder, "tests/Spec.elm"), source expression)
        let code, output, errors = run 1000 folder
        Assert.True((code = 1), output + errors)
        Assert.Equal("V004", (results output).["Spec.suite/safety/broken"].["code"].GetValue<string>())
        Assert.True(File.Exists path, output)
        let identifiers =
            File.ReadAllText(path).Split(' ', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
        Assert.Equal(2, identifiers.Length)
        for identifier in identifiers do
            let exited () =
                try
                    use child = Process.GetProcessById(Int32.Parse identifier) in child.HasExited
                with :? ArgumentException ->
                    true
            Assert.True(Threading.SpinWait.SpinUntil(exited, 2000), "descendant survived: " + identifier))

[<Fact>]
let ``the worker receives no application environment`` () =
    let before = Environment.GetEnvironmentVariable "DOTELM_VERIFY_SENTINEL"
    Environment.SetEnvironmentVariable("DOTELM_VERIFY_SENTINEL", "private application value")
    try
        project (source "Expect.true \"environment\" (Verification.environment ())") (fun folder ->
            let code, output, errors = invoke ([ "test"; "--project"; folder; "--format"; "json" ] @ foreign folder)
            Assert.True((code = 0), output + errors))
    finally
        Environment.SetEnvironmentVariable("DOTELM_VERIFY_SENTINEL", before)

[<Fact>]
let ``a root discovery fault does not prevent other independent roots`` () =
    project """module Spec exposing (broken, good)
import Expect
import Test exposing (Test, test)
broken : Test
broken = Debug.todo "root discovery"
good = test "good" (\_ -> Expect.pass)
    """ (fun folder ->
        let code, output, errors = invoke [ "test"; "--project"; folder; "--format"; "json" ]
        Assert.True((code = 1), output + errors)
        let found = results output
        Assert.Equal("V003", found["Spec.broken"].["code"].GetValue<string>())
        Assert.Equal("V001", found["Spec.good/good"].["code"].GetValue<string>()))
