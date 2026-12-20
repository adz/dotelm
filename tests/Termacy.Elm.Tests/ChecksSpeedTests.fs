namespace Termacy.Elm.Tests

open System
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Tests.GenerateTests
open Xunit

// Other tests generate and JIT large images; their contention is not the resident feedback boundary.
[<CollectionDefinition("ChecksSpeed", DisableParallelization = true)>]
type ChecksSpeedCollection() = class end

[<Collection("ChecksSpeed")>]
type ChecksSpeedTests() =
    [<Fact>]
    member _.``one thousand fresh quick properties beside the hundred thousand line workload fit one second``() =
        let checker () =
            Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)

        let application =
            Termacy.Elm.Speed.Workload.application
            |> List.map (fun (name, text) -> source name text)

        let laws =
            [ for index in 0..999 -> $"p{index} : Int -> Bool\np{index} n = n == n" ]
            |> String.concat "\n"

        let property =
            { source "Properties" ("module Properties exposing (..)\n" + laws) with
                Path = "checks/Properties.elm" }

        let modules = lower (property :: application)
        (checker ()).Run modules |> ignore

        let times =
            [ for _ in 1..31 ->
                  let checks = checker ()
                  let watch = System.Diagnostics.Stopwatch.StartNew()
                  let report = checks.Run modules
                  watch.Stop()
                  Assert.Equal(1000, report.Answers.Length)

                  Assert.All(
                      report.Answers,
                      fun answer -> Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
                  )

                  watch.Elapsed.TotalMilliseconds ]
            |> List.sort

        printfn
            "M9 fresh 1000 / 100000 lines: median %.2f ms; range %.2f..%.2f ms; %s"
            times[15]
            times.Head
            (List.last times)
            Runtime.InteropServices.RuntimeInformation.FrameworkDescription

        Assert.True(times[15] < 1000.0, $"median {times[15]} ms")
        let resident = checker ()
        resident.Run modules |> ignore

        let cached =
            [ for _ in 1..31 ->
                  let watch = System.Diagnostics.Stopwatch.StartNew()
                  let report = resident.Run modules
                  watch.Stop()
                  Assert.Equal(1000, report.Reused)
                  watch.Elapsed.TotalMilliseconds ]
            |> List.sort

        let quick = checker ()
        let watch = System.Diagnostics.Stopwatch.StartNew()
        let reply = quick.Run(modules, quick = true)

        printfn
            "M9 cached median %.2f ms; quick %.2f ms (%d proved / %d unknown)"
            cached[15]
            watch.Elapsed.TotalMilliseconds
            (reply.Answers
             |> List.filter (fun a -> a.Verdict = Checks.Verdict.Proved)
             |> List.length)
            (reply.Answers
             |> List.filter (fun a -> a.Verdict = Checks.Verdict.Unknown)
             |> List.length)

        Assert.True(cached[15] < 1000.0, $"cached median {cached[15]} ms")

    [<Fact>]
    member _.``home made solver answers realistic rules within its budgets``() =
        let text =
            """type Mode = Off | On
step : Mode -> { enabled : Bool } -> { enabled : Bool }
step mode state = case mode of
    Off -> { state | enabled = False }
    On -> { state | enabled = True }
preserves : Mode -> { enabled : Bool } -> Bool
preserves mode state = (step mode state).enabled == (mode == On)
pIdentity : Int -> Bool
pIdentity n = n == n
pAddZero : Int -> Bool
pAddZero n = n + 0 == n
pOverflow : Int -> Bool
pOverflow n = n + 1 > n
pGuarded : Int -> Bool
pGuarded n = if n < 9223372036854775807 then n + 1 > n else True
pMulConstant : Int -> Bool
pMulConstant n = if n >= -100 && n <= 100 then n * 2 == n + n else True
pMulTwoUnknowns : Int -> Int -> Bool
pMulTwoUnknowns n m = n * m == m * n
pMulBounded : Int -> Int -> Bool
pMulBounded n m = if n >= 0 && n <= 10 && m >= 0 && m <= 10 then n * m == m * n else True
pDivision : Int -> Bool
pDivision n = n // 0 == 0
pModByZero : Int -> Bool
pModByZero n = modBy 0 n == 0
pNegMin : Int -> Bool
pNegMin n = if n == -9223372036854775808 then -n == n else True
pList : List Int -> Bool
pList xs = case xs of
    [] -> True
    a :: rest -> a == a
pMaybe : Maybe Int -> Bool
pMaybe value = case value of
    Just n -> n == n
    Nothing -> True
pResult : Result Bool Int -> Bool
pResult value = case value of
    Ok n -> n == n
    Err b -> b == b
pRecord : { enabled : Bool } -> Bool
pRecord r = r.enabled == r.enabled
"""

        let modules =
            lower
                [ { source "Properties" ("module Properties exposing (..)\n" + text) with
                      Path = "checks/Properties.elm" } ]

        let definitions =
            modules
            |> Map.values
            |> Seq.collect Definitions.ofModule
            |> Seq.map (fun d -> d.Name, d)
            |> Map.ofSeq

        let types =
            modules
            |> Map.values
            |> Seq.collect _.Types
            |> Seq.map (fun t -> t.Name, t)
            |> Map.ofSeq

        let names =
            [ "pIdentity"
              "pAddZero"
              "pOverflow"
              "pGuarded"
              "pMulConstant"
              "pMulTwoUnknowns"
              "pMulBounded"
              "pDivision"
              "pModByZero"
              "pNegMin"
              "pList"
              "pMaybe"
              "pResult"
              "preserves"
              "pRecord" ]

        let rows = ResizeArray<string * string * float>()

        for name in names do
            let key =
                { Module = appModule "Properties"
                  Name = name }

            let definition = definitions[key]
            let arguments, _ = Arrows.split definition.Body.Type

            match ChecksInput.make types arguments with
            | Error reason -> rows.Add(name, "input: " + reason, 0.0)
            | Ok plan ->
                let watch = System.Diagnostics.Stopwatch.StartNew()

                let outcome =
                    ChecksSymbolic.solve 30000 Set.empty Set.empty Set.empty definitions definition plan (fun () ->
                        false)

                watch.Stop()

                let label =
                    match outcome with
                    | ChecksSymbolic.Valid -> "valid"
                    | ChecksSymbolic.Counterexample _ -> "counterexample"
                    | ChecksSymbolic.Incomplete(_, _, reason) -> "incomplete: " + reason

                rows.Add(name, label, watch.Elapsed.TotalMilliseconds)

        for name, label, ms in rows do
            printfn "M9 rule %-16s %8.2f ms  %s" name ms label

        let verdict name =
            let _, text, _ = rows |> Seq.find (fun (row, _, _) -> row = name)
            text

        Assert.Equal("valid", verdict "pIdentity")
        Assert.Equal("valid", verdict "pAddZero")
        Assert.Equal("counterexample", verdict "pOverflow")
        Assert.Equal("valid", verdict "pGuarded")
        Assert.Equal("valid", verdict "pMulConstant")

        Assert.Equal(
            "incomplete: Boolean diagram work or quick-time budget exhausted (30000 nodes / 120000 cached decisions)",
            verdict "pMulTwoUnknowns"
        )

        Assert.StartsWith("incomplete", verdict "pMulBounded")
        Assert.StartsWith("incomplete", verdict "pDivision")
        Assert.StartsWith("incomplete", verdict "pModByZero")
        Assert.Equal("counterexample", verdict "pNegMin")
        Assert.Equal("valid", verdict "pList")
        Assert.Equal("valid", verdict "pMaybe")
        Assert.Equal("valid", verdict "pResult")
        Assert.Equal("valid", verdict "preserves")
        Assert.Equal("valid", verdict "pRecord")
