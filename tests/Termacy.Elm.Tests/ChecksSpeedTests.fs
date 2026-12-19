namespace Termacy.Elm.Tests

open System
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

// Other tests generate and JIT large images; their contention is not the resident feedback boundary.
[<CollectionDefinition("ChecksSpeed", DisableParallelization = true)>]
type ChecksSpeedCollection() = class end

[<Collection("ChecksSpeed")>]
type ChecksSpeedTests() =
    [<Fact>]
    member _.``one thousand fresh quick properties beside the hundred thousand line workload fit one second`` () =
        let checker () = Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)
        let application = Termacy.Elm.Speed.Workload.application |> List.map (fun (name, text) -> source name text)
        let laws = [ for index in 0..999 -> $"p{index} : Int -> Bool\np{index} n = n == n" ] |> String.concat "\n"
        let property = { source "Properties" ("module Properties exposing (..)\n" + laws) with Path = "checks/Properties.elm" }
        let modules = lower (property :: application)
        (checker ()).Run modules |> ignore
        let times = [ for _ in 1..31 ->
                        let checks = checker ()
                        let watch = System.Diagnostics.Stopwatch.StartNew()
                        let report = checks.Run modules
                        watch.Stop()
                        Assert.Equal(1000, report.Answers.Length)
                        Assert.All(report.Answers, fun answer -> Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found))
                        watch.Elapsed.TotalMilliseconds ] |> List.sort
        printfn "M9 fresh 1000 / 100000 lines: median %.2f ms; range %.2f..%.2f ms; %s" times[15] times.Head (List.last times) Runtime.InteropServices.RuntimeInformation.FrameworkDescription
        Assert.True(times[15] < 1000.0, $"median {times[15]} ms")
        let resident = checker ()
        resident.Run modules |> ignore
        let cached = [ for _ in 1..31 ->
                        let watch = System.Diagnostics.Stopwatch.StartNew()
                        let report = resident.Run modules
                        watch.Stop()
                        Assert.Equal(1000, report.Reused)
                        watch.Elapsed.TotalMilliseconds ] |> List.sort
        let quick = checker ()
        let watch = System.Diagnostics.Stopwatch.StartNew()
        let reply = quick.Run(modules, quick = true)
        printfn "M9 cached median %.2f ms; quick %.2f ms (%d proved / %d unknown)" cached[15] watch.Elapsed.TotalMilliseconds (reply.Answers |> List.filter (fun a -> a.Verdict = Checks.Verdict.Proved) |> List.length) (reply.Answers |> List.filter (fun a -> a.Verdict = Checks.Verdict.Unknown) |> List.length)
        Assert.True(cached[15] < 1000.0, $"cached median {cached[15]} ms")
