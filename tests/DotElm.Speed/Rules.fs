/// How long one thousand new rules beside a large application take to prove, and the same again when nothing changed.
module DotElm.Speed.Rules

open System
open System.Diagnostics
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate
open DotElm.Programs

let private count = 1000

let private rules = {
    Id = { Package = "app"; Name = [ "Properties" ] }
    Path = "checks/Properties.elm"
    Text =
        [ for index in 1..count -> $"p{index} : Int -> Bool\np{index} n = n == n\n" ]
        |> String.concat "\n"
        |> (+) "module Properties exposing (..)\n\n"
}

/// The times in order: of a checker that knows nothing yet, and of one that has the answers. An error if a rule is not
/// proved.
let run (catalog: Bootstrap.Catalog) (application: SourceFile list) : Result<float array * float array, string> =
    let library = Library.load [ typeof<DotElm.Core.Order>.Assembly ]
    let checker () = Checks.Checker(library, Bootstrap.contents catalog, Surroundings.ofPairs [])
    let timed (checker: Checks.Checker) modules expectedReused =
        let watch = Stopwatch.StartNew()
        let report = checker.Run modules
        let time = watch.Elapsed.TotalMilliseconds
        let proved = report.Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Proved) |> List.length
        if proved <> count || report.Reused <> expectedReused then
            Error $"{proved} of {count} rules were proved, and {report.Reused} answers were kept."
        else
            Ok time
    let sorted (times: Result<float, string> list) =
        let add time later = Result.bind (fun time -> later |> Result.map (fun later -> time :: later)) time
        List.foldBack add times (Ok []) |> Result.map (List.sort >> Array.ofList)
    Build.entry library id catalog (rules :: application) Build.Purpose.Call
    |> Result.bind (fun (modules, _, _) ->
        // The first time is .NET compiling the checker.
        (checker ()).Run modules |> ignore
        let kept = checker ()
        kept.Run modules |> ignore
        sorted [ for _ in 1..5 -> timed (checker ()) modules 0 ]
        |> Result.bind (fun fresh ->
            sorted [ for _ in 1..5 -> timed kept modules count ] |> Result.map (fun again -> fresh, again)))
