/// Measures the prover on the rules and promises of one project.
module DotElm.Speed.Opened

open System
open System.Diagnostics
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Programs

let private own: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let run folder =
    let sources =
        match Project.checks folder |> Host.run with
        | Ok sources -> sources
        | Error problem -> failwith (string problem)
    let surroundings = Surroundings.ofPairs []
    let clock = Stopwatch.StartNew()
    let report =
        Proving.prove (Proving.Known []) surroundings folder own sources
        |> Host.run
        |> Result.defaultWith failwith
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let time = clock.Elapsed.TotalSeconds
    for answer in report.Answers do
        let name = String.Join(".", answer.Property.Module.Name) + "." + answer.Property.Name
        printfn "  %s: %s" name answer.Verdict.Word
    let count = report.Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Proved) |> List.length
    printfn "%d of %d rules proved in %.2f s" count report.Answers.Length time
    0
