/// How long one thousand new rules beside a large application take to prove, and the same again when nothing changed.
module DotElm.Speed.Rules

open System
open System.Diagnostics
open System.IO
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Programs

let private count = 1000

let private rules: SourceFile = {
    Id = { Package = "app"; Name = [ "Properties" ] }
    Path = "checks/Properties.elm"
    Text =
        // Each needs the solver: `n == n` would be settled without it, and there would be nothing to keep.
        [ for index in 1..count -> $"p{index} : Int -> Bool\np{index} n = n < {index} || n >= {index}\n" ]
        |> String.concat "\n"
        |> (+) "module Properties exposing (..)\n\n"
}

let private own: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private writeProject folder (sources: SourceFile list) =
    for item in sources do
        let path = Path.Combine(folder, item.Path)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, item.Text)

/// The times in order: of a prover that knows nothing yet, and of one that has the answers. An error if a rule is not
/// proved.
let run (application: SourceFile list) : Result<float array * float array, string> =
    let folder = Directory.CreateTempSubdirectory("dotelm-speed-rules-")
    try
        let sources = rules :: application
        writeProject folder.FullName sources
        let surroundings = Surroundings.ofPairs []
        let prove (known: Proving.Known) =
            let watch = Stopwatch.StartNew()
            let result = Proving.prove known surroundings folder.FullName own sources |> Host.run
            let time = watch.Elapsed.TotalMilliseconds
            match result with
            | Error reason -> Error reason
            | Ok(Error errors) -> Error(Diagnostics.text errors)
            | Ok(Ok report) ->
                let proved =
                    report.Answers |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Proved) |> List.length
                if proved <> count then Error $"{proved} of {count} rules were proved." else Ok(time, report.Reused)
        // The first call loads the program that checks the rules and the compiler that makes it.
        match prove (Proving.Known []) with
        | Error reason -> Error reason
        | Ok _ ->
            let fresh = [
                for _ in 1..5 ->
                    match prove (Proving.Known []) with
                    | Error reason -> Error reason
                    | Ok(time, reused) when reused = 0 -> Ok time
                    | Ok(_, reused) -> Error $"The new prover kept {reused} answers."
            ]
            let kept = Proving.Known []
            match prove kept with
            | Error reason -> Error reason
            | Ok _ ->
                let again = [
                    for _ in 1..5 ->
                        match prove kept with
                        | Error reason -> Error reason
                        | Ok(time, reused) when reused > 0 -> Ok time
                        | Ok _ -> Error "The prover kept none of the answers."
                ]
                let sorted (times: Result<float, string> list) =
                    let add time later = Result.bind (fun time -> later |> Result.map (fun later -> time :: later)) time
                    List.foldBack add times (Ok []) |> Result.map (List.sort >> Array.ofList)
                sorted fresh |> Result.bind (fun fresh -> sorted again |> Result.map (fun again -> fresh, again))
    finally
        folder.Delete true
