/// What the prover says of small programs.
module DotElm.Tests.Proofs

open DotElm.Cli
open DotElm.Tests.Libraries

/// Asks the prover about these modules, with `known` as what the solver said before.
let runWith known isQuick library sources : Checks.Report =
    let folder = System.IO.Directory.CreateTempSubdirectory "dotelm-proofs-"
    try
        for source in (sources: Sources.SourceFile list) do
            let path = System.IO.Path.Combine(folder.FullName, source.Path)
            System.IO.Directory.CreateDirectory(System.IO.Path.GetDirectoryName path) |> ignore
            System.IO.File.WriteAllText(path, source.Text)
        quickCompiler.Force() |> ignore
        Proving.prove known isQuick (TestSurroundings.current ()) folder.FullName library sources
        |> Host.run
        |> Result.defaultWith failwith
        |> Result.defaultWith (Diagnostics.text >> failwith)
    finally
        folder.Delete true

/// Everything about these modules that can be proved, or is refuted.
let run sources = runWith (Proving.Known []) false own sources

/// Only what is found in the time that nobody notices.
let quick sources = runWith (Proving.Known []) true own sources

/// The answer about the rule or promise with this name.
let answer (report: Checks.Report) name = report.Answers |> List.find (fun answer -> answer.Property.Name = name)

let verdict report name = (answer report name).Verdict
