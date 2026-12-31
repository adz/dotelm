/// What the prover says of small programs.
module DotElm.Tests.Proofs

open DotElm.Cli
open DotElm.Tests.Libraries

/// The solvers and the processes that run rules are the same ones for all tests, because to start them takes longer
/// than most of what they are asked.
let helpers =
    lazy
        (let made = new Proving.Helpers(TestSurroundings.current ())
         AtEnd.run (fun () -> (made :> System.IDisposable).Dispose())
         made)

/// Nothing is known yet.
let known () = Proving.Known([], helpers = helpers.Value)

/// The same, and every rule is tried with all its samples.
let knownWithEverySample () = Proving.Known([], everySample = true, helpers = helpers.Value)

/// Ends a test on a thread that only wants to know its programs (Together.fs).
exception OnlyAsked

let onlyAsks = new System.Threading.ThreadLocal<bool>()

let private tryRunIn surroundings known library sources : Result<Checks.Report, Sources.Diagnostic list> =
    if onlyAsks.Value then raise OnlyAsked
    let folder = System.IO.Directory.CreateTempSubdirectory "dotelm-proofs-"
    try
        for source in (sources: Sources.SourceFile list) do
            let path = System.IO.Path.Combine(folder.FullName, source.Path)
            System.IO.Directory.CreateDirectory(System.IO.Path.GetDirectoryName path) |> ignore
            System.IO.File.WriteAllText(path, source.Text)
        quickCompiler.Force() |> ignore
        Proving.prove known surroundings folder.FullName library sources |> Host.run |> Result.defaultWith failwith
    finally
        folder.Delete true

/// The same as `runWith`, in these surroundings.
let runIn surroundings known library sources : Checks.Report =
    tryRunIn surroundings known library sources |> Result.defaultWith (Diagnostics.text >> failwith)

/// Asks the prover about these modules, with `known` as what the solver said before.
let runWith known library sources = runIn (TestSurroundings.current ()) known library sources

/// Everything about these modules that can be proved, or is refuted, or the errors in them.
let tryRun sources = tryRunIn (TestSurroundings.current ()) (known ()) own sources

/// Everything about these modules that can be proved, or is refuted.
let run sources = runWith (known ()) own sources

/// The answer about the rule or promise with this name.
let answer (report: Checks.Report) name = report.Answers |> List.find (fun answer -> answer.Property.Name = name)

let verdict report name = (answer report name).Verdict
