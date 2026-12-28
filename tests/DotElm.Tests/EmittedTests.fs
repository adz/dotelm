/// The bytes the compiler emits for each example project, as committed hashes,
/// so that any change to emitted code is seen and accepted on purpose (`mise run accept`).
/// `--short-paths` makes the bytes the same in any folder.
module DotElm.Tests.EmittedTests

open System
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Threading.Tasks
open Xunit

let private fixtures = Path.Combine(__SOURCE_DIRECTORY__, "fixtures")
let private hashes = Path.Combine(fixtures, "emitted-hashes.txt")

/// Projects whose emitted code is pinned: the example answers and the mutation fixtures.
let private projects () =
    [ "answers"; "mutation" ]
    |> List.collect (fun group ->
        Directory.GetDirectories(Path.Combine(fixtures, group))
        |> Array.filter (fun folder -> Directory.Exists(Path.Combine(folder, "src")))
        |> Array.map (fun folder -> group + "/" + Path.GetFileName folder)
        |> List.ofArray)
    |> List.sort

let private build (project: string) (output: string) =
    let start = ProcessStartInfo(RedirectStandardOutput = true, RedirectStandardError = true)
    if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
        start.FileName <- Environment.ProcessPath
        start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "dotelm.dll"))
    else
        start.FileName <- Path.Combine(AppContext.BaseDirectory, "dotelm")
    for argument in [ "build"; "--project"; Path.Combine(fixtures, project); "--out"; output; "--short-paths" ] do
        start.ArgumentList.Add argument
    use command = Process.Start start
    let text = command.StandardOutput.ReadToEndAsync()
    let problems = command.StandardError.ReadToEnd()
    command.WaitForExit()
    Assert.True((command.ExitCode = 0), $"{project}: {problems}{text.Result}")
    Convert.ToHexString(SHA256.HashData(File.ReadAllBytes output)).ToLowerInvariant()

/// An assembly refers to the .NET that the tool runs on, so the committed hashes hold for one version of it.
let private isCommitted = Environment.Version.Major = 10

[<Fact>]
let ``emitted code is byte for byte the committed code`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-emitted"
    try
        // One process per project, side by side. The compiler is made once before the projects start.
        Libraries.quickCompiler.Force() |> ignore
        let actual =
            projects ()
            |> List.map (fun project ->
                Task.Run(fun () ->
                    project + " " + build project (Path.Combine(folder.FullName, project.Replace('/', '-') + ".dll"))))
            |> List.toArray
            |> Task.WhenAll
            |> fun waiting -> waiting.GetAwaiter().GetResult() |> List.ofArray
        if Environment.GetEnvironmentVariable "DOTELM_ACCEPT" = "1" then File.WriteAllLines(hashes, actual)
        let expected = File.ReadAllLines hashes |> Array.filter (fun line -> line.Trim() <> "") |> List.ofArray
        let changed =
            Set.difference (Set.ofList actual) (Set.ofList expected) |> Set.map (fun line -> line.Split(' ')[0])
        let gone = Set.difference (Set.ofList expected) (Set.ofList actual) |> Set.map (fun line -> line.Split(' ')[0])
        Assert.True(
            not isCommitted || Set.isEmpty changed && Set.isEmpty gone,
            "Emitted code changed for: "
            + String.Join(", ", Set.union changed gone)
            + ". If intended, run `mise run accept` and commit."
        )
    finally
        folder.Delete true
