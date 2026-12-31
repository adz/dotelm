/// What the compiler in Elm must go on doing: its own tests in Elm, and the errors in many small programs.
module DotElm.Tests.InElmTests

open System.IO
open System.Linq
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open DotElm.Tests.Libraries
open Xunit

[<Fact>]
let ``the tests in Elm of the compiler hold`` () = Assert.Equal("", InElm.call "ProofTests" "failing" [ "" ] :?> string)

[<Theory>]
[<InlineData("port deliver : String -> Cmd msg", "deliver message = String.length message", 1, 6)>]
[<InlineData("deliver message = String.length message", "port deliver : String -> Cmd msg", 6, 1)>]
let ``a port and a value cannot share a top-level name`` first later column firstColumn =
    let text = $"port module Mail exposing (..)\n\n{first}\n{later}\n"
    let error = errorsOf [ source "Mail" text ] |> Assert.Single
    Assert.Equal("R004", error.Code)
    Assert.Equal("unique top-level name", error.Expected)
    Assert.Equal("duplicate 'deliver'", error.Found)
    Assert.Equal((4, column), (error.Range.Start.Line, error.Range.Start.Column))
    let original = Assert.Single error.Related
    Assert.Equal((3, firstColumn), (original.Range.Start.Line, original.Range.Start.Column))

/// The files as one text, as `CheckedPrograms.elm` reads them.
let private written (files: (string * string) seq) =
    files |> Seq.map (fun (path, text) -> $"{path}\u001F{text}\u001E") |> String.concat ""

/// The names of all modules that there are change with every library, so they are left out.
let private withoutNames (errors: string) =
    let line = Regex.Replace(errors, "These can be imported: [^\t\n]*", "These can be imported")
    line.Split '\n' |> Array.filter ((<>) "")

/// The programs and their errors come from the tests of an earlier compiler, which was written in F#.
[<Fact>]
let ``small programs have the errors that they always had`` () =
    let catalog =
        let files =
            DotElm.Cli.Catalogs.read root [ "library-signatures" ]
            |> DotElm.Cli.Host.run
            |> Result.defaultWith (string >> failwith)
        let under folder place = [
            for path in Directory.GetFiles(Path.Combine(root, folder), "*", SearchOption.AllDirectories) do
                if path.EndsWith ".elm" || path.EndsWith "elm.json" then
                    let part = Path.GetRelativePath(Path.Combine(root, folder), path).Replace('\\', '/')
                    $"{place}/{part}", File.ReadAllText path
        ]
        let forTests = "src/DotElm.Cli/verification/tests"
        let name = "elm-explorations-test"
        InElm.call "CheckedPrograms" "catalog" [
            written [
                yield! Map.toSeq files
                yield! under "packages/terminal" "packages/terminal"
                // Some files of the library for tests have a version of ours, which comes later and so counts.
                yield! under $"vendor/{name}/src" $"vendor/{name}/src"
                yield $"library-signatures/{name}.txt", File.ReadAllText(Path.Combine(root, forTests, $"{name}.txt"))
                yield $"vendor/{name}/elm.json", File.ReadAllText(Path.Combine(root, forTests, "elm.json"))
                yield! under $"{forTests}/Test" $"vendor/{name}/src/Test"
            ]
        ]
    let path = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "checked-programs.jsonl")
    let lines = File.ReadAllLines path
    let relaxed = JsonSerializerOptions(Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping)
    let problemIn (line: string) =
        use case = JsonDocument.Parse line
        let files = [
            for file in case.RootElement.GetProperty("files").EnumerateArray() ->
                file[0].GetString(), file[1].GetString()
        ]
        let expected = [| for error in case.RootElement.GetProperty("errors").EnumerateArray() -> error.GetString() |]
        let found = InElm.call "CheckedPrograms" "errors" [ catalog; written files ] :?> string |> withoutNames
        if found = expected then
            None, line
        else
            let text lines = String.concat "\n  " lines
            let accepted = JsonNode.Parse line
            let errors = [| for error in found -> JsonValue.Create error :> JsonNode |]
            accepted["errors"] <- JsonArray errors
            let accepted = accepted.ToJsonString relaxed
            Some $"{files}\n expected\n  {text expected}\n found\n  {text found}", accepted
    // Without a limit this takes every thread of the pool, and what other tests wait for comes seconds too late.
    let atOnce = max 1 (System.Environment.ProcessorCount / 2)
    let wrong = lines.AsParallel().AsOrdered().WithDegreeOfParallelism(atOnce).Select problemIn |> Array.ofSeq
    if System.Environment.GetEnvironmentVariable "DOTELM_ACCEPT" = "1" then
        File.WriteAllLines(path, Array.map snd wrong)
    let wrong = Array.choose fst wrong
    Assert.True(Array.isEmpty wrong, $"{wrong.Length} programs:\n" + String.concat "\n\n" (Array.truncate 5 wrong))

/// Each letter once copied all that came after it, so the errors of a project without a main module took 7 GB.
[<Fact>]
let ``a long text is written at once`` () =
    let text = String.replicate 400_000 "a"
    // The first call makes the compiler, which takes most of a minute.
    InElm.call "Editor.Json" "encodeString" [ "a" ] |> ignore
    let started = System.Diagnostics.Stopwatch.StartNew()
    Assert.Equal($"\"{text}\"", InElm.call "Editor.Json" "encodeString" [ text ] :?> string)
    Assert.True(started.Elapsed < System.TimeSpan.FromSeconds 2., $"It took {started.Elapsed}.")
