module DotElm.Tests.SurroundingsTests

open System
open System.IO
open DotElm.Cli
open DotElm.Programs
open DotElm.Tests
open DotElm.Tests.Libraries
open DotElm.Tests.TestSurroundings
open Xunit

[<Fact>]
let ``the surroundings record keeps only allowed child variables and treats empty values as absent`` () =
    let surroundings =
        Surroundings.ofPairs [
            "DOTELM_Z3", ""
            "DOTELM_FORMATTER", "/bin/elm-format"
            "DOTELM_CHECKS_HOST", ""
            "PATH", "/bin"
            "HOME", "/home/someone"
            "TEMP", "/tmp"
            "DOTELM_VERIFY_SENTINEL", "private application value"
            "SECRET", "hidden"
            "SETTING_STOP_PORT", "502"
        ]
    Assert.Equal<(string * string) list>([ "STOP_PORT", "502" ], surroundings.ForSettings)
    Assert.Equal(None, surroundings.Z3)
    Assert.Equal(Some "/bin/elm-format", surroundings.Formatter)
    Assert.Equal(None, surroundings.ChecksHost)
    let allowed = set [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64"; "SystemRoot"; "TEMP"; "TMP" ]
    Assert.All(surroundings.ForChildren, fun (name, _) -> Assert.Contains(name, allowed))
    Assert.Contains(("PATH", "/bin"), surroundings.ForChildren)
    Assert.Contains(("HOME", "/home/someone"), surroundings.ForChildren)
    Assert.Contains(("TEMP", "/tmp"), surroundings.ForChildren)
    Assert.DoesNotContain(surroundings.ForChildren, fun (name, _) -> name = "DOTELM_VERIFY_SENTINEL")
    Assert.DoesNotContain(surroundings.ForChildren, fun (name, _) -> name = "SECRET")
    Assert.Contains("DOTELM_VERIFY_SENTINEL", surroundings.Names)
    Assert.Contains("SECRET", surroundings.Names)

[<Fact>]
let ``a proof uses the z3 path it is given instead of the bundled one`` () =
    let surroundings = { current () with Z3 = Some "/nowhere/z3" }
    let property =
        rules
            "Properties"
            ("module Properties exposing (..)\np : Int -> Int -> Bool\n"
             + "p first second =\n    first < 0 || second <= 0 || first // second <= first")
    let folder = Directory.CreateTempSubdirectory("dotelm-surroundings-")
    try
        let path = Path.Combine(folder.FullName, property.Path)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, property.Text)
        quickCompiler.Force() |> ignore
        let report =
            Proving.prove (Proving.Known []) false surroundings folder.FullName own [ property ]
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith)
        let answer = Assert.Single report.Answers
        Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
        Assert.Contains("/nowhere/z3", answer.Diagnostic.Found)
    finally
        folder.Delete true

[<Fact>]
let ``the formatter uses the path it is given instead of the bundled one`` () =
    let surroundings = { current () with Formatter = Some "/nowhere/elm-format" }
    let outcome = Format.formatText surroundings.Formatter "module A exposing (x)\n\n\nx =\n    1\n" |> Host.get
    Assert.True(outcome.Problem.IsSome, "the missing formatter must be reported")
    Assert.Contains("/nowhere/elm-format", outcome.Problem.Value)

[<Fact>]
let ``only the host reads environment variables`` () =
    let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
    let offenders = [
        for pattern in [ "*.fs"; "*.cs" ] do
            for path in Directory.GetFiles(Path.Combine(root, "src"), pattern, SearchOption.AllDirectories) do
                if
                    not (path.Contains("/obj/", StringComparison.Ordinal))
                    && not (path.Contains("/bin/", StringComparison.Ordinal))
                    && Path.GetFileName path <> "Host.fs"
                    && File.ReadAllText(path).Contains("Environment.GetEnvironmentVariable")
                then
                    yield Path.GetRelativePath(root, path)
    ]
    Assert.Empty offenders
