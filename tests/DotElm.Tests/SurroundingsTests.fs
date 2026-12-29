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

[<Theory>]
[<InlineData("DOTELM_THREADS", "0")>]
[<InlineData("DOTELM_THREADS", "-2")>]
[<InlineData("DOTELM_THREADS", "all")>]
[<InlineData("DOTELM_MEMORY", "4GB")>]
let ``a limit that is no whole number of 1 or more is told`` (name: string) (value: string) =
    let mistake = Surroundings.mistake [ name, value ] |> Option.defaultValue "nothing"
    Assert.StartsWith($"{name} is \"{value}\". Expected a whole number of 1 or more: how many", mistake)

[<Fact>]
let ``as many work at the same time as DOTELM_THREADS allows, and never more than help`` () =
    let atOnce value = OwnThreads.perProcessor (Surroundings.ofPairs [ "DOTELM_THREADS", value ]) (fun _ -> 8)
    Assert.Equal(None, Surroundings.mistake [ "DOTELM_THREADS", "3"; "DOTELM_MEMORY", "4000"; "PATH", "x" ])
    Assert.Equal<int list>([ 3; 8; 8 ], List.map atOnce [ "3"; "100"; "" ])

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
            Proving.prove (Proving.Known []) surroundings folder.FullName own [ property ]
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith)
        let answer = Assert.Single report.Answers
        Assert.Equal(Checks.Verdict.Unknown, answer.Verdict)
        Assert.Contains("/nowhere/z3", answer.Diagnostic.Found)
    finally
        folder.Delete true

[<Fact>]
let ``only the host reads environment variables`` () =
    let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
    // The program that `dotelm` starts is a host of its own, and so is each program that Standalone.fs writes.
    let hosts = [ "Host.fs"; "Tool.cs"; "Standalone.fs" ]
    let offenders = [
        for pattern in [ "*.fs"; "*.cs" ] do
            for path in Directory.GetFiles(Path.Combine(root, "src"), pattern, SearchOption.AllDirectories) do
                if
                    not (path.Contains("/obj/", StringComparison.Ordinal))
                    && not (path.Contains("/bin/", StringComparison.Ordinal))
                    && not (hosts |> List.contains (Path.GetFileName path))
                    && File.ReadAllText(path).Contains("Environment.GetEnvironmentVariable")
                then
                    yield Path.GetRelativePath(root, path)
    ]
    Assert.Empty offenders
