module Termacy.Elm.Tests.VersionsTests

open System.IO
open System.Text.RegularExpressions
open Termacy.Elm.Tests.Libraries
open Xunit

[<Fact>]
let ``the SDK version is said once`` () =
    let read path =
        File.ReadAllText(Path.Combine(root, path))

    let version (text: string) =
        Regex.Match(text, "10\\.0\\.\\d+").Value

    let sdk = version (read "global.json")
    Assert.False(System.String.IsNullOrEmpty sdk)
    Assert.Equal(sdk, version (read "mise.toml"))
    Assert.Contains(sdk, read "examples/terminal/README.md")
    Assert.Contains($"<TargetFramework>net{sdk.Substring(0, 4)}</TargetFramework>", read "Directory.Build.props")

[<Fact>]
let ``the runtime names the same elm/core as the pinned library`` () =
    let pinned = File.ReadAllText(Path.Combine(root, "library-signatures/elm-core.txt"))

    let version =
        Regex.Match(pinned, "package elm/core (\\d+\\.\\d+\\.\\d+)").Groups[1].Value

    Assert.False(System.String.IsNullOrEmpty version)
    Assert.Contains($"elm/core@{version}", File.ReadAllText(Path.Combine(root, "src/Termacy.Elm.Core/Numbers.cs")))
