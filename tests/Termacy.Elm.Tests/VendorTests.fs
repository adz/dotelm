module Termacy.Elm.Tests.VendorTests

open System
open System.IO
open System.Security.Cryptography
open Xunit

let private vendorRoot =
    match Environment.GetEnvironmentVariable "TERMACY_ELM_TEST_VENDOR" with
    | null
    | "" -> Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../vendor"))
    | path -> Path.GetFullPath path

let private verifyPackage directory =
    let manifest = Path.Combine(directory, "SHA256SUMS")

    Assert.True(
        File.Exists manifest,
        $"{manifest}: expected checksum manifest; found missing file. Restore the vendored package."
    )

    let listed =
        File.ReadAllLines manifest
        |> Array.map (fun line ->
            let hash = line.Substring(0, 64)
            let relative = line.Substring(66).Replace("./", "")
            let path = Path.Combine(directory, relative)

            Assert.True(
                File.Exists path,
                $"{path}: expected listed file; found missing file. Restore the vendored file."
            )

            let actual =
                SHA256.HashData(File.ReadAllBytes path)
                |> Convert.ToHexString
                |> fun s -> s.ToLowerInvariant()

            Assert.True((hash = actual), $"{path}: expected SHA256 {hash}; found {actual}. Restore the vendored file.")
            relative)
        |> Set.ofArray

    let actual =
        Directory.GetFiles(directory, "*", SearchOption.AllDirectories)
        |> Array.map (fun path -> Path.GetRelativePath(directory, path).Replace('\\', '/'))
        |> Array.filter (fun path -> path <> "SHA256SUMS" && path <> "SOURCE.txt")
        |> Set.ofArray

    let unlisted = Set.difference actual listed

    Assert.True(
        Set.isEmpty unlisted,
        $"{directory}: expected every vendored file to be listed; found unlisted files {unlisted}. Remove unexpected files or correct the manifest from upstream."
    )

[<Fact>]
let ``vendored packages match their checksum manifests`` () =
    let packages = Directory.GetDirectories vendorRoot
    Assert.NotEmpty packages

    for package in packages do
        verifyPackage package

[<Theory>]
[<InlineData("changed")>]
[<InlineData("missing")>]
[<InlineData("unlisted")>]
let ``checksum verification rejects damaged package copies`` damage =
    let directory = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory directory |> ignore

    try
        let path = Path.Combine(directory, "example.elm")
        File.WriteAllText(path, "original")

        let hash =
            SHA256.HashData(File.ReadAllBytes path)
            |> Convert.ToHexString
            |> fun s -> s.ToLowerInvariant()

        File.WriteAllText(Path.Combine(directory, "SHA256SUMS"), $"{hash}  ./example.elm\n")
        verifyPackage directory

        match damage with
        | "changed" -> File.WriteAllText(path, "Original")
        | "missing" -> File.Delete path
        | _ -> File.WriteAllText(Path.Combine(directory, "extra.elm"), "extra")

        let error = Assert.ThrowsAny<Exception>(fun () -> verifyPackage directory)
        Assert.Contains("expected", error.Message)
        Assert.Contains("found", error.Message)
    finally
        Directory.Delete(directory, true)
