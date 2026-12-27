/// A project may import from the packages that its elm.json names, and `dotelm install` names one more.
module DotElm.Tests.InstallTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

let private application =
    """{ "type": "application", "dependencies": { "direct": { "elm/core": "1.0.5" }, "indirect": {} } }"""

/// The errors of a project whose only module is this one, from both compilers.
let private errors (manifest: string) (text: string) =
    quickCompiler.Force() |> ignore
    let folder = (Directory.CreateTempSubdirectory "dotelm-install").FullName
    try
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder, "elm.json"), manifest)
        File.WriteAllText(Path.Combine(folder, "src/Main.elm"), text)
        let value flow = flow |> Host.run |> Result.defaultWith (fun problem -> failwith $"%A{problem}")
        let library: Native.Own = {
            RepeatedImports = RepeatedImports.Refused
            Folders = []
            Code = []
            Listed = Catalogs.listed folder [] |> value
        }
        let theirs = Told.errors folder library Project.Part.Program |> Option.get
        let catalog = Catalogs.loadWith Project.libraries Libraries.official |> Host.run
        let catalog = catalog |> Result.defaultWith (Diagnostics.text >> failwith)
        let catalog = Catalogs.forProject folder catalog |> value
        let sources = Project.sources folder |> value
        let _, reply = Held.follow catalog sources (Held.empty catalog)
        Assert.Equal<Diagnostic list>(reply.Diagnostics, theirs)
        theirs
    finally
        Directory.Delete(folder, true)

[<Theory>]
[<InlineData("Web", "dotelm/web")>]
[<InlineData("Json.Decode", "elm/json")>]
let ``a module of a package that is not listed is refused, with what to do`` (name: string, package: string) =
    let text = $"module Main exposing (..)\n\nimport {name}\n\nvalue = 1\n"
    let error = errors application text |> List.exactlyOne
    Assert.Equal("R001", error.Code)
    Assert.Equal($"module '{name}' of {package}", error.Found)
    Assert.Contains($"dotelm install {package}", error.Hint)
    let always = Map.ofList [ package, "1.0.0" ]
    let more = Install.added always Map.empty [ package ] application |> Result.defaultWith failwith
    Assert.Empty(errors more text)

[<Fact>]
let ``a project's own module may have the name of one in a package that is not listed`` () =
    Assert.Empty(errors application "module Main exposing (..)\n\nimport Dict\n\nvalue = Dict.empty\n")

[<Fact>]
let ``without a list everything can be imported`` () =
    Assert.Empty(errors "{}" "module Main exposing (..)\n\nimport Web\n\nvalue = 1\n")

[<Fact>]
let ``a package for tests is listed as one, and one that is not there says what is`` () =
    let always, forTests = Map.ofList [ "elm/json", "1.1.4" ], Map.ofList [ "elm-explorations/test", "1.2.1" ]
    let text = Install.added always forTests [ "elm-explorations/test"; "elm/json" ] application
    let text = text |> Result.defaultWith failwith
    Assert.Equal<string list option>(Some [ "elm/core"; "elm/json"; "elm-explorations/test" ], Bootstrap.listed text)
    let package = Install.added always forTests [ "elm/json" ] """{ "type": "package", "dependencies": {} }"""
    Assert.Contains("1.1.4 <= v < 2.0.0", package |> Result.defaultWith failwith)
    match Install.added always forTests [ "elm/jsn" ] application with
    | Error problem -> Assert.Contains("elm-explorations/test", problem)
    | Ok text -> failwith text
