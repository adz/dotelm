/// `check --fresh` asks the compiler that is written in Elm. It has to say the same as the one in F#, to the letter.
module DotElm.Tests.ToldTests

open System.IO
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private value found = found |> Host.run |> Result.defaultWith (fun problem -> failwith $"{problem}")

let private inProject (files: (string * string) list) work =
    let folder = Directory.CreateTempSubdirectory "dotelm-"
    try
        for name, text in files do
            let path = Path.Combine(folder.FullName, name)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        work folder.FullName
    finally
        folder.Delete true

/// What both say of a project: the errors as text and as JSON, which are what the command prints.
let private same (files: (string * string) list) =
    // Makes the compiler when it is not there yet.
    Native.compiler |> value |> ignore
    inProject files (fun folder ->
        let sources = Project.sources folder |> value
        let settings = Settings.read folder |> value
        let library: Native.Own = { RepeatedImports = settings.RepeatedImports; Folders = []; Code = [] }
        let catalog =
            Catalogs.loadWith Project.libraries Libraries.builtIn
            |> value
            |> fun catalog -> Catalogs.forProject folder catalog |> value
        let ours = (Session.check sources catalog).Diagnostics
        let theirs =
            Told.errors folder library |> Option.defaultWith (fun () -> failwith "the compiler in Elm did not answer")
        Assert.Equal(Diagnostics.text ours, Diagnostics.text theirs)
        Assert.Equal(
            Diagnostics.json (Diagnostics.lineAt sources) ours,
            Diagnostics.json (Diagnostics.lineAt sources) theirs
        )
        [ for error in theirs -> error.Code ])

let private source name body = $"src/{name}.elm", $"module {name} exposing (..)\n\n{body}\n"

[<Fact>]
let ``a project without errors has none`` () =
    Assert.Equal<string list>([], same [ source "Main" "import Dict\n\nnames = Dict.empty" ])

[<Fact>]
let ``errors of every stage are told the same`` () =
    let codes =
        same [
            source "Main" "import Part\nimport Missing\n\nname : String\nname = Part.size\n\nother = unknown"
            source "Part" "size = 1.5"
            source "Twice" "one = 1\n\none = 2"
            source "Syntax" "x = )"
            source "First" "import Second\n\na = Second.b"
            source "Second" "import First\n\nb = First.a"
            source "Partly" "type Way = Left | Right\n\nturn way =\n    case way of\n        Left -> 1"
        ]
    for code in [ "P001"; "T001" ] do
        Assert.Contains(code, codes)
    Assert.True((List.distinct codes).Length >= 5, $"only {List.distinct codes}")

[<Fact>]
let ``what an error quotes can have tabs, backslashes and letters of any kind`` () =
    let codes =
        same [
            source "Main" "x = \"a\\q\"\n\ny = 'é\\t\\\\𝄞'"
            source "Tabs" "x =\t1"
            source "Text" "x : Int\nx = \"\\\\t\\n ü\""
        ]
    Assert.NotEmpty codes

[<Fact>]
let ``the settings of a project count`` () =
    let files = [
        source "A" "type T = T Int"
        source "B" "type T = T Bool"
        "src/Use.elm",
        "module Use exposing (..)\n\nimport A exposing (T)\nimport B exposing (T)\n\nsame : T -> T\nsame t = t\n"
    ]
    Assert.NotEmpty(same files)
    Assert.Empty(same (("dotelm.json", "{ \"repeatedImports\": \"warn\" }") :: files))
    let foreign = [ "src/Out.elm", "foreign module Out exposing (..)\n\nx : Int\n" ]
    let library =
        "elm.json", """{ "type": "package", "name": "a/b", "version": "1.0.0", "exposed-modules": [ "Out" ] }"""
    Assert.NotEqual<string list>(same foreign, same (library :: foreign))
