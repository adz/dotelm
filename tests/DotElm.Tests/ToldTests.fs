/// `check --fresh` asks the compiler that is written in Elm. It has to say the same as the one in F#, to the letter.
module DotElm.Tests.ToldTests

open System.IO
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private value found = found |> Host.run |> Result.defaultWith (fun problem -> failwith $"{problem}")

let private errorsOf folder library part =
    Told.errors folder library part |> Option.defaultWith (fun () -> failwith "the compiler in Elm did not answer")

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
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    inProject files (fun folder ->
        let sources = Project.sources folder |> value
        let settings = Settings.read folder |> value
        let library: Native.Own = {
            RepeatedImports = settings.RepeatedImports
            Folders = []
            Code = []
            Listed = None
        }
        let catalog =
            Catalogs.loadWith Project.libraries Libraries.official
            |> value
            |> fun catalog -> Catalogs.forProject folder catalog |> value
        let ours = (Session.check sources catalog).Diagnostics
        let theirs = errorsOf folder library Project.Part.Program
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
let ``an error that points into a library names the same file`` () =
    let codes =
        same [ source "Main" "import Task\nimport Terminal\n\nmain : Task.Task String ()\nmain = Terminal.write 1" ]
    Assert.Equal<string list>([ "T001" ], codes)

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

/// `--libraries` leaves the work to the compiler in F#, as the one in Elm only knows the packages of the tool.
[<Fact>]
let ``a check tells errors in rules and tests as the compiler in F# does`` () =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let test body =
        "module CountTests exposing (suite)\n\nimport Count\nimport Expect\nimport Test exposing (Test, test)\n\n\n"
        + $"suite : Test\nsuite =\n    test \"one\" (\\_ -> Expect.equal 2 ({body}))\n"
    let project body rule = [
        source "Count" "next : Int -> Int\nnext number = number + 1"
        "tests/CountTests.elm", test body
        "checks/Rules.elm",
        $"module Rules exposing (..)\n\nimport Count\n\n\ngrows : Int -> Bool\ngrows number = {rule}\n"
    ]
    let check folder more = VerificationTests.invoke ([ "check"; "--project"; folder; "--alone" ] @ more)
    for body, rule, expected in
        [
            "Count.next 1", "Count.next 1 == 2", 0
            "Count.next \"1\"", "Count.next 1 == 2", 1
            "Count.next 1", "Count.last number", 1
            "Fuzz.int", "Test.fuzz", 1
        ] do
        inProject (project body rule) (fun folder ->
            let library: Native.Own = {
                RepeatedImports = RepeatedImports.Refused
                Folders = []
                Code = []
                Listed = None
            }
            let found = errorsOf folder library Project.Part.Everything
            Assert.Equal((body, expected = 1), (body, not found.IsEmpty))
            let code, said, _ = check folder []
            let slowCode, slowSaid, _ = check folder [ "--libraries"; Project.libraries ]
            Assert.Equal((expected, slowSaid), (code, said))
            Assert.Equal(expected, slowCode))

[<Fact>]
let ``build and run tell errors without the compiler in F#, and in the same words`` () =
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let files = [
        source "Main" "import Task\nimport Terminal\n\nmain : Task.Task String ()\nmain = Terminal.write 1"
        source "Other" "import Missing"
    ]
    inProject files (fun folder ->
        let out = Path.Combine(folder, "out.dll")
        for command in
            [
                [ "run"; "--project"; folder ]
                [ "build"; "--project"; folder; "--main"; "Main.main"; "--out"; out ]
                [ "build"; "--project"; folder; "--main"; "Main.main"; "--out"; out; "--format"; "msbuild" ]
            ] do
            let code, said, aside = VerificationTests.invoke (command @ [ "--timings" ])
            let slowCode, slowSaid, slowAside =
                VerificationTests.invoke (command @ [ "--timings"; "--libraries"; Project.libraries ])
            Assert.Equal((1, 1), (code, slowCode))
            Assert.Equal(slowSaid, said)
            Assert.Contains("T001", said)
            Assert.Contains("loading the libraries", slowAside)
            Assert.DoesNotContain("loading the libraries", aside)
            Assert.False(File.Exists out))
