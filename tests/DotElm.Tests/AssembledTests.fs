/// `build` and `run` make their programs with the compiler that is written in Elm. They have the same classes, methods
/// and instructions as those of the one in F#, and whatever it refuses is left to that one.
module DotElm.Tests.AssembledTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate
open DotElm.Core
open DotElm.Tests.Libraries
open Xunit

let private assemblies = typeof<Order>.Assembly :: Libraries.officialCode

let private catalog =
    lazy
        (Catalogs.loadWith Project.libraries Libraries.official
         |> Host.run
         |> Result.defaultWith (Diagnostics.text >> failwith))

let private none: Native.Own = { RepeatedImports = RepeatedImports.Refused; Folders = []; Code = []; Listed = None }

let private quickly folder library purpose =
    // Makes the compiler when it is not there yet.
    DotElm.Tests.Libraries.quickCompiler.Force() |> ignore
    let sources = Project.sources folder |> Host.run |> Result.defaultWith (string >> failwith)
    sources, Assembled.build id "Program" folder library sources purpose

let private purposeOf main = if main = "" then Build.Purpose.Call else Build.Purpose.Run main

/// Compares the program that the compiler in Elm made with that of the one in F#.
let private same catalog assemblies sources purpose theirs =
    let library, contents = Library.load assemblies, Bootstrap.contents catalog
    let modules, roots, main = Build.entry library id catalog sources purpose |> Result.defaultWith failwith
    let ours =
        Emit.finished "Program" library contents modules roots main
        |> Result.defaultWith (String.concat "\n" >> failwith)
    let _, _, program, _ = Emit.reach true library contents modules roots main
    let parts image =
        Disassembly.parts (ElmInstructionTests.shortNames program roots) image
        // The F# version names the assembly of the basic types with a field.
        |> List.filter (fun (name, _) -> name <> "Image::System.Runtime" && name <> "<Module>")
    let ours', theirs' = parts ours, parts theirs
    let onlyElm = Set.ofList (List.map fst theirs') - Set.ofList (List.map fst ours') |> Set.toList
    match ElmInstructionTests.differences ours' theirs' @ [ for name in onlyElm -> $"only in Elm: {name}" ] with
    | [] -> ()
    | wrong -> failwith (String.concat "\n" ($"{wrong.Length} of {ours'.Length} parts differ" :: List.truncate 8 wrong))
    Assert.Equal<string list>(Disassembly.sources ours, Disassembly.sources theirs)
    match Disassembly.outsideDiffers ours theirs with
    | [] -> ()
    | different -> failwith (different |> List.truncate 40 |> String.concat "\n")

[<Theory>]
[<InlineData("examples/modbus", "")>]
[<InlineData("examples/rules", "")>]
[<InlineData("src/DotElm.InElm", "")>]
[<InlineData("tests/DotElm.Tests/fixtures/types", "")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Main.main")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Talk.main")>]
let ``both compilers make the same program`` (folder: string) (main: string) =
    let purpose = purposeOf main
    let sources, theirs = quickly (Path.Combine(root, folder)) none purpose
    let theirs = theirs |> Option.defaultWith (fun () -> failwith "refused")
    same catalog.Value assemblies sources purpose theirs

/// A `main` that takes every kind of setting.
let private settings =
    """main : { size : Int, name : String, rate : Float, isOn : Bool, most : Maybe Int } -> Task.Task x ()
main { size, name, rate, isOn, most } =
    [ String.fromInt (size + Maybe.withDefault 1 most), name, String.fromFloat (rate / 2) ]
        |> (::) (if isOn then "on" else "off")
        |> String.concat
        |> Things.note
"""

/// A project with one module and a library, whose .NET code is in this assembly.
type private Mine() =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    let write part (text: string) =
        let path = Path.Combine(folder.FullName, part)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, text)
    do
        for KeyValue(path, text) in BoundaryTests.library do
            write $"things/{path}" text
    member val Library: Native.Own =
        { none with Folders = [ Path.Combine(folder.FullName, "things") ]; Code = [ typeof<Things.Meter>.Assembly ] }
    member _.Write(part, text) = write part text
    member _.MadeWith library text =
        write "src/Main.elm" $"module Main exposing (main)\n\nimport Task\nimport Things\nimport Wrong\n\n{text}\n"
        quickly folder.FullName library (Build.Purpose.Run "Main.main")
    member this.Made text = this.MadeWith this.Library text
    interface IDisposable with
        member _.Dispose() = folder.Delete true

[<Fact>]
let ``a project with its own library is made the same, unless its .NET code has other types`` () =
    use mine = new Mine()
    let catalog =
        Catalogs.loadWith Project.libraries (Libraries.official @ mine.Library.Folders)
        |> Host.run
        |> Result.defaultWith (Diagnostics.text >> failwith)
    for text in [ "main = Things.note \"x\""; settings ] do
        let sources, theirs = mine.Made text
        same catalog (assemblies @ mine.Library.Code) sources (Build.Purpose.Run "Main.main") (Option.get theirs)
    for name in [ "number"; "limited"; "placed"; "missing" ] do
        Assert.Equal(None, mine.Made $"main = Task.succeed (Wrong.{name} 1)" |> snd)

/// One change makes the library wrong, and the program does not use what is wrong.
[<Theory>]
[<InlineData("elm.json", "\"Cycle\"", "\"Nowhere\"")>]
[<InlineData("elm.json", "1.0.0 <= v < 2.0.0", "7.0.0 <= v < 8.0.0")>]
[<InlineData("elm.json", "demo/things", "dotelm/settings")>]
[<InlineData("src/Cycle.elm", "type Cycle state", "type Cycle state =")>]
[<InlineData("src/Cycle.elm", "period : Float", "period : Flout")>]
let ``a program with a wrong library is left to the other compiler`` (path: string) (right: string) (wrong: string) =
    use mine = new Mine()
    let text = BoundaryTests.library[path]
    Assert.Contains(right, text)
    mine.Write($"things/{path}", text.Replace(right, wrong))
    Assert.Equal(None, mine.Made "main = Things.note \"x\"" |> snd)

[<Fact>]
let ``a module of a library that nothing exposed leads to is not read`` () =
    use mine = new Mine()
    mine.Write("things/src/Old.elm", "module Old exposing (..)\n\nimport Nowhere\n\n\nold =\n    1 +\n")
    Assert.NotEqual(None, mine.Made "main = Things.note \"x\"" |> snd)

/// A project can say that the last import of a type counts.
[<Fact>]
let ``a type named in two imports is refused, or the last one counts`` () =
    use mine = new Mine()
    for name, content in [ "One", "One"; "Two", "Two" ] do
        mine.Write(
            $"src/{name}.elm",
            $"module {name} exposing (Id)\n\n\ntype alias Id =\n    {{ {content.ToLower()} : Int }}\n"
        )
    let text = "main = Task.succeed (idOf { two = 1 })\n\nidOf : Id -> Int\nidOf id = id.two"
    let imports = "import One exposing (Id)\nimport Two exposing (Id)\n"
    Assert.Equal(None, mine.Made(imports + text) |> snd)
    let library = { mine.Library with RepeatedImports = RepeatedImports.LastCounts }
    let sources, theirs = mine.MadeWith library (imports + text)
    let catalog =
        Catalogs.loadWith Project.libraries (Libraries.official @ library.Folders)
        |> Host.run
        |> Result.defaultWith (Diagnostics.text >> failwith)
        |> Bootstrap.withRepeatedImports library.RepeatedImports
    same catalog (assemblies @ library.Code) sources (Build.Purpose.Run "Main.main") (Option.get theirs)

/// .NET as it is stays inside the library.
[<Fact>]
let ``a program with a library that exposes what dotelm bind wrote is left to the other compiler`` () =
    use mine = new Mine()
    mine.Write("things/things.bind.json", """{ "module": "Things" }""")
    Assert.Equal(None, mine.Made "main = Things.note \"x\"" |> snd)

/// Which of them are made. Each has a value `main` that runs, but for what is said to be wrong.
[<Theory>]
[<InlineData("(main)", "main = Task.succeed 1", true)>]
[<InlineData("(other)", "other = 1\n\nmain = Task.succeed other", false)>]
[<InlineData("(main)", "main = 1 + \"a\"", false)>]
[<InlineData("(main)", "main = \"no program\"", false)>]
[<InlineData("(other)", "other = 1", false)>]
[<InlineData("(main)", "main { list } = Task.succeed (1 :: list)", false)>]
let ``a program that is wrong is left to the other compiler`` exposed text isMade =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        let text = $"module Main exposing {exposed}\n\nimport Task\n\n{text}\n"
        File.WriteAllText(Path.Combine(folder.FullName, "src", "Main.elm"), text)
        let _, made = quickly folder.FullName none (Build.Purpose.Run "Main.main")
        Assert.Equal(isMade, made.IsSome)
    finally
        folder.Delete true
