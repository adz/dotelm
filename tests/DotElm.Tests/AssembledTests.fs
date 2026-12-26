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

let private assemblies = typeof<Order>.Assembly :: Libraries.builtInCode

let private catalog =
    lazy
        (Catalogs.loadWith Project.libraries Libraries.builtIn
         |> Host.run
         |> Result.defaultWith (sprintf "%A" >> failwith))

let private quickly folder purpose =
    // Makes the compiler when it is not there yet.
    Native.compiler |> Host.run |> Result.defaultWith failwith |> ignore
    let sources = Project.sources folder |> Host.run |> Result.defaultWith (string >> failwith)
    sources, Assembled.build id "Program" folder sources purpose

let private purposeOf main = if main = "" then Build.Purpose.Call else Build.Purpose.Run main

[<Theory>]
[<InlineData("examples/modbus", "")>]
[<InlineData("examples/rules", "")>]
[<InlineData("src/DotElm.InElm", "")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Main.main")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Talk.main")>]
let ``both compilers make the same program`` (folder: string) (main: string) =
    let purpose = purposeOf main
    let sources, theirs = quickly (Path.Combine(root, folder)) purpose
    let theirs = theirs |> Option.defaultWith (fun () -> failwith "refused")
    let library, contents = Library.load assemblies, Bootstrap.contents catalog.Value
    let modules, roots, main = Build.entry library id catalog.Value sources purpose |> Result.defaultWith failwith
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

/// Which of them are made. Each has a value `main` that runs, but for what is said to be wrong.
[<Theory>]
[<InlineData("(main)", "main = Task.succeed 1", true)>]
[<InlineData("(other)", "other = 1\n\nmain = Task.succeed other", false)>]
[<InlineData("(main)", "main = 1 + \"a\"", false)>]
[<InlineData("(main)", "main = \"no program\"", false)>]
[<InlineData("(other)", "other = 1", false)>]
[<InlineData("(main)", "main { size } = Task.succeed (size + 1)", false)>]
let ``a program that is wrong or takes settings is left to the other compiler`` exposed text isMade =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        let text = $"module Main exposing {exposed}\n\nimport Task\n\n{text}\n"
        File.WriteAllText(Path.Combine(folder.FullName, "src", "Main.elm"), text)
        let _, made = quickly folder.FullName (Build.Purpose.Run "Main.main")
        Assert.Equal(isMade, made.IsSome)
    finally
        folder.Delete true
