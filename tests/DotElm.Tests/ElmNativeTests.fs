/// Programs that the compiler in Elm writes as C do what they do on .NET, and the compiler itself is one of them.
module DotElm.Tests.ElmNativeTests

open System
open System.Diagnostics
open System.IO
open DotElm.Tests.Libraries
open Xunit

let private folder = "src/DotElm.InElm"

/// The compiler's own files, by paths from the root of the repository.
let private own =
    Directory.GetFiles(Path.Combine(root, folder, "src"), "*.elm")
    |> Array.sort
    |> Array.map (fun path -> $"{folder}/src/{Path.GetFileName path}")
    |> List.ofArray

/// The platform's own packages that C has the effects of.
let private platform = [
    for path in
        [ "terminal/elm.json"; "terminal/src/Terminal.elm"; "filesystem/elm.json"; "filesystem/src/FileSystem.elm" ] ->
        $"builtin/{path}", File.ReadAllText(Path.Combine(root, "builtin", path))
]

/// Whether the compiler in Elm, on .NET, makes a program of some files, and its text in C or what is wrong.
let private answered (wanted: string) (texts: (string * string) list) =
    let takes, _ = InElm.typesOf "Compiler" "compiled"
    let answer =
        InElm.call "Compiler" "compiled" [
            wanted
            ElmValues.toElm takes[1] (Map.toList (Libraries.files ()) @ platform)
            ElmValues.toElm takes[2] texts
        ]
    let part index = answer.GetType().GetField($"Item{index}").GetValue answer
    part 0 :?> bool, string (part 1)

let private compiled wanted files =
    match answered wanted [ for path in files -> path, File.ReadAllText(Path.Combine(root, path)) ] with
    | true, text -> text
    | false, faults -> failwith faults

let private run (program: string) (arguments: string list) =
    let info = ProcessStartInfo(program, arguments, WorkingDirectory = root)
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    use started = Process.Start info
    let problems = started.StandardError.ReadToEndAsync()
    let output = started.StandardOutput.ReadToEnd()
    started.WaitForExit()
    if started.ExitCode <> 0 then failwith $"{program} ended with {started.ExitCode}: {problems.Result}"
    output

/// Builds a program with what is written by hand after it.
let private builtWith options place (text: string) (rest: string) =
    let source, program = Path.Combine(place, "main.c"), Path.Combine(place, "main")
    File.WriteAllText(source, text + rest)
    let usual = [ "-O1"; "-w"; "-I"; Path.Combine(root, folder, "native"); "-o"; program; source; "-lm" ]
    run "gcc" (options @ usual) |> ignore
    program

let private built = builtWith []

let private inFolder work =
    let place = Directory.CreateTempSubdirectory "dotelm-native"
    try
        work place.FullName
    finally
        place.Delete true

let private compiler = lazy (File.ReadAllText(Path.Combine(root, folder, "native/compiler.c")))

[<Fact>]
let ``a program in C says what it says on NET`` () =
    let text =
        compiled "Sampled.said" [ "tests/DotElm.Tests/fixtures/in-elm/src/Sampled.elm"; $"{folder}/src/NativeText.elm" ]
    // With the way that the compiler's own program writes a text.
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "int main")
    let main = "int main(void) { start(); write_text(MAIN(7), stdout); return 0; }\n"
    inFolder (fun place ->
        let program = built place text ("\n" + writing + main)
        Assert.Equal(InElm.call "Sampled" "said" [ box 7L ] :?> string, run program []))

/// What the compiler makes of itself does not depend on what ran it.
[<Fact>]
let ``the compiler in C makes the same compiler`` () =
    // The last two work in memory of their own, so that copying what they give is tried too.
    let wanted = "Compiler.compiled Project.checkOne Parsing.parse"
    let text = compiled wanted own
    inFolder (fun place ->
        let program = built place text ("\n" + compiler.Value)
        let again = run program (wanted :: List.map fst (Map.toList (Libraries.files ())) @ "--" :: own)
        if text <> again then
            let place = Seq.zip text again |> Seq.tryFindIndex (fun (a, b) -> a <> b) |> Option.defaultValue 0
            let near (text: string) = text.Substring(max 0 (place - 60), min 160 (text.Length - max 0 (place - 60)))
            failwith $"at {place} of {text.Length} and {again.Length}:\n{near text}\n---\n{near again}")

[<Theory>]
[<InlineData("main = 1 + \"a\"", "T001")>]
[<InlineData("main = String.toUpper \"a\"", "C has nothing for Elm.Kernel.String.toUpper")>]
[<InlineData("other = 1", "the program has no M.main")>]
let ``a program that cannot be made gives what is wrong`` (text: string) (expected: string) =
    let source = [ $"{folder}/src/NativeText.elm", File.ReadAllText(Path.Combine(root, folder, "src/NativeText.elm")) ]
    let isMade, said = answered "M.main" (("src/M.elm", $"module M exposing (..)\n{text}\n") :: source)
    Assert.False isMade
    Assert.Contains(expected, said)

/// A program that uses every task that C has, and holds a value of every kind while it waits.
let private withTasks =
    lazy
        (let source = "tests/DotElm.Tests/fixtures/native/src/Main.elm"
         let text = File.ReadAllText(Path.Combine(root, source))
         let library = $"{folder}/src/NativeText.elm"
         match
             answered "Main.main" [ "src/Main.elm", text; library, File.ReadAllText(Path.Combine(root, library)) ]
         with
         | true, made -> made
         | false, faults -> failwith faults)

let private asProgram = lazy (File.ReadAllText(Path.Combine(root, folder, "native/program.c")))

/// Its exit code, all bytes that it writes, and the files it leaves in a new folder that it is given.
let private left place (start: string -> ProcessStartInfo) (input: byte array) =
    let folder = Path.Combine(place, Guid.NewGuid().ToString "N")
    Directory.CreateDirectory folder |> ignore
    let info = start folder
    info.RedirectStandardInput <- true
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    use started = Process.Start info
    let all (stream: Stream) =
        use into = new MemoryStream()
        stream.CopyTo into
        Convert.ToHexString(into.ToArray())
    let problems = Threading.Tasks.Task.Run(fun () -> all started.StandardError.BaseStream)
    started.StandardInput.BaseStream.Write input
    started.StandardInput.Close()
    let output = all started.StandardOutput.BaseStream
    started.WaitForExit()
    let files =
        Directory.GetFiles(folder, "*", SearchOption.AllDirectories)
        |> Array.sort
        |> Array.map (fun path -> Path.GetRelativePath(folder, path), Convert.ToHexString(File.ReadAllBytes path))
        |> List.ofArray
    started.ExitCode, output, problems.Result, files

let private utf8 (text: string) = Text.Encoding.UTF8.GetBytes text

let private inputs = [
    utf8 (
        String.concat "\n" [
            "append a one"
            "append a zwei ü 😀"
            "lines a"
            "read a"
            "read b\r"
            "write d/e/f x;y;;z"
            "lines d/e/f"
            "read d/e/f"
            "broken a"
            "half a"
        ]
    )
    utf8 (
        String.concat "\n" [
            "append a one"
            "append d/x two"
            "append d no"
            "names ."
            "names d"
            "names nothing"
            "append .hidden x"
            "append Zed x"
            "names ."
        ]
    )
    utf8 (
        String.concat "\n" [
            "append a one"
            "write b two"
            "together a b"
            "together a none"
            "delete a"
            "delete a"
            "read a"
            "lines a"
            "delete b"
            "count 3000"
        ]
    )
    utf8 "stop 7\nnever"
    utf8 "ab\nfail with ü"
    utf8 "ab\nrest\none\r\ntwo\n\nthree"
    utf8 ""
    utf8 "\uFEFFfirst line has a mark\rsecond\r\n\n\nlast"
    [|
        yield! utf8 "abc"
        0xFFuy
        0xC3uy
        yield! utf8 " \n"
        0xF0uy
        0x9Fuy
        0x98uy
        yield! utf8 "x\n"
        0xEDuy
        0xA0uy
        0x80uy
    |]
]

/// In C it gives memory back after every step and spoils what it leaves, so that anything it forgets to keep shows.
[<Fact>]
let ``a program in C does the work that it does on NET`` () =
    inFolder (fun place ->
        let program = builtWith [ "-DFEW=1"; "-DSPOIL" ] place withTasks.Value ("\n" + asProgram.Value)
        let native folder = ProcessStartInfo(program, [ folder; "one"; "zwei ü" ])
        let project = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
        let onNet folder =
            let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
            ProcessStartInfo(
                Environment.ProcessPath,
                [ tool; "run"; "--project"; project; "--"; folder; "one"; "zwei ü" ]
            )
        for input in inputs do
            Assert.Equal(left place onNet input, left place native input)
        Assert.Equal(
            (1, "", Convert.ToHexString(utf8 "no folder ü\n"), []),
            left place (fun _ -> ProcessStartInfo program) (utf8 "")
        ))

/// Every one of 300,000 steps makes something new, in 1 MB.
[<Fact>]
let ``a program in C runs on in the memory it was given`` () =
    inFolder (fun place ->
        let program = builtWith [ "-DAREA=1048576" ] place withTasks.Value ("\n" + asProgram.Value)
        let code, _, problems, _ =
            left place (fun folder -> ProcessStartInfo(program, [ folder ])) (utf8 "count 300000\nstop 0")
        Assert.Equal((0, ""), (code, problems)))
