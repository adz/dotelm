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

/// Whether the compiler in Elm, on .NET, makes a program of some files, and its text in C or what is wrong.
let private answered (wanted: string) (texts: (string * string) list) =
    let takes, _ = InElm.typesOf "Compiler" "compiled"
    let answer =
        InElm.call "Compiler" "compiled" [
            wanted
            ElmValues.toElm takes[1] (Map.toList (Libraries.files ()))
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
let private built place (text: string) (rest: string) =
    let source, program = Path.Combine(place, "main.c"), Path.Combine(place, "main")
    File.WriteAllText(source, text + rest)
    run "gcc" [ "-O1"; "-w"; "-I"; Path.Combine(root, folder, "native"); "-o"; program; source; "-lm" ] |> ignore
    program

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
    let main = "int main(void) { start(); write_utf8(MAIN(7), stdout); return 0; }\n"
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
[<InlineData("main = String.toFloat \"1\"", "C has nothing for Elm.Kernel.String.toFloat")>]
[<InlineData("other = 1", "the program has no M.main")>]
let ``a program that cannot be made gives what is wrong`` (text: string) (expected: string) =
    let source = [ $"{folder}/src/NativeText.elm", File.ReadAllText(Path.Combine(root, folder, "src/NativeText.elm")) ]
    let isMade, said = answered "M.main" (("src/M.elm", $"module M exposing (..)\n{text}\n") :: source)
    Assert.False isMade
    Assert.Contains(expected, said)
