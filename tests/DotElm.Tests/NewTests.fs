/// `dotelm new` and `dotelm run`, as someone uses them in a folder of their own.
[<DotElm.Tests.SideBySide>]
module DotElm.Tests.NewTests

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open System.Threading
open Xunit

let private start folder (arguments: string list) =
    let host = Environment.ProcessPath
    let start =
        ProcessStartInfo(
            host,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            RedirectStandardInput = true
        )
    start.WorkingDirectory <- folder
    start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "dotelm.dll"))
    arguments |> List.iter start.ArgumentList.Add
    Process.Start start

let internal dotelm folder arguments =
    use running = start folder arguments
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    if not (running.WaitForExit 120_000) then
        running.Kill true
        failwith $"{arguments} did not end."
    running.ExitCode, output.Result, errors.Result

let internal inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-new-"
    try
        work folder.FullName
    finally
        folder.Delete true

let internal expect code (part: string) (result: int * string * string) =
    let found, output, errors = result
    Assert.True((found = code), $"{found}: {output}{errors}")
    Assert.Contains(part, output + errors)

[<Fact>]
let ``a new program runs, checks, and may be released`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "dotelm run --project ."
        let shop = Path.Combine(folder, "shop")
        dotelm shop [ "run"; "--project"; "."; "--"; "4200" ] |> expect 0 "With delivery: 4700 cents"
        dotelm shop [ "test"; "--project"; "." ] |> expect 0 "2 tests: 2 passed"
        dotelm shop [ "check"; "--project"; "." ] |> expect 0 "OK: 2 tests passed."
        dotelm shop [ "format"; "--project"; "."; "--check" ] |> expect 0 ""
        dotelm shop [ "build"; "--project"; "."; "--main"; "Main.main"; "--release"; "--out"; "out/Shop.dll" ]
        |> expect 0 "0 proved, 0 tested not proved"
        dotelm folder [ "new"; "shop" ] |> expect 2 "already there")

[<Fact>]
let ``a release still works out unused let values`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        File.WriteAllText(
            Path.Combine(shop, "src", "Strict.elm"),
            """module Strict exposing (result)

result : Int -> Int
result number =
    let
        _ = modBy 0 number
        _ = Debug.todo "second"
    in
    1
"""
        )
        let destination = Path.Combine(shop, "out", "Released.dll")
        dotelm shop [ "build"; "--project"; "."; "--release"; "--out"; destination ] |> expect 0 "0 proved"
        let image = Generated.Running(File.ReadAllBytes destination)
        image.Start()
        let result = image.Assembly.GetType("Strict").GetMethod "result"
        let call () = result.Invoke(null, Reflection.BindingFlags.DoNotWrapExceptions, null, [| 4L |], null) |> ignore
        let fault = Assert.Throws<DotElm.ElmFault>(call)
        Assert.Contains("modBy 0 4", fault.Message))

let private kept project = Path.Combine(project, "obj", "dotelm", "Main.main.program")

[<Fact>]
let ``an unchanged program starts without being made again, and any change makes it again`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        let run () = dotelm shop [ "run"; "--project"; "."; "--"; "4200" ]
        let main = Path.Combine(shop, "src", "Main.elm")
        let first = File.ReadAllText main
        let second = first.Replace("With delivery", "With transport")
        Assert.NotEqual<string>(first, second)
        run () |> expect 0 "With delivery: 4700 cents"
        let ofFirst = File.ReadAllBytes(kept shop)
        File.WriteAllText(main, second)
        run () |> expect 0 "With transport: 4700 cents"
        let ofSecond = File.ReadAllBytes(kept shop)
        // Under the second one's key, the first one's program: only one that is not made again says what it says.
        File.WriteAllBytes(kept shop, Array.append ofSecond[..31] ofFirst[32..])
        run () |> expect 0 "With delivery: 4700 cents"
        // The compiler in Elm is put beside the libraries when it is made, which changes no program.
        let made = Path.Combine(DotElm.Cli.Project.libraries, "native", "made")
        Directory.CreateDirectory made |> ignore
        let another = Path.Combine(made, $"another-{Guid.NewGuid():N}")
        File.WriteAllText(another, "")
        try
            run () |> expect 0 "With delivery: 4700 cents"
        finally
            File.Delete another
        // Its settings are a part of it as well.
        File.WriteAllText(Path.Combine(shop, "dotelm.json"), "{ \"repeatedImports\": \"warn\" }")
        run () |> expect 0 "With transport: 4700 cents")

[<Fact>]
let ``a kept program that is damaged is made again`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        let run () = dotelm shop [ "run"; "--project"; "."; "--"; "4200" ] |> expect 0 "With delivery: 4700 cents"
        run ()
        let whole = File.ReadAllBytes(kept shop)
        // As after a power failure while the disk was writing.
        let endless = Array.append whole[.. whole.Length - 65] (Array.zeroCreate 64)
        for damaged in [ [||]; whole[..40]; whole[.. whole.Length / 2]; endless ] do
            File.WriteAllBytes(kept shop, damaged)
            run ()
            Assert.Equal(whole.Length, File.ReadAllBytes(kept shop).Length))

/// Every module imports elm/core without saying so, and there is no line that could be quoted for that.
[<Fact>]
let ``an elm.json without elm/core gives one error at the name of the module`` () =
    inFolder (fun folder ->
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        File.WriteAllText(
            Path.Combine(folder, "elm.json"),
            """{ "type": "application", "source-directories": [ "src" ], "elm-version": "0.19.1", """
            + """"dependencies": { "direct": {}, "indirect": {} }, "test-dependencies": { "direct": {}, "indirect": {} } }"""
        )
        File.WriteAllText(Path.Combine(folder, "src", "A.elm"), "module A exposing (x)\nx = 1\n")
        let code, output, _ = dotelm folder [ "check"; "--project"; "."; "--fresh"; "--format"; "json" ]
        Assert.Equal(1, code)
        use answer = System.Text.Json.JsonDocument.Parse output
        let found = Assert.Single(answer.RootElement.GetProperty("diagnostics").EnumerateArray())
        Assert.Equal("R001", found.GetProperty("code").GetString())
        Assert.Equal("module A exposing (x)", found.GetProperty("source").GetString())
        Assert.Equal(8, found.GetProperty("range").GetProperty("start").GetProperty("column").GetInt32()))

[<Fact>]
let ``a change in a library makes the program again`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 "Made tank"
        let tank = Path.Combine(folder, "tank")
        let main = Path.Combine(tank, "src", "Main.elm")
        dotelm tank [ "install"; "dotelm/terminal" ] |> expect 0 "elm.json lists dotelm/terminal now"
        // One that ends by itself.
        File.WriteAllText(
            main,
            "module Main exposing (main)\n\nimport Names\nimport Task exposing (Task)\nimport Terminal\n\n\n"
            + "main : Task String ()\nmain =\n    Terminal.write Names.name\n"
        )
        let manifest = Path.Combine(tank, "plant", "elm.json")
        File.WriteAllText(manifest, Regex.Replace(File.ReadAllText manifest, "\"Plant\"", "\"Plant\", \"Names\""))
        let named (name: string) =
            File.WriteAllText(
                Path.Combine(tank, "plant", "src", "Names.elm"),
                $"module Names exposing (name)\n\n\nname : String\nname =\n    \"{name}\"\n"
            )
        named "north"
        dotelm tank [ "run"; "--project"; "." ] |> expect 0 "north"
        named "south"
        dotelm tank [ "run"; "--project"; "." ] |> expect 0 "south")

/// Ctrl+C, what `kill` and a service manager send, and what a program gets when its terminal is closed.
[<Theory; InlineData("INT", 130); InlineData("TERM", 143); InlineData("HUP", 129)>]
let ``a new control program builds its .NET code, and makes the outputs safe however it is stopped`` (signal, code) =
    if not (OperatingSystem.IsWindows()) then
        inFolder (fun folder ->
            dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 "Made tank"
            let tank = Path.Combine(folder, "tank")
            use running = start tank [ "run"; "--project"; "." ]
            try
                let errors = running.StandardError.ReadToEndAsync()
                let first = running.StandardOutput.ReadLineAsync()
                if not (first.Wait 120_000) then failwith "The tank did not start."
                Assert.True((first.Result = "level 0, temperature 20: inlet on"), $"{first.Result}{errors}")
                use stop = Process.Start("kill", [ "-" + signal; string running.Id ])
                stop.WaitForExit()
                let rest = running.StandardOutput.ReadToEndAsync()
                Assert.True(running.WaitForExit 30_000)
                Assert.EndsWith("inlet off\n", rest.Result)
                Assert.Equal(code, running.ExitCode)
            finally
                if not running.HasExited then running.Kill true)

[<Fact>]
let ``help is short, tells all of one command, and a mistake tells only what it is about`` () =
    inFolder (fun folder ->
        let code, all, _ = dotelm folder [ "--help" ]
        Assert.Equal(0, code)
        Assert.True((all.Split('\n').Length < 15), all)
        let code, one, _ = dotelm folder [ "check"; "--help" ]
        Assert.Equal(0, code)
        Assert.StartsWith("dotelm check --project DIR [--watch]", one)
        Assert.Contains("--fresh", one)
        Assert.DoesNotContain("dotelm new", one)
        for wrong in [ [ "check"; "--porject"; "." ]; [ "effects" ]; [ "chekc" ] ] do
            let code, _, told = dotelm folder wrong
            Assert.Equal(2, code)
            Assert.Contains(
                (if wrong = [ "chekc" ] then "There is no command chekc" else $"dotelm {wrong.Head} "),
                told
            )
            Assert.DoesNotContain("dotelm mutate", told))

[<Fact>]
let ``a project from a template that does not exist is not made, and the answer names the one that does`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "--template"; "control_example"; "tank" ] |> expect 0 "Made tank"
        for wrong in
            [
                [ "new"; "shop"; "--template"; "control" ]
                [ "new"; "shop"; "--template" ]
                [ "new"; "--template"; "shop" ]
                [ "new"; "shop"; "--control" ]
                [ "new"; "--control"; "shop" ]
            ] do
            let code, _, told = dotelm folder wrong
            Assert.Equal(2, code)
            Assert.Contains("--template control_example", told)
            Assert.False(Directory.Exists(Path.Combine(folder, "shop")))
        let _, _, told = dotelm folder [ "new"; "shop"; "--template"; "control" ]
        Assert.Contains("There is no template control.", told))

/// What an agent reads in a new project cannot name or link to files that only this repository has.
[<Theory>]
[<InlineData("", "programs.md web.md")>]
[<InlineData("control_example", "control.md messages.md modbus.md")>]
let ``a new project has the documents that its instructions name, and their links lead somewhere``
    (template: string, own: string)
    =
    inFolder (fun folder ->
        dotelm folder [
            "new"
            "tank"
            if template <> "" then
                "--template"
                template
        ]
        |> expect 0 "Made tank"
        let docs = Path.Combine(folder, "tank", "docs")
        let instructions = File.ReadAllText(Path.Combine(folder, "tank", "AGENTS.md"))
        let guides = Directory.GetFiles docs |> Array.map Path.GetFileName |> Array.sort
        let shared = [| "checks.md"; "codes.md"; "deriving.md"; "grammar.md"; "language.md"; "mutate.md"; "test.md" |]
        Assert.Equal<string>(Array.append shared (own.Split ' ') |> Array.sort, guides)
        for guide in guides do
            Assert.Contains($"docs/{guide}", instructions)
        for named in Regex.Matches(instructions, @"`(docs/[^`]+)`") do
            let path = Path.Combine(folder, "tank", named.Groups[1].Value)
            Assert.True(File.Exists path || Directory.Exists path, named.Groups[1].Value)
        for guide in Array.append guides [| "library/README.md" |] do
            let path = Path.Combine(docs, guide)
            for link in Regex.Matches(File.ReadAllText path, @"\]\((?!http)([^)#]+)") do
                let target = Path.Combine(Path.GetDirectoryName path, link.Groups[1].Value)
                Assert.True(File.Exists target, $"{guide} links to {link.Groups[1].Value}"))

/// The guide shows a whole program. It is taken from the page as it stands, so what people copy works.
[<Fact>]
let ``the program in the guide of a new project is right, and can keep what happened`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "door" ] |> expect 0 "Made door"
        let door = Path.Combine(folder, "door")
        Assert.Contains("docs/programs.md", File.ReadAllText(Path.Combine(door, "AGENTS.md")))
        dotelm door [ "install"; "dotelm/filesystem" ] |> expect 0 ""
        dotelm door [ "install"; "dotelm/simulate" ] |> expect 0 ""
        let guide = File.ReadAllText(Path.Combine(door, "docs", "programs.md"))
        let modules = @"`((?:src|tests)/\w+\.elm)`[^`]*```elm\n(.*?)```"
        for shown in Regex.Matches(guide, modules, RegexOptions.Singleline) do
            File.WriteAllText(Path.Combine(door, shown.Groups[1].Value), shown.Groups[2].Value)
        dotelm door [ "test"; "--project"; "." ] |> expect 0 "5 tests: 5 passed"
        dotelm door [ "format"; "--project"; "."; "--check" ] |> expect 0 ""
        let say (lines: string) =
            use running = start door [ "run"; "--project"; "." ]
            let output = running.StandardOutput.ReadToEndAsync()
            running.StandardInput.Write lines
            running.StandardInput.Close()
            Assert.True(running.WaitForExit 60_000)
            output.Result
        Assert.Equal("3 inside\nno\n2 inside\n", say "enter 3\nleave 5\nleave 1\n")
        Assert.Equal("1 inside\n", say "enter 1\n")
        // The changes that its section about keeping tells.
        let main = Path.Combine(door, "src", "Main.elm")
        let line = "                Terminal.writeLine $\"{Visitors.inside next} inside\"\n"
        let kept = "                Kept.keep line\n" + line
        let keeping =
            File
                .ReadAllText(main)
                .Replace("import Task ", "import Kept\nimport Task ")
                .Replace("(answerLines Visitors.none)", "(Kept.start |> Task.andThen answerLines)")
                .Replace("    needs Terminal\n", "    needs FileSystem, Terminal\n")
                .Replace(line, kept)
        Assert.Contains("Kept.start |> Task.andThen answerLines", guide)
        Assert.Contains(kept, guide)
        File.WriteAllText(main, keeping)
        Assert.Equal("3 inside\nno\n2 inside\n", say "enter 3\nleave 5\nleave 1\n")
        // As it is when the program was stopped while it wrote.
        File.AppendAllText(Path.Combine(door, "data", "visitors"), "enter 10")
        Assert.Equal("3 inside\n", say "enter 1\n"))

/// Asking for rules made an agent use nearly three times as much, for programs that were as right without them.
/// In a control program a mistake costs more.
[<Fact>]
let ``only the instructions of a control program ask for rules`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "dotelm test --project ."
        dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 "dotelm check --project . --watch"
        let said (project: string) name = File.ReadAllText(Path.Combine(folder, project, name))
        Assert.Contains("dotelm test --project .", said "shop" "AGENTS.md")
        for page in [ "AGENTS.md"; "docs/programs.md" ] do
            Assert.DoesNotContain("dotelm check", said "shop" page)
        Assert.DoesNotContain("invariant", said "shop" "docs/programs.md")
        Assert.Contains("dotelm check --project .", said "tank" "AGENTS.md"))

[<Fact>]
let ``a new control program is right as it is made`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 "Made tank"
        let tank = Path.Combine(folder, "tank")
        dotelm tank [ "check"; "--project"; "." ] |> expect 0 "OK: 5 rules proved, 3 tests passed."
        dotelm tank [ "format"; "--project"; "."; "--check" ] |> expect 0 "")

[<Fact>]
let ``a library is built again when its code changes, and its mistakes are told`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 ""
        let tank = Path.Combine(folder, "tank")
        let effects () = dotelm tank [ "effects"; "--project"; "." ]
        effects () |> expect 0 "IPlant"
        let plant = Path.Combine(tank, "plant", "Plant.fs")
        let right = File.ReadAllText plant
        Thread.Sleep 20
        File.WriteAllText(plant, right.Replace("abstract Level:", "abstract Levle:"))
        effects () |> expect 2 "Plant.fs("
        File.WriteAllText(plant, right)
        effects () |> expect 0 "IPlant")

[<Theory>]
[<InlineData("{ \"libraries\": [ \"gone\" ] }", "there is no folder")>]
[<InlineData("{ \"library\": [] }", "\"library\" means nothing here")>]
[<InlineData("{ \"libraries\": \"plant\" }", "it must be like")>]
[<InlineData("{ \"repeatedImports\": \"never\" }", "is \"error\" or \"warn\", not \"never\"")>]
[<InlineData("{ \"repeatedImports\": 1 }", "it must be like")>]
[<InlineData("[]", "it must be like")>]
[<InlineData("{", "dotelm.json: ")>]
let ``a dotelm.json that is not right is told`` (text: string, expected: string) =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 ""
        File.WriteAllText(Path.Combine(folder, "shop", "dotelm.json"), text)
        dotelm folder [ "check"; "--project"; "shop" ] |> expect 2 expected)

/// What a running program says, line by line.
let private lines (from: StreamReader) =
    let said = new Collections.Concurrent.BlockingCollection<string>()
    let read () =
        let mutable line = from.ReadLine()
        while not (isNull line) do
            said.Add line
            line <- from.ReadLine()
        said.CompleteAdding()
    Thread(read, IsBackground = true).Start()
    said

[<Fact>]
let ``a watched control program makes its outputs safe before the next version starts, and errors leave it running``
    ()
    =
    if not (OperatingSystem.IsWindows()) then
        inFolder (fun folder ->
            dotelm folder [ "new"; "tank"; "--template"; "control_example" ] |> expect 0 "Made tank"
            let tank = Path.Combine(folder, "tank")
            let main = Path.Combine(tank, "src", "Main.elm")
            // This is not about time, and 50 ms is too short on a computer that also runs the other tests.
            File.WriteAllText(main, File.ReadAllText(main).Replace("limit = 50", "limit = 20000"))
            Assert.Contains("limit = 20000", File.ReadAllText main)
            use running = start tank [ "run"; "--project"; "."; "--watch" ]
            try
                let output = lines running.StandardOutput
                let errors = lines running.StandardError
                let next (lines: Collections.Concurrent.BlockingCollection<string>) =
                    let mutable line = null
                    if not (lines.TryTake(&line, 120_000)) then failwith "It said nothing more."
                    line
                let rec until (part: string) lines =
                    let line = next lines
                    if line.Contains part then line else until part lines
                Assert.Equal("level 0, temperature 20: inlet on", next output)
                let right = File.ReadAllText main
                File.WriteAllText(main, right.Replace("every = 100", "every = True"))
                until "T001" errors |> ignore
                until "The version before is kept." errors |> ignore
                Assert.False(running.HasExited)
                // Nothing that runs is different, nor the line of anything, so nothing starts again.
                File.WriteAllText(main, right + "\n\n-- A comment.\n")
                Thread.Sleep 1500
                File.WriteAllText(main, right.Replace("every = 100", "every = 90"))
                Assert.Equal("The new version starts.", next errors)
                let said = [ until "inlet off" output; next output ]
                // A first start: the pretend plant is a new one too.
                Assert.Equal("level 0, temperature 20: inlet on", said[1])
                use interrupt = Process.Start("kill", [ "-INT"; string running.Id ])
                interrupt.WaitForExit()
                Assert.EndsWith("inlet off", until "inlet" output)
                Assert.True(running.WaitForExit 30_000)
                Assert.Equal(130, running.ExitCode)
            finally
                if not running.HasExited then running.Kill true)

[<Fact>]
let ``a program whose main takes a record gets its settings from a file and from the environment`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        let main =
            """module Main exposing (Settings, main)

import Task exposing (Task)


type alias Settings =
    { port_ : Int
    , ratio : Float
    , isQuiet : Bool
    , unitName : String
    , limit : Maybe Int
    }


main : Settings -> Task String ()
main settings =
    Task.fail (Debug.toString settings)
"""
        let main = main.Replace("port_", "stopPort")
        let write name (text: string) = File.WriteAllText(Path.Combine(shop, name), text)
        let run () = dotelm shop [ "run"; "--project"; "." ]
        write "src/Main.elm" main
        let code, _, errors = run ()
        Assert.Equal(2, code)
        for part in [ "isQuiet is missing"; "ratio is missing"; "SETTING_STOP_PORT"; "unitName is missing" ] do
            Assert.Contains(part, errors)
        Assert.DoesNotContain("limit is", errors)
        write "settings.json" """{ "stopPort": 502, "ratio": 1, "isQuiet": true, "unitName": "tank" }"""
        let expected = "{ isQuiet = True, limit = Nothing, ratio = 1, stopPort = 502, unitName = \"tank\" }"
        run () |> expect 1 (expected.Replace("\"", "\\\""))
        // The file is read at every start, also of a program that is not made again.
        write
            "settings.json"
            """{ "stopPort": "secret", "ratio": 1, "isQuiet": true, "unitName": "tank", "stopProt": 1 }"""
        let code, _, errors = run ()
        Assert.Equal(2, code)
        Assert.Contains("stopPort in ./settings.json must be a whole number.", errors)
        Assert.Contains("has stopProt, which is not a setting", errors)
        Assert.DoesNotContain("secret", errors)
        write "src/Main.elm" (main.Replace("limit : Maybe Int", "limit : List Int"))
        run () |> expect 1 "Give limit such a type"
        let number = "main : Settings -> Int\nmain settings =\n    settings.stopPort\n"
        write "src/Main.elm" (main.Substring(0, main.IndexOf "main : Settings") + number)
        run () |> expect 1 "Main.main is not something that runs. Give what it returns a type"
        write "src/Main.elm" "module Main exposing (main)\n\n\nmain : Int\nmain =\n    1\n"
        run () |> expect 1 "Main.main is not something that runs. Give it a type that a library can run"
        write "src/Main.elm" "module Main exposing (other)\n\n\nother : Int\nother =\n    1\n"
        run () |> expect 1 "There is no exposed value Main.main.")

/// Many programs save by emptying the file and then writing it.
[<Fact>]
let ``someone who watches does not see a file that is being saved, but does see one that stays empty`` () =
    inFolder (fun folder ->
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        let main = Path.Combine(folder, "src", "Main.elm")
        let files = DotElm.Cli.Project.sourcesReader folder
        let look () = files.Poll ignore |> DotElm.Cli.Host.get |> Option.map (List.map _.Text)
        File.WriteAllText(main, "one")
        Assert.Equal(Some [ "one" ], look ())
        File.WriteAllText(main, "")
        Assert.Equal(None, look ())
        File.WriteAllText(main, "two")
        Assert.Equal(Some [ "two" ], look ())
        File.WriteAllText(main, "")
        let looks = List.init 20 (fun _ -> look ())
        Assert.Equal(None, looks.Head)
        Assert.Equal(Some [ "" ], List.last looks))

/// As a native program does. It used to be a long trace of .NET's, and a core dump.
[<Fact>]
let ``a program that cannot go on says why and where, and ends with 3`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
        let shop = Path.Combine(folder, "shop")
        let code =
            "module Broken exposing (main)\n\nimport Task\nimport Terminal\n\n\n"
            + "down : Int -> Int\ndown number =\n    if number == 0 then\n        Debug.todo \"later\"\n\n"
            + "    else\n        down (number - 1)\n\n\n"
            + "main : Terminal.Command\nmain =\n    Terminal.command\n"
            + "        (Task.succeed 3 |> Task.andThen (\\number -> Task.succeed (down number)))\n"
        File.WriteAllText(Path.Combine(shop, "src", "Broken.elm"), code)
        let code, output, errors = dotelm shop [ "run"; "--project"; "."; "--main"; "Broken.main" ]
        Assert.Equal((3, ""), (code, output))
        let line = Assert.Single(errors.TrimEnd().Split '\n')
        Assert.StartsWith("src/Broken.elm:10:9: F006: expected finished code; found Debug.todo: later.", line)
        Assert.Contains("(in Broken.down", line))

[<Fact>]
let ``a file that cannot be read or written is a message`` () =
    let told (folder: string) arguments (part: string) =
        let code, output, errors = dotelm folder arguments
        Assert.True((code = 2 || code = 1), $"{code}: {output}{errors}")
        Assert.Contains(part, output + errors)
        Assert.DoesNotContain("Unhandled exception", errors)
    if not (OperatingSystem.IsWindows()) then
        inFolder (fun folder ->
            dotelm folder [ "new"; "shop" ] |> expect 0 "Made shop"
            let shop = Path.Combine(folder, "shop")
            let unreadable (name: string) (text: string) =
                File.WriteAllText(Path.Combine(shop, name), text)
                File.SetUnixFileMode(Path.Combine(shop, name), UnixFileMode.None)
            unreadable "release-exceptions.json" "[]"
            let release = [ "build"; "--project"; "."; "--main"; "Main.main"; "--release"; "--out"; "out/Shop.dll" ]
            told shop release "release-exceptions.json"
            unreadable "src/Secret.elm" "module Secret exposing (one)\n\n\none =\n    1\n"
            for arguments in
                [
                    [ "inspect"; "--project"; "."; "check" ]
                    [ "convert"; "--to-comments"; "--project"; "." ]
                    [ "format"; "--project"; "." ]
                    [ "prove"; "--project"; "." ]
                ] do
                told shop arguments "Secret.elm"
            File.Delete(Path.Combine(shop, "src/Secret.elm"))
            unreadable "dotelm.json" "{}"
            told shop [ "check"; "--project"; "." ] "dotelm.json"
            File.Delete(Path.Combine(shop, "dotelm.json"))
            // The file that a build writes to is a file, and not a folder.
            let library = Directory.CreateDirectory(Path.Combine(folder, "plant")).FullName
            File.WriteAllText(Path.Combine(library, "Plant.csproj"), "<Project Sdk=\"Microsoft.NET.Sdk\"/>")
            File.WriteAllText(Path.Combine(library, "obj"), "")
            File.WriteAllText(Path.Combine(shop, "dotelm.json"), "{ \"libraries\": [ \"../plant\" ] }")
            told shop [ "check"; "--project"; "." ] "Plant.csproj could not be built"
            File.Delete(Path.Combine(library, "obj"))
            File.WriteAllText(Path.Combine(library, "global.json"), "{ \"sdk\": { \"version\": \"99.0.100\" } }")
            told shop [ "check"; "--project"; "." ] "building that needs the .NET SDK")

/// Only a library may have .NET code of its own, and each question about it has to say that it is one.
[<Fact>]
let ``a library with .NET code is checked and described as a project of its own`` () =
    let library = Path.Combine(DotElm.Tests.Libraries.root, "packages", "control")
    // With the full stop: a rule that is only tested would be told after a comma.
    dotelm library [ "check"; "--project"; "."; "--alone" ] |> expect 0 "rules proved."
    dotelm library [ "docs"; "Control"; "--project"; "." ] |> expect 0 "Control"
