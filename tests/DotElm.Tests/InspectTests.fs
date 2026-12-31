/// The MCP server and the inspect operations behind it, in a process of their own.
module DotElm.Tests.InspectTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open DotElm.Cli
open DotElm.Cli.Sources
open Xunit

let private mainSource =
    """module Main exposing (..)

import List

double : Int -> Int
double x = x * 2

total : List Int -> Int
total xs = List.sum (List.map double xs)

hidden : Int
hidden = 40
"""

let private property (name: string) (element: JsonElement) = element.GetProperty name
let private at (index: int) (element: JsonElement) = element[index]
let private text (element: JsonElement) = element.GetString()
let private boolean (element: JsonElement) = element.GetBoolean()
let private whole (element: JsonElement) = element.GetInt32()

type private McpSession(files: (string * string) list) =
    let folder = Directory.CreateTempSubdirectory("dotelm mcp #").FullName
    do
        File.WriteAllText(Path.Combine(folder, "elm.json"), "{}")
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        Directory.CreateDirectory(Path.Combine(folder, "checks")) |> ignore
        for file, text' in files do
            let path = Path.Combine(folder, "src", file)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text')
    let start =
        ProcessStartInfo(
            Environment.ProcessPath,
            RedirectStandardOutput = true,
            RedirectStandardInput = true,
            RedirectStandardError = true
        )
    do
        if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
            start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "dotelm.dll"))
        else
            start.FileName <- Path.Combine(AppContext.BaseDirectory, "dotelm")
        start.ArgumentList.Add "mcp"
        start.ArgumentList.Add "--project"
        start.ArgumentList.Add folder
    let server = Process.Start start
    let input = server.StandardInput
    let output = server.StandardOutput
    let problems = server.StandardError.ReadToEndAsync()
    member _.Folder = folder
    member _.Write(file: string, text': string) = File.WriteAllText(Path.Combine(folder, file), text')
    member _.Ask(id: int, method: string, parameters: string) : JsonElement =
        let message = JsonObject()
        message["jsonrpc"] <- "2.0"
        message["id"] <- id
        message["method"] <- method
        if parameters <> "" then message["params"] <- JsonNode.Parse parameters
        input.WriteLine(message.ToJsonString())
        input.Flush()
        JsonDocument.Parse(output.ReadLine()).RootElement.Clone()
    member _.Line(text': string) : JsonElement =
        input.WriteLine text'
        input.Flush()
        JsonDocument.Parse(output.ReadLine()).RootElement.Clone()
    member _.Notify(method: string) =
        let message = JsonObject()
        message["jsonrpc"] <- "2.0"
        message["method"] <- method
        input.WriteLine(message.ToJsonString())
        input.Flush()
    interface IDisposable with
        member _.Dispose() =
            if not server.HasExited then server.Kill()
            server.Dispose()
            Directory.Delete(folder, true)

let private library: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private contentOf (reply: JsonElement) = reply |> property "result" |> property "content"
let private textOf (reply: JsonElement) = at 0 (contentOf reply) |> property "text" |> text
let private parsed (reply: JsonElement) = JsonDocument.Parse(textOf reply).RootElement.Clone()
let private isError (reply: JsonElement) = reply |> property "result" |> property "isError" |> boolean

let private ready (files: (string * string) list) =
    let session = new McpSession(files)
    session.Ask(1, "initialize", """{"protocolVersion":"2024-11-05","capabilities":{}}""") |> ignore
    session.Notify "notifications/initialized"
    session

[<Fact>]
let ``initialize ping and tools list work`` () =
    use session = new McpSession([ "Main.elm", mainSource ])
    let initialize = session.Ask(1, "initialize", """{"protocolVersion":"2025-03-26","capabilities":{}}""")
    Assert.Equal("2025-03-26", initialize |> property "result" |> property "protocolVersion" |> text)
    let ping = session.Ask(2, "ping", "")
    Assert.Equal(JsonValueKind.Object, (property "result" ping).ValueKind)
    let tools = session.Ask(3, "tools/list", "") |> property "result" |> property "tools"
    Assert.Equal<string list>(
        [ "look"; "uses"; "run"; "check"; "prove"; "test"; "mutate"; "format" ],
        [ for item in tools.EnumerateArray() -> item |> property "name" |> text ]
    )

[<Fact>]
let ``the test tool runs the project's Elm tests as they are now`` () =
    let spec wanted =
        "module Spec exposing (suite)\nimport Expect\nimport Main\nimport Test exposing (Test, test)\n\nsuite : Test\n"
        + $"suite = test \"doubles\" (\\_ -> Expect.equal {wanted} (Main.double 2))\n"
    use session = ready [ "Main.elm", mainSource; "../tests/Spec.elm", spec 5 ]
    let answer number arguments =
        parsed (session.Ask(number, "tools/call", $"""{{"name":"test","arguments":{arguments}}}"""))
    let failed = answer 2 "{}"
    Assert.False(failed |> property "passed" |> boolean)
    Assert.Contains("V002: failed: Spec.suite/doubles", failed |> property "report" |> text)
    session.Write("tests/Spec.elm", spec 4)
    let passed = answer 3 """{"test":"Spec.suite/doubles"}"""
    Assert.True(passed |> property "passed" |> boolean)
    Assert.Contains("1 test: 1 passed", passed |> property "report" |> text)

[<Fact>]
let ``look shows what a library offers`` () =
    use session = ready [ "Main.elm", mainSource ]
    let look = parsed (session.Ask(2, "tools/call", """{"name":"look","arguments":{}}"""))
    let libraries = [ for item in (property "libraries" look).EnumerateArray() -> text item ]
    Assert.Contains("Dict", libraries)
    Assert.DoesNotContain("Main", libraries)
    let dict = parsed (session.Ask(3, "tools/call", """{"name":"look","arguments":{"module":"Dict"}}"""))
    let items = [ for item in (property "items" dict).EnumerateArray() -> item ]
    let get = items |> List.find (fun item -> (item |> property "name" |> text) = "get")
    Assert.Contains("Dict.Dict comparable", get |> property "type" |> text)
    Assert.Contains("Get the value associated with a key", get |> property "doc" |> text)
    // Only what a program may use.
    Assert.DoesNotContain("balance", [ for item in items -> item |> property "name" |> text ])

[<Fact>]
let ``look uses check and prove answer about the project`` () =
    use session = ready [ "Main.elm", mainSource ]
    let look = parsed (session.Ask(2, "tools/call", """{"name":"look","arguments":{}}"""))
    Assert.Equal("Main", look |> property "modules" |> at 0 |> property "name" |> text)
    let module' = parsed (session.Ask(3, "tools/call", """{"name":"look","arguments":{"module":"Main"}}"""))
    let names = [ for item in (property "items" module').EnumerateArray() -> item |> property "name" |> text ]
    Assert.Equal<string list>([ "double"; "total"; "hidden" ], names)
    let uses = parsed (session.Ask(4, "tools/call", """{"name":"uses","arguments":{"module":"Main","name":"total"}}"""))
    Assert.Equal("Main.total", uses |> property "name" |> text)
    Assert.Equal("List Int -> Int", uses |> property "type" |> text)
    let check = parsed (session.Ask(5, "tools/call", """{"name":"check","arguments":{}}"""))
    Assert.Equal(0, (property "diagnostics" check).GetArrayLength())
    session.Write(
        "checks/Rules.elm",
        "module Rules exposing (always)\n\nimport Main\n\nalways : Bool\nalways = Main.double (Main.double 1) == Main.double 2\n"
    )
    let prove = parsed (session.Ask(6, "tools/call", """{"name":"prove","arguments":{}}"""))
    Assert.Equal("proved", prove |> property "answers" |> at 0 |> property "verdict" |> text)
    let given = parsed (session.Ask(7, "tools/call", """{"name":"prove","arguments":{"rule":"Main.double 3 == 6"}}"""))
    Assert.Equal("proved", given |> property "verdict" |> text)
    let why = parsed (session.Ask(8, "tools/call", """{"name":"prove","arguments":{"why":"Rules.always"}}"""))
    Assert.Equal("proved", why |> property "answers" |> at 0 |> property "verdict" |> text)
    let condition = why |> property "why" |> at 0
    Assert.Equal("always", condition |> property "about" |> text)
    Assert.Equal("proved", condition |> property "tried" |> at 0 |> property "outcome" |> text)

/// What the server says to these messages, and how often it has checked the program by then.
let private served (source: string) (messages: string list) =
    let folder = Directory.CreateTempSubdirectory("dotelm-inspect-").FullName
    try
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder, "src", "Main.elm"), source)
        let state =
            Inspect.start folder library [ typeof<DotElm.Core.Order>.Assembly ] (TestSurroundings.current ())
            |> Result.defaultWith (Diagnostics.text >> failwith)
        use runner = new Evaluate.Runner(5, 268435456L, TestSurroundings.current ())
        let session = Inspect.Session(state, runner)
        use input = new MemoryStream(Text.Encoding.UTF8.GetBytes(String.concat "\n" messages))
        use output = new MemoryStream()
        Mcp.run input output session |> ignore
        let replies = Text.Encoding.UTF8.GetString(output.ToArray()).Trim().Split '\n'
        [ for reply in replies -> JsonDocument.Parse(reply).RootElement.Clone() ], session.Checked
    finally
        Directory.Delete(folder, true)

[<Fact>]
let ``the program is checked once the tools are listed, before the first question`` () =
    let greeting = """{"jsonrpc":"2.0","id":1,"method":"initialize"}"""
    let tools = """{"jsonrpc":"2.0","id":2,"method":"tools/list"}"""
    let question =
        """{"jsonrpc":"2.0","id":3,"method":"tools/call","params":"""
        + """{"name":"uses","arguments":{"module":"Main","name":"double"}}}"""
    let ids replies = replies |> List.map (fun reply -> (property "id" reply).GetInt32())
    Assert.Equal(0L, served mainSource [ greeting ] |> snd)
    let replies, checks = served mainSource [ greeting; tools ]
    Assert.Equal<int list>([ 1; 2 ], ids replies)
    Assert.Equal(1L, checks)
    let replies, checks = served mainSource [ greeting; tools; question ]
    Assert.Equal<int list>([ 1; 2; 3 ], ids replies)
    Assert.False(isError replies[2])
    Assert.Equal(1L, checks)
    // Code with errors is not the business of the list of tools.
    let replies, _ = served "module Main exposing (..)\nbad = 1 +\n" [ greeting; tools ]
    Assert.Equal<int list>([ 1; 2 ], ids replies)

[<Fact>]
let ``a question costs nothing again while no file has changed`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-inspect-").FullName
    let write (text': string) = File.WriteAllText(Path.Combine(folder, "src", "Main.elm"), text')
    try
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        write mainSource
        let state =
            Inspect.start folder library [ typeof<DotElm.Core.Order>.Assembly ] (TestSurroundings.current ())
            |> Result.defaultWith (Diagnostics.text >> failwith)
        use runner = new Evaluate.Runner(5, 268435456L, TestSurroundings.current ())
        let session = Inspect.Session(state, runner)
        let ask () =
            match session.Ask("uses", JsonNode.Parse """{"module":"Main","name":"double"}""") with
            | Inspect.Outcome.Good answer -> answer["usedBy"].["count"].GetValue<int>()
            | Inspect.Outcome.Bad problem -> failwith problem
        Assert.Equal(1, ask ())
        Assert.Equal(1, ask ())
        Assert.Equal(1L, session.Checked)
        write (mainSource + "\nmore : Int\nmore = double 4\n")
        Assert.Equal(2, ask ())
        Assert.Equal(2L, session.Checked)
    finally
        Directory.Delete(folder, true)

let private tank =
    """module Tank exposing (..)

import Task
import Time

step : Int -> Int
step level =
    ensures result >= 0
    capped level

capped : Int -> Int
capped level =
    max 0 (min 100 level)

shown : Int -> String
shown level =
    String.fromInt (step level)

later : (Time.Posix -> msg) -> Cmd msg
later message =
    Task.perform message Time.now

ticks : (Time.Posix -> msg) -> Sub msg
ticks message =
    Time.every 1000 message

forgotten : Int -> Int
forgotten level =
    level + 1
"""

[<Fact>]
let ``uses tells what a function rests on, who rests on it, what guards it and what it can do`` () =
    let spec =
        "module Spec exposing (suite)\nimport Expect\nimport Tank\nimport Test exposing (test)\n"
        + "suite = test \"shown\" (\\_ -> Expect.equal \"5\" (Tank.shown 5))\n"
    use session = ready [ "Tank.elm", tank; "../tests/Spec.elm", spec ]
    let mutable asked = 1
    let ask arguments =
        asked <- asked + 1
        parsed (session.Ask(asked, "tools/call", $"""{{"name":"uses","arguments":{arguments}}}"""))
    let about name = ask $"""{{"module":"Tank","name":"{name}"}}"""
    let items list answer = [ for item in (answer |> property list |> property "items").EnumerateArray() -> item ]
    let texts list answer = items list answer |> List.map text
    let names list answer = items list answer |> List.map (property "name" >> text)
    let capped = about "capped"
    Assert.Equal<string list>([ "Tank.step" ], names "usedBy" capped)
    // What a change has to keep to.
    let conditions = about "step" |> property "conditions"
    Assert.Equal<string list>([ "ensures result >= 0" ], [ for item in conditions.EnumerateArray() -> text item ])
    let module' = parsed (session.Ask(90, "tools/call", """{"name":"look","arguments":{"module":"Tank"}}"""))
    let listed = [ for item in (property "items" module').EnumerateArray() -> item |> property "name" |> text ]
    Assert.Equal<string list>([ "step"; "capped"; "shown"; "later"; "ticks"; "forgotten" ], listed)
    Assert.Equal<string list>([ "Tank.shown"; "Tank.step" ], texts "affects" capped)
    Assert.Equal<string list>([ "Tank.step/ensures1" ], texts "rules" capped)
    Assert.Equal<string list>([ "Spec.suite" ], texts "tests" capped)
    Assert.Empty(items "effects" capped)
    Assert.Contains("Basics.max", names "uses" capped)
    // The rule is about `step`, which `shown` uses, and says nothing about `shown`.
    Assert.Empty(texts "rules" (about "shown"))
    Assert.NotEmpty(items "effects" (about "later"))
    Assert.NotEmpty(items "effects" (about "ticks"))
    let way = ask """{"module":"Tank","name":"shown","to":"Tank.capped"}""" |> property "way"
    Assert.Equal<string list>(
        [ "Tank.shown"; "Tank.step"; "Tank.capped" ],
        [ for item in way.EnumerateArray() -> text item ]
    )
    let back = ask """{"module":"Tank","name":"capped","to":"Tank.shown"}""" |> property "way"
    Assert.Equal(JsonValueKind.Null, back.ValueKind)
    Assert.Equal<string list>([ "Tank.forgotten"; "Tank.later"; "Tank.ticks" ], texts "unguarded" (ask "{}"))
    // The answer is about the files as they are now, or says why there is none.
    session.Write("src/Tank.elm", tank.Replace("level + 1", "capped level"))
    Assert.Equal<string list>([ "Tank.forgotten"; "Tank.step" ], names "usedBy" (about "capped"))
    session.Write("src/Tank.elm", tank.Replace("level + 1", "level + \"1\""))
    Assert.Contains("while the code has errors", about "capped" |> property "incomplete" |> text)

[<Fact>]
let ``check answers about types, rules and tests together, as the files are now`` () =
    let rule = "module Rules exposing (doubles)\n\nimport Main\n\ndoubles : Int -> Bool\n"
    let spec =
        "module Spec exposing (suite)\nimport Expect\nimport Main\nimport Test exposing (Test, test)\n\nsuite : Test\n"
    use session =
        ready [
            "Main.elm", mainSource
            "../checks/Rules.elm", rule + "doubles n = n < 0 || n > 1000 || Main.double n == n + n\n"
            "../tests/Spec.elm", spec + "suite = test \"doubles\" (\\_ -> Expect.equal 4 (Main.double 2))\n"
        ]
    let check number = parsed (session.Ask(number, "tools/call", """{"name":"check","arguments":{}}"""))
    let good = check 2
    Assert.True(good |> property "passed" |> boolean, good.GetRawText())
    Assert.Contains("OK: 1 rule proved, 1 test passed.", good |> property "report" |> text)
    session.Write("checks/Rules.elm", rule + "doubles n = n < 0 || n > 1000 || Main.double n == n + 1\n")
    let bad = check 3
    Assert.False(bad |> property "passed" |> boolean)
    Assert.Contains("this rule is broken", bad |> property "report" |> text)

[<Fact>]
let ``commented conditions are visible notices rather than silent checks`` () =
    use session =
        ready [
            "Main.elm",
            "module Main exposing (identity)\nidentity : a -> a\nidentity number =\n--@     ensures False\n    number"
        ]
    let reply = parsed (session.Ask(2, "tools/call", """{"name":"check","arguments":{}}"""))
    let notices = property "notices" reply
    Assert.Equal(1, notices.GetArrayLength())
    Assert.Contains("convert --from-comments", notices[0].GetString())
    Assert.Equal(0, (property "diagnostics" reply).GetArrayLength())

[<Fact>]
let ``format formats text or the project's files`` () =
    use session = ready [ "Main.elm", "module Main exposing (x)\n\nx=1\n" ]
    let formatTextCall = """{"name":"format","arguments":{"text":"module A exposing (a)\n\na=1\n"}}"""
    let formattedText = parsed (session.Ask(2, "tools/call", formatTextCall))
    Assert.Equal("module A exposing (a)\n\n\na =\n    1\n", formattedText |> property "text" |> text)
    let fileResult =
        parsed (session.Ask(3, "tools/call", """{"name":"format","arguments":{"files":["src/Main.elm"]}}"""))
    let changed = [ for item in (property "changed" fileResult).EnumerateArray() -> text item ]
    Assert.Equal<string list>([ "src/Main.elm" ], changed)

[<Fact>]
let ``format refuses a file outside the project and changes none`` () =
    use session = ready [ "Main.elm", "module Main exposing (x)\n\nx=1\n" ]
    let outside = Directory.CreateTempSubdirectory "dotelm-outside-"
    let outsideFile = Path.Combine(outside.FullName, "Other.elm")
    let unformatted = "module Other exposing (y)\n\ny=1\n"
    File.WriteAllText(outsideFile, unformatted)
    try
        let answer =
            session.Ask(
                2,
                "tools/call",
                $$$"""{"name":"format","arguments":{"files":["src/Main.elm","{{{outsideFile}}}"]}}"""
            )
        Assert.Contains("outside the project", answer.ToString())
        Assert.Equal(unformatted, File.ReadAllText outsideFile)
        let formatted =
            parsed (session.Ask(3, "tools/call", """{"name":"format","arguments":{"files":["src/Main.elm"]}}"""))
        Assert.Equal(1, (property "changed" formatted).GetArrayLength())
    finally
        Directory.Delete(outside.FullName, true)

[<Fact>]
let ``look lists the rules of a module beside its declarations`` () =
    use session =
        ready [
            "Counter.elm",
            "module Counter exposing (Counter, make)\ntype Counter =\n    \
             invariant (Counter number) -> number >= 0\n    | Counter Int\nmake : Int -> Counter\n\
             make number = Counter number"
        ]
    let look = parsed (session.Ask(2, "tools/call", """{"name":"look","arguments":{"module":"Counter"}}"""))
    let items = property "items" look
    let valid = items.EnumerateArray() |> Seq.find (fun item -> item |> property "name" |> text = "Counter.invariant1")
    Assert.Equal("Counter", valid |> property "rule" |> text)
    Assert.Contains("Counter -> Bool", valid |> property "type" |> text)

[<Fact>]
let ``prove with value mediated recursion answers unknown and the server goes on`` () =
    use session = ready [ "Main.elm", mainSource ]
    session.Write(
        "checks/Loop.elm",
        "module Loop exposing (p)\ntype Again = Again (Again -> Int)\ncall again = case again of\n    Again go -> go again\np : Int -> Bool\np n = n /= 5 || call (Again call) == n\n"
    )
    let prove = parsed (session.Ask(2, "tools/call", """{"name":"prove","arguments":{}}"""))
    Assert.Equal("unknown", prove |> property "answers" |> at 0 |> property "verdict" |> text)
    let look = parsed (session.Ask(3, "tools/call", """{"name":"look","arguments":{"module":"Main"}}"""))
    Assert.Equal("Main", look |> property "module" |> text)

[<Fact>]
let ``run evaluates values functions and several at once`` () =
    use session = ready [ "Main.elm", mainSource ]
    let ran =
        parsed (
            session.Ask(
                2,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["hidden + 2","total [1,2,3]","double","[double, double]"]}}"""
            )
        )
    let results = property "results" ran
    let values = [ for item in results.EnumerateArray() -> item |> property "value" |> text ]
    Assert.Equal<string list>([ "42"; "12"; "<function>"; "[<function>,<function>]" ], values)
    let types = [ for item in results.EnumerateArray() -> item |> property "type" |> text ]
    Assert.Equal<string list>([ "Int"; "Int"; "Int -> Int"; "List (Int -> Int)" ], types)

[<Fact>]
let ``a wrong expression gives its own position and never a synthetic name`` () =
    use session = ready [ "Main.elm", mainSource ]
    let ran =
        parsed (
            session.Ask(2, "tools/call", """{"name":"run","arguments":{"module":"Main","expressions":["1 + \"a\""]}}""")
        )
    let error = ran |> property "results" |> at 0 |> property "errors" |> at 0
    Assert.Equal(4, error |> property "column" |> whole)
    Assert.Equal("1 + \"a\"", error |> property "source" |> text)
    let answer =
        textOf (
            session.Ask(3, "tools/call", """{"name":"run","arguments":{"module":"Main","expressions":["1 + \"a\""]}}""")
        )
    Assert.DoesNotContain("dotelmEval", answer)

[<Fact>]
let ``dangers end with a clear answer and the server goes on`` () =
    use session = ready [ "Main.elm", mainSource ]
    let deep =
        parsed (
            session.Ask(
                2,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["let f n = if n <= 0 then 0 else 1 + f (n - 1) in f 1000000"]}}"""
            )
        )
    let fault = deep |> property "results" |> at 0 |> property "errors" |> at 0
    Assert.Equal("F007", fault |> property "code" |> text)
    Assert.Equal(1, fault |> property "line" |> whole)
    Assert.DoesNotContain("dotelmEval", fault.GetRawText())
    let loop =
        parsed (
            session.Ask(
                3,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["let loop n = loop (n + 1) in loop 0"]}}"""
            )
        )
    Assert.Contains("ran out of time", loop |> property "results" |> at 0 |> property "error" |> text)
    let huge =
        parsed (
            session.Ask(
                4,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["List.range 1 20000"]}}"""
            )
        )
    Assert.True(huge |> property "results" |> at 0 |> property "truncated" |> boolean)
    Assert.True((huge |> property "results" |> at 0 |> property "bytes" |> whole) > 16000)
    let memory =
        parsed (
            session.Ask(
                5,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["List.range 1 20000000"]}}"""
            )
        )
    Assert.Contains("memory limit", memory |> property "results" |> at 0 |> property "error" |> text)
    let after =
        parsed (
            session.Ask(6, "tools/call", """{"name":"run","arguments":{"module":"Main","expressions":["hidden"]}}""")
        )
    Assert.Equal("40", after |> property "results" |> at 0 |> property "value" |> text)

[<Fact>]
let ``a module outside the project is refused`` () =
    use session = ready [ "Main.elm", mainSource ]
    let ran = session.Ask(2, "tools/call", """{"name":"run","arguments":{"module":"Elsewhere","expressions":["1"]}}""")
    Assert.True(isError ran)
    Assert.Contains("no module 'Elsewhere'", textOf ran)

[<Fact>]
let ``text that is not one expression says so`` () =
    use session = ready [ "Main.elm", mainSource ]
    let ran =
        parsed (
            session.Ask(
                2,
                "tools/call",
                """{"name":"run","arguments":{"module":"Main","expressions":["","1\n\nother : Int\nother = 2"]}}"""
            )
        )
    for item in (property "results" ran).EnumerateArray() do
        Assert.Contains("not one expression", item |> property "error" |> text)

[<Fact>]
let ``a line that is not a message is answered and the server goes on`` () =
    use session = ready [ "Main.elm", mainSource ]
    for line in [ "{bad json"; "[]" ] do
        let answer = session.Line line
        Assert.Equal(JsonValueKind.Null, (property "id" answer).ValueKind)
        Assert.Equal(-32700, answer |> property "error" |> property "code" |> whole)
    Assert.Equal(JsonValueKind.Object, (session.Ask(2, "ping", "") |> property "result").ValueKind)
