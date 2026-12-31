/// The checker that stays after `dotelm check`. These start the real tool, as only that leaves one behind.
[<DotElm.Tests.SideBySide>]
module DotElm.Tests.ResidentTests

open System
open System.Diagnostics
open System.IO
open System.Threading
open DotElm.Cli
open Xunit

let private code condition result =
    $"module Shelf exposing (take)\n\n\ntake : Int -> Int\ntake wanted =\n    ensures {condition}\n    {result}\n"

let private right = code "result <= 5" "min wanted 5"

/// Runs the tool until it ends and its output is closed, which a program that it left behind could prevent.
let private tool (arguments: string list) =
    let start = ProcessStartInfo(Environment.ProcessPath, RedirectStandardOutput = true, RedirectStandardError = true)
    for argument in Path.Combine(AppContext.BaseDirectory, "dotelm.dll") :: arguments do
        start.ArgumentList.Add argument
    use running = Process.Start start
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    let isEnded = running.WaitForExit 60000 && output.Wait 5000 && errors.Wait 5000
    if not isEnded then
        running.Kill()
        failwith "The command did not end, or something keeps its output open."
    running.ExitCode, output.Result + errors.Result

let private nameIn (note: string) = note.Substring(0, note.IndexOf ' ')

let private waitUntil what (isSo: unit -> bool) =
    if not (SpinWait.SpinUntil(isSo, TimeSpan.FromSeconds 40.)) then failwith $"Not in 40 seconds: {what}"

/// The checker ends by itself when its project is gone.
let private inProject (work: string -> (string -> unit) -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-resident-"
    let write (text: string) = File.WriteAllText(Path.Combine(folder.FullName, "src", "Shelf.elm"), text)
    try
        folder.CreateSubdirectory "src" |> ignore
        write right
        work folder.FullName write
    finally
        folder.Delete true

/// The name of a checker in this process. Its pipe has that name and the number of the process, so each has its own.
let private nameFor (folder: string) = Path.GetFileName folder

let private leaveOne folder =
    let exit, said = tool [ "check"; "--project"; folder ]
    Assert.True((exit = 0), said)
    Assert.StartsWith("OK: 1 rule proved.", said)
    waitUntil "a checker that stays" (fun () -> File.Exists(Resident.noteOf folder))

[<Fact>]
let ``the next check is answered by the checker that stayed, and as well as by a new one`` () =
    inProject (fun folder write ->
        leaveOne folder
        let alike () =
            // The words are compared without those of the search, which goes on after the command.
            let note = File.ReadAllText(Resident.noteOf folder)
            // The command does the work itself when nobody answers, so the checker is asked here too.
            let answered = Resident.ask folder (nameIn note) false ignore |> Host.get
            let asked = tool [ "check"; "--project"; folder ]
            Assert.Equal(Some(fst asked), answered)
            let alone = tool [ "check"; "--project"; folder; "--alone" ]
            Assert.Equal(note, File.ReadAllText(Resident.noteOf folder))
            let verdict (exit: int, said: string) =
                let isVerdict (line: string) =
                    line.StartsWith "OK" || line.StartsWith "NOT OK" || line.Contains "Shelf.elm:"
                exit, said.Split '\n' |> Array.filter (fun line -> isVerdict line && not (line.Contains "notices if"))
            Assert.Equal<string array>(snd (verdict alone), snd (verdict asked))
            Assert.Equal(fst alone, fst asked)
            fst asked
        write (code "result <= 5" "wanted")
        Assert.Equal(1, alike ())
        write "module Shelf exposing (take)\n\n\ntake =\n    nothing\n"
        Assert.Equal(1, alike ())
        write (code "result <= 5" "min 4 wanted")
        Assert.Equal(0, alike ())
        let more = Path.Combine(folder, "src", "More.elm")
        File.WriteAllText(more, "module More exposing (one)\n\n\none : Int\none =\n    ensures result == 2\n    1\n")
        Assert.Equal(1, alike ())
        File.Delete more
        Assert.Equal(0, alike ()))

[<Fact>]
let ``what the search found is told by the check after it`` () =
    inProject (fun folder _ ->
        leaveOne folder
        // While it still searches, a check only says so.
        let isTold () =
            let _, said = tool [ "check"; "--project"; folder ]
            said.Contains "no rule or test notices if"
            || (Assert.Contains("Now looking for rules that are missing.", said)
                false)
        waitUntil "what the search found" isTold)

[<Fact>]
let ``the checker that stays keeps what it found for a check after its end`` () =
    inProject (fun folder write ->
        leaveOne folder
        // An answer that only the one that stays can have kept.
        write (code "result <= 5" "min 4 wanted")
        let mutable said = ""
        let isTold () =
            said <- tool [ "check"; "--project"; folder ] |> snd
            not (said.Contains "Now looking")
        waitUntil "what the search found" isTold
        let note = Resident.noteOf folder
        let id = Diagnostics.Process.GetProcessById(int ((File.ReadAllText note).Split(' ')[1]))
        File.Delete note
        Assert.True(id.WaitForExit 20000)
        Assert.Equal((0, said), tool [ "check"; "--project"; folder ])
        Assert.False(File.Exists note, "nothing had to be checked again, so nobody stays"))

[<Fact>]
let ``the checker that stays says what keeps files from being a program`` () =
    inProject (fun folder _ ->
        leaveOne folder
        let alike (part: string) =
            let asked = tool [ "check"; "--project"; folder ]
            Assert.Equal(tool [ "check"; "--project"; folder; "--alone" ], asked)
            Assert.Equal(2, fst asked)
            Assert.Contains(part, snd asked)
        let again = Path.Combine(folder, "tests", "Shelf.elm")
        Directory.CreateDirectory(Path.GetDirectoryName again) |> ignore
        File.Copy(Path.Combine(folder, "src", "Shelf.elm"), again)
        alike "Module names must be unique"
        File.Delete again
        File.Delete(Path.Combine(folder, "src", "Shelf.elm"))
        alike "There are no Elm files")

let private isRunning note =
    let access = Pipes.PipeOptions.CurrentUserOnly
    use client = new Pipes.NamedPipeClientStream(".", Resident.pipeOf note, Pipes.PipeDirection.InOut, access)
    try
        client.Connect 200
        true
    with :? TimeoutException ->
        false

[<Fact>]
let ``it ends when its project is gone, and does not bring that back`` () =
    let mutable project, note = "", ""
    inProject (fun folder _ ->
        leaveOne folder
        project <- folder
        note <- File.ReadAllText(Resident.noteOf folder)
        Assert.True(isRunning note))
    waitUntil "its end" (fun () -> not (isRunning note))
    Assert.False(Directory.Exists project)

/// The checker may be about to write down what it found just when the project is deleted.
[<Fact>]
let ``what is kept for a project does not bring it back`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-gone-").FullName
    let origin: KeptProgram.Origin = {
        Project = folder
        Main = "Main.main"
        Root = folder
        Libraries = []
        Assemblies = []
    }
    let program: KeptProgram.Program = { Notices = []; Image = [| 1uy |] }
    let key = Array.zeroCreate<byte> 32
    KeptProgram.keep origin key program |> Host.get
    Assert.Equal(Some program, KeptProgram.find origin key |> Host.get)
    Directory.Delete(folder, true)
    KeptProgram.keep origin key program |> Host.get
    Assert.False(Directory.Exists folder)

[<Fact>]
let ``another takes its place when obj is deleted`` () =
    inProject (fun folder _ ->
        leaveOne folder
        let note = File.ReadAllText(Resident.noteOf folder)
        let first = Process.GetProcessById(int (note.Substring(note.IndexOf ' ')))
        Directory.Delete(Path.Combine(folder, "obj"), true)
        leaveOne folder
        let second = File.ReadAllText(Resident.noteOf folder)
        Assert.NotEqual<string>(note, second)
        Assert.True(first.WaitForExit 30000, "The first one is still there.")
        let answered = Resident.ask folder (nameIn second) false ignore |> Host.get
        Assert.Equal(Some 0, answered)
        Assert.Equal(second, File.ReadAllText(Resident.noteOf folder)))

[<Fact>]
let ``the first answer is given again at once while the checker that stays is only beginning`` () =
    inProject (fun folder write ->
        leaveOne folder
        let stop () =
            let note = Resident.noteOf folder
            let id = Diagnostics.Process.GetProcessById(int ((File.ReadAllText note).Split(' ')[1]))
            File.Delete note
            Assert.True(id.WaitForExit 20000)
        stop ()
        // Only the first answer is left, as when nobody listens yet.
        let kept name = Path.Combine(folder, "obj", "dotelm", name + ".program")
        File.Delete(kept "check")
        let origin: KeptProgram.Origin = {
            Project = folder
            Main = "first-check"
            Root = ""
            Libraries = []
            Assemblies = []
        }
        let key = (File.ReadAllBytes(kept "first-check"))[..31]
        // Other words, to see that nothing is worked out again.
        KeptProgram.keep origin key { Notices = []; Image = Text.Encoding.UTF8.GetBytes "What was kept.\n" }
        |> Host.get
        Assert.Equal((0, "What was kept.\n" + Resident.Searching), tool [ "check"; "--project"; folder ])
        waitUntil "a checker that stays" (fun () -> File.Exists(Resident.noteOf folder))
        // The one that stays begins with that answer too.
        let said = ResizeArray()
        let name = nameIn (File.ReadAllText(Resident.noteOf folder))
        Assert.Equal(Some 0, Resident.ask folder name false said.Add |> Host.get)
        Assert.Equal(Resident.Text "What was kept.\n", said[0])
        stop ()
        write (code "result <= 5" "wanted")
        let exit, said = tool [ "check"; "--project"; folder ]
        Assert.Equal(1, exit)
        Assert.DoesNotContain("What was kept.", said))

/// Two commands right after each other each start one. If the second drove out the first, every next command would find
/// one that is only beginning.
[<Fact>]
let ``one that comes later leaves the first in its place`` () =
    inProject (fun folder _ ->
        leaveOne folder
        let note = File.ReadAllText(Resident.noteOf folder)
        let exit, said = tool [ "check"; "--project"; folder; "--stay" ]
        Assert.Equal((0, ""), (exit, said))
        Assert.Equal(note, File.ReadAllText(Resident.noteOf folder))
        Assert.True(isRunning note))

[<Fact>]
let ``none is left with --alone`` () =
    inProject (fun folder _ ->
        let exit, said = tool [ "check"; "--project"; folder; "--alone" ]
        Assert.True((exit = 0), said)
        Assert.Contains("no rule or test notices if", said)
        Thread.Sleep 3000
        Assert.False(File.Exists(Resident.noteOf folder)))

/// One that stays in this process, whose search goes on until `ends` is set. Its first answer takes this long.
let private withSearch (first: TimeSpan) (work: string -> ManualResetEventSlim -> unit) =
    inProject (fun folder _ ->
        use ends = new ManualResetEventSlim(false)
        let mutable found = None
        let check _ : Resident.Check * (unit -> bool) =
            {
                First =
                    fun () ->
                        Thread.Sleep first
                        [ Resident.Text "All holds." ]
                More =
                    fun go ->
                        while go () && not (ends.Wait 10) do
                            ()
                        if ends.IsSet then found <- Some [ Resident.Text "Nothing is missing."; Resident.Code 0 ]
                        found
                Found = fun () -> found
            },
            (fun () -> true)
        Directory.CreateDirectory(Path.GetDirectoryName(Resident.noteOf folder)) |> ignore
        let staying =
            Tasks.Task.Run(fun () -> Resident.stay folder (nameFor folder) (fun _ -> true) check |> Host.run |> ignore)
        waitUntil "one that stays" (fun () -> File.Exists(Resident.noteOf folder))
        try
            work folder ends
        finally
            ends.Set()
            File.Delete(Resident.noteOf folder)
            Assert.True(staying.Wait 30000))

let private askedNow folder =
    let said = ResizeArray()
    let code = Resident.ask folder (nameFor folder) false said.Add |> Host.get
    code, List.ofSeq said

/// With a slow first answer the question comes before there is a search.
[<Theory>]
[<InlineData(0.)>]
[<InlineData(1.)>]
let ``whoever asks while a search goes on hears at once what is known`` (first: float) =
    withSearch (TimeSpan.FromSeconds first) (fun folder ends ->
        // The first question is its own, at the start.
        for _ in 1..2 do
            let asking = Tasks.Task.Run(fun () -> askedNow folder)
            let isAnswered = asking.Wait 15000
            ends.IsSet |> Assert.False
            Assert.True(isAnswered, "It waited for the end of the search.")
            let code, said = asking.Result
            Assert.Equal((Some 0, [ Resident.Text "All holds."; Resident.Later ]), (code, said))
        ends.Set()
        let expected = [ Resident.Text "All holds."; Resident.Text "Nothing is missing."; Resident.Code 0 ]
        waitUntil "the completed search's exact answer" (fun () -> snd (askedNow folder) = expected))

[<Fact>]
let ``a repeated check does not spend a second waiting for optional diagnostics`` () =
    withSearch TimeSpan.Zero (fun folder _ ->
        Assert.Equal((Some 0, [ Resident.Text "All holds."; Resident.Later ]), askedNow folder)
        let elapsed = Stopwatch.StartNew()
        Assert.Equal((Some 0, [ Resident.Text "All holds."; Resident.Later ]), askedNow folder)
        Assert.True(elapsed.ElapsedMilliseconds < 800L, $"The repeated check took {elapsed.ElapsedMilliseconds} ms."))

[<Fact>]
let ``every text arrives as it was said`` () =
    let strange = "a\\n \\ \\\\t\ttab\r\nnext\n\n\"quoted\" \u2028 \u0085 \u000b é 漢 \U0001F600 \u0000 end\\"
    inProject (fun folder _ ->
        let said = [ Resident.Aside strange; Resident.Text ""; Resident.Text strange; Resident.Code 1 ]
        let check _ : Resident.Check * (unit -> bool) =
            { First = (fun () -> said); More = (fun _ -> None); Found = fun () -> None }, (fun () -> true)
        Directory.CreateDirectory(Path.GetDirectoryName(Resident.noteOf folder)) |> ignore
        let staying =
            Tasks.Task.Run(fun () -> Resident.stay folder (nameFor folder) (fun _ -> true) check |> Host.run |> ignore)
        waitUntil "one that stays" (fun () -> File.Exists(Resident.noteOf folder))
        let answer = askedNow folder
        File.Delete(Resident.noteOf folder)
        Assert.Equal((Some 1, said), answer)
        Assert.True(staying.Wait 30000))

/// The searches are in a step that nothing can cut short, and the files are others by now. The first answer comes when
/// `begins` is set.
let private withSlowSearches (work: string -> ManualResetEventSlim -> unit) =
    inProject (fun folder _ ->
        use begins = new ManualResetEventSlim(false)
        use ends = new ManualResetEventSlim(false)
        let check _ : Resident.Check * (unit -> bool) =
            {
                First =
                    fun () ->
                        begins.Wait()
                        [ Resident.Text "All holds." ]
                More =
                    fun _ ->
                        ends.Wait()
                        None
                Found = fun () -> None
            },
            (fun () -> false)
        Directory.CreateDirectory(Path.GetDirectoryName(Resident.noteOf folder)) |> ignore
        let staying =
            Tasks.Task.Run(fun () -> Resident.stay folder (nameFor folder) (fun _ -> true) check |> Host.run |> ignore)
        try
            waitUntil "one that stays" (fun () -> File.Exists(Resident.noteOf folder))
            work folder begins
        finally
            begins.Set()
            ends.Set()
            File.Delete(Resident.noteOf folder)
        Assert.True(staying.Wait 30000, "It is still there."))

let private asking folder = Tasks.Task.Run(fun () -> Resident.ask folder (nameFor folder) false ignore |> Host.get)

let private answeredSoon (asked: Tasks.Task<int option>) =
    Assert.True(asked.Wait 20000, "The question still waits for the search.")
    Assert.Equal(Some 0, asked.Result)

[<Fact>]
let ``a new question does not wait until a search that was stopped has ended`` () =
    withSlowSearches (fun folder begins ->
        begins.Set()
        for _ in 1..2 do
            answeredSoon (asking folder))

/// Whoever is served last did not have to ask last. With several that wait, no search goes on while there is another.
[<Fact>]
let ``of several questions that wait, none has to wait for the search of another`` () =
    withSlowSearches (fun folder begins ->
        let asked = [ for _ in 1..4 -> asking folder ]
        Thread.Sleep 1000
        begins.Set()
        List.iter answeredSoon asked)
