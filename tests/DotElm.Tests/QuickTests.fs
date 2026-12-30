/// The small program that `dotelm` starts, which asks the checker that stayed and leaves the rest to the tool.
module DotElm.Tests.QuickTests

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private built =
#if DEBUG
    Path.Combine(root, "src/DotElm.Cli.Client/bin/Debug/net10.0/linux-x64")
#else
    Path.Combine(root, "src/DotElm.Cli.Client/bin/Release/net10.0/linux-x64")
#endif

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-quick-"
    try
        work folder.FullName
    finally
        folder.Delete true

/// A link to the program in this folder, as there is one on the PATH.
let private linked folder place =
    File.CreateSymbolicLink(Path.Combine(place, "dotelm"), Path.Combine(folder, "dotelm-aot-client")).FullName

/// Puts it into a folder that has no tool.
let private alone folder =
    for file in Directory.GetFiles(built, "dotelm-aot-client*") do
        File.Copy(file, Path.Combine(folder, Path.GetFileName file))
    linked folder folder

let private besideTool = linked AppContext.BaseDirectory

let private run (program: string) (settings: (string * string) list) (arguments: string list) =
    let start = ProcessStartInfo(program, arguments, RedirectStandardOutput = true, RedirectStandardError = true)
    for name, value in settings do
        start.Environment[name] <- value
    use running = Process.Start start
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    if not (running.WaitForExit 60000) then
        running.Kill()
        failwith "The command did not end."
    running.ExitCode, output.Result, errors.Result

let private write project (text: string) =
    Directory.CreateDirectory(Path.Combine(project, "src")) |> ignore
    File.WriteAllText(Path.Combine(project, "src", "Shelf.elm"), text)

let private waitUntil what (isSo: unit -> bool) =
    if not (Threading.SpinWait.SpinUntil(isSo, TimeSpan.FromSeconds 40.)) then failwith $"Not in 40 seconds: {what}"

/// There is no tool in the folder, so only the checker can have answered.
[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``the checker that stayed answers, unless it is one for another tool`` (isFor: bool) =
    inFolder (fun folder ->
        let program = alone folder
        write folder "module Shelf exposing (one)\n\n\none =\n    1\n"
        Directory.CreateDirectory(Path.GetDirectoryName(Resident.noteOf folder)) |> ignore
        let mutable asked = ""
        let said = [
            Resident.Aside "A notice.\n"
            Resident.Text "src/Shelf.elm: a tab\t, a \\ and é.\nNOT OK\n"
            Resident.Code 1
        ]
        let check _ : Resident.Check * (unit -> bool) =
            { First = (fun () -> said); More = (fun _ -> None); Found = fun () -> None }, (fun () -> true)
        let isMine tool =
            asked <- tool
            isFor
        let staying = Task.Run(fun () -> Resident.stay folder "quick" isMine check |> Host.run |> ignore)
        waitUntil "one that stays" (fun () -> File.Exists(Resident.noteOf folder))
        let answer = run program [] [ "check"; "--project"; folder ]
        Assert.Equal(folder, asked)
        if isFor then
            Assert.Equal((1, "src/Shelf.elm: a tab\t, a \\ and é.\nNOT OK\n", "A notice.\n"), answer)
        else
            let code, output, errors = answer
            Assert.Equal((2, ""), (code, output))
            Assert.Contains("dotelm is not complete", errors)
        File.Delete(Resident.noteOf folder)
        Assert.True(staying.Wait 30000))

[<Fact>]
let ``it says the same as the tool, also after the settings of the project changed`` () =
    inFolder (fun project ->
        let program = besideTool project
        let check () = run program [] [ "check"; "--project"; project ]
        write project "module Shelf exposing (one)\n\n\none : Int\none =\n    ensures result == 1\n    1\n"
        let code, output, errors = check ()
        Assert.Equal((0, ""), (code, errors))
        Assert.StartsWith("OK: 1 rule proved.", output)
        let note () = File.ReadAllText(Resident.noteOf project)
        waitUntil "a checker that stays" (fun () -> File.Exists(Resident.noteOf project))
        let first = note ()
        write project "module Shelf exposing (one)\n\n\none : Int\none =\n    ensures result == 1\n    2\n"
        let code, output, _ = check ()
        Assert.Equal(1, code)
        Assert.Contains("src/Shelf.elm:6", output)
        Assert.Equal(first, note ())
        // The old checker knows nothing of this, so a new one has to take its place.
        File.WriteAllText(Path.Combine(project, "dotelm.json"), """{ "repeatedImports": "warn" }""")
        Assert.Equal(1, check () |> (fun (code, _, _) -> code))
        write project "module Shelf exposing (one)\n\n\none : Int\none =\n    ensures result == 1\n    1\n"
        Assert.Equal(0, check () |> (fun (code, _, _) -> code))
        waitUntil "a new checker" (fun () -> File.Exists(Resident.noteOf project) && note () <> first))

/// The note of the checker is in obj/, so a copy of the folder has it too.
[<Fact>]
let ``a copy of a project is not answered by the checker of the first`` () =
    inFolder (fun project ->
        let program = besideTool project
        write project "module Shelf exposing (one)\n\n\none : Int\none =\n    ensures result == 1\n    1\n"
        let code, _, _ = run program [] [ "check"; "--project"; project ]
        Assert.Equal(0, code)
        waitUntil "a checker that stays" (fun () -> File.Exists(Resident.noteOf project))
        inFolder (fun copy ->
            Directory.CreateDirectory(Path.GetDirectoryName(Resident.noteOf copy)) |> ignore
            File.Copy(Resident.noteOf project, Resident.noteOf copy)
            write copy "module Shelf exposing (one)\n\n\none : Int\none =\n    ensures result == 1\n    2\n"
            let code, output, _ = run program [] [ "check"; "--project"; copy ]
            Assert.Contains("this rule is broken", output)
            Assert.Equal(1, code)))

[<Fact>]
let ``every other command is the tool's, with its arguments, input and exit code`` () =
    inFolder (fun folder ->
        let program = besideTool folder
        let code, output, _ = run program [] [ "docs"; "String.words" ]
        Assert.Equal(0, code)
        Assert.Contains("words : String -> List String", output)
        let code, _, errors = run program [] [ "chekc"; "--name"; "ü b" ]
        Assert.Equal(2, code)
        Assert.Contains("There is no command chekc", errors))

/// A sample that can't be read goes unnoticed: the first file only takes longer again.
[<Fact>]
let ``the sample that warms up the writing of files is still read, and makes a good one`` () =
    Assert.Empty(Generated.verify (Assembled.writeSample ()))

[<Fact>]
let ``work side by side gives both results in order, and what either throws`` () =
    Assert.Equal((1, "two"), OwnThreads.both (fun () -> 1) (fun () -> "two"))
    let fails () : int = raise (Host.Mistaken "wrong")
    let isMistaken (work: unit -> int * int) =
        Assert.Equal(Host.Mistaken "wrong", Assert.ThrowsAny<exn>(fun () -> work () |> ignore))
    isMistaken (fun () -> OwnThreads.both fails (fun () -> 1))
    isMistaken (fun () -> OwnThreads.both (fun () -> 1) fails)
