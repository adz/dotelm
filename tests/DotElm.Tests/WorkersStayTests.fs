/// A process that runs rules goes on with the next program, because starting it takes longer than most rules do.
module DotElm.Tests.WorkersStayTests

open System
open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open DotElm.Tests.TestSurroundings
open Xunit

let private properties text = rules "Properties" ("module Properties exposing (..)\n\n\n" + text)

/// Gives a way to prove modules, all with the same processes, and how many of those were started. One rule is run
/// at a time.
let private withWorkers (work: (string -> string -> Checks.Answer) -> (unit -> int) -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-workers-"
    try
        let host, starts = Path.Combine(folder.FullName, "host"), Path.Combine(folder.FullName, "starts")
        let real = Path.Combine(AppContext.BaseDirectory, "dotelm")
        File.WriteAllText(host, $"#!/bin/sh\necho started >> '{starts}'\nexec '{real}' \"$@\"\n")
        File.SetUnixFileMode(host, UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute)
        File.WriteAllText(starts, "")
        let surroundings = { current () with ChecksHost = Some host; Threads = Some 1 }
        use helpers = new Proving.Helpers(surroundings)
        let answer name text =
            let known = Proving.Known([], helpers = helpers)
            Proofs.answer (Proofs.runIn surroundings known own [ properties text ]) name
        work answer (fun () -> File.ReadAllLines(starts).Length)
    finally
        folder.Delete true

let private count = "count : List Int -> Int\ncount items =\n    case items of\n        [] ->\n            0\n\n"

/// A rule about lists that nothing proves and that calls itself, so it runs in a process of its own.
let private counting name wrongAt =
    count
    + "        _ :: rest ->\n            1 + count rest\n\n\n"
    + $"{name} : List Int -> Bool\n{name} items =\n    count items /= {wrongAt}\n"

[<Fact>]
let ``one process runs the rules of one program after the other`` () =
    withWorkers (fun answer starts ->
        // The same names mean something else in each, and `next` is what a process is told before a program.
        for wrongAt in [ 2; -1; 3; -1; 1 ] do
            for name in [ "holds"; "next" ] do
                let found = answer name (counting name wrongAt)
                if wrongAt = -1 then
                    Assert.NotEqual(Checks.Verdict.Refuted, found.Verdict)
                    Assert.True(found.Met > 0, string found)
                else
                    Assert.Equal(Checks.Verdict.Refuted, found.Verdict)
                    let zeros = String.Join(", ", List.replicate wrongAt "0")
                    Assert.Equal(Some $"[{zeros}]", found.Counterexample)
        Assert.Equal(1, starts ()))

[<Fact>]
let ``a rule that stops its process is tried again in a new one, and the next has a new one too`` () =
    withWorkers (fun answer starts ->
        let endless =
            "down : List Int -> Int\ndown items =\n    down (0 :: items)\n\n\n"
            + "ends : List Int -> Bool\nends items =\n    down items == 0\n"
        let alone = answer "ends" endless
        Assert.Equal(1, starts ())
        Assert.Equal(Checks.Verdict.Refuted, (answer "holds" (counting "holds" 2)).Verdict)
        Assert.Equal(2, starts ())
        // What ran there before could have been the cause.
        Assert.Equal(alone.ToString(), (answer "ends" endless).ToString())
        Assert.Equal(3, starts ())
        Assert.Equal(Checks.Verdict.Refuted, (answer "holds" (counting "holds" 2)).Verdict)
        Assert.Equal(4, starts ()))

[<Fact>]
let ``checks with other surroundings have processes of their own`` () =
    use helpers = new Proving.Helpers(current ())
    let known = Proving.Known([], helpers = helpers)
    let surroundings = { current () with ChecksHost = Some "/nowhere/dotelm" }
    let report = Proofs.runIn surroundings known own [ properties (counting "holds" 2) ]
    Assert.NotEqual(Checks.Verdict.Refuted, (Proofs.answer report "holds").Verdict)
