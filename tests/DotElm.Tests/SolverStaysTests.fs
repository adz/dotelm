/// z3 stays running between questions, because starting it takes longer than most answers do.
module DotElm.Tests.SolverStaysTests

open System
open System.IO
open DotElm.Cli
open DotElm.Programs
open DotElm.Tests
open DotElm.Tests.Libraries
open DotElm.Tests.TestSurroundings
open Xunit

/// Two rules for each number, one that holds and one that does not, and each is a question of its own.
let private numbered count =
    let pair number =
        $"holds{number} : Int -> Bool\nholds{number} n =\n    n < {number} || n >= {number}\n\n\n"
        + $"fails{number} : Int -> Bool\nfails{number} n =\n    n /= {number}987654321\n"
    let pairs = [ for number in 1..count -> pair number ]
    "module Properties exposing (..)\n\n\n" + String.concat "\n\n" pairs

/// Proves the rules with a z3 that is started by this script, which finds the real one in `$real` and may keep notes
/// in `$folder`.
let private proveText script text =
    let folder = Directory.CreateTempSubdirectory "dotelm-solver-"
    try
        let real = Solver.findZ3 (current ()).Z3
        let program = Path.Combine(folder.FullName, "z3")
        File.WriteAllText(program, $"#!/bin/sh\nreal='{real}'\nfolder='{folder.FullName}'\n{script}\n")
        File.SetUnixFileMode(program, UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute)
        let property = rules "Properties" text
        let path = Path.Combine(folder.FullName, property.Path)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, property.Text)
        let surroundings = { current () with Z3 = Some program }
        let report =
            Proving.prove (Proving.Known []) false surroundings folder.FullName own [ property ]
            |> Host.run
            |> Result.defaultWith failwith
            |> Result.defaultWith (Diagnostics.text >> failwith)
        let starts = Path.Combine(folder.FullName, "starts")
        report, (if File.Exists starts then File.ReadAllLines(starts).Length else 0)
    finally
        folder.Delete true

let private proveWith script count = proveText script (numbered count)
let private real = "exec \"$real\" \"$@\""

let private verdictsOf (report: Checks.Report) =
    report.Answers |> List.map (fun answer -> answer.Property.Name, answer.Verdict) |> Map.ofList

let private expected count =
    Map.ofList [
        for number in 1..count do
            $"holds{number}", Checks.Verdict.Proved
            $"fails{number}", Checks.Verdict.Refuted
    ]

[<Fact>]
let ``one z3 answers many questions, and each gets its own answer`` () =
    let count = 60
    let report, starts = proveWith "echo started >> \"$folder/starts\"\nexec \"$real\" \"$@\"" count
    Assert.Equal<Map<string, Checks.Verdict>>(expected count, verdictsOf report)
    Assert.InRange(starts, 1, Environment.ProcessorCount)

[<Fact>]
let ``a z3 that dies costs no answer but the one it was asked for`` () =
    // Only the first to make the folder is the one that dies, and it does so when it has been asked something.
    let script =
        "if mkdir \"$folder/died\" 2>/dev/null; then read -r line; echo broken >&2; exit 3; fi\nexec \"$real\" \"$@\""
    let count = 20
    let report, _ = proveWith script count
    let verdicts, expected = verdictsOf report, expected count
    let wrong = expected |> Map.filter (fun name verdict -> verdicts[name] <> verdict)
    Assert.InRange(wrong.Count, 0, 1)
    Assert.All(wrong, fun entry -> Assert.Equal(Checks.Verdict.Unknown, verdicts[entry.Key]))

[<Fact>]
let ``the example that shows a rule wrong does not depend on what z3 was asked before`` () =
    let rule number =
        // Many pairs show it wrong, and none that is tried before z3 is asked.
        $"p{number} : Int -> Int -> Bool\np{number} first second =\n    first <= 20 || second <= 20 "
        + $"|| first > 100000 || second > 100000 || first * second /= {number * 5040}\n"
    let text numbers = "module Properties exposing (..)\n\n\n" + String.concat "\n\n" [ for n in numbers -> rule n ]
    let examples numbers =
        let report, _ = proveText real (text numbers)
        Assert.All(report.Answers, fun answer -> Assert.Equal(Checks.Verdict.Refuted, answer.Verdict))
        report.Answers |> List.map (fun answer -> answer.Property.Name, answer.Counterexample) |> Map.ofList
    let together = examples [ 1..40 ]
    for number in 5..7..40 do
        let alone = examples [ number ]
        Assert.Equal(alone[$"p{number}"], together[$"p{number}"])

[<Fact>]
let ``a reply of several lines ends with the line that was agreed, and one without an end is not waited for`` () =
    let settings script = {
        Program = "/bin/sh"
        Arguments = [ "-c"; script ]
        Environment = []
        Names = []
        MemoryBytes = None
        ReplyCharacters = 100
        ErrorBytes = 1000L
    }
    let script = "while read -r line; do echo \"<$line\"; echo; echo \"$line>\"; echo end; done"
    use it = new Conversation(settings script, lastLine = "end")
    Assert.Equal(Ok "<one\n\none>\n", it.Ask("one", 5000))
    Assert.Equal(Ok "<two\n\ntwo>\n", it.Ask("two", 5000))
    use silent = new Conversation(settings "read -r line; echo half; exit 3", lastLine = "end")
    match silent.Ask("one", 5000) with
    | Error(Ended.Stopped _) -> ()
    | other -> failwith $"%A{other}"
    use endless = new Conversation(settings "read -r line; while :; do echo more; done", lastLine = "end")
    Assert.Equal(Error Ended.TooMuchOutput, endless.Ask("one", 5000))
