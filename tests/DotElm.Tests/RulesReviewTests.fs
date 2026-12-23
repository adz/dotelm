module DotElm.Tests.RulesReviewTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

let private modules body =
    lower [
        source
            "Counter"
            ("module Counter exposing (Counter, make)\ntype Counter = Counter Int\ninvariant (Counter number) -> "
             + body
             + "\nmake : Counter\nmake = Counter 1")
    ]
let private snapshot body =
    let core = modules body
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run core
    RulesReview.snapshot core report

[<Fact>]
let ``review records requires even when no ensures or caller creates an answer`` () =
    let core =
        lower [
            source
                "Amount"
                "module Amount exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n    number"
        ]
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run core
    let entry = RulesReview.snapshot core report |> Assert.Single
    Assert.Equal("Amount.keep/requires1", entry.Name)
    Assert.Contains("requires number > 0", entry.Elm)

let private conditions ensures =
    let core =
        lower [
            source
                "Amount"
                ("module Amount exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n"
                 + ensures
                 + "    number")
        ]
    RulesReview.snapshot
        core
        (Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run core)

/// A changed `ensures` is listed with its text before and after even when it is still proved, and a removed one is
/// listed first: removing a promise always loosens what callers are told.
[<Fact>]
let ``review lists changed and removed conditions with their text`` () =
    let before = conditions "    ensures result > 0\n"
    let changed = RulesReview.propose "a test" before (conditions "    ensures result >= 0\n")
    Assert.Contains("changed condition: Amount.keep/ensures1", changed)
    Assert.Contains("ensures result > 0", changed)
    Assert.Contains("ensures result >= 0", changed)
    let removed = RulesReview.propose "a test" before (conditions "")
    Assert.Contains("removed condition: Amount.keep/ensures1", removed)

[<Fact>]
let ``review puts changed and removed rules first and preserves Elm before and after`` () =
    let before = snapshot "number >= 0"
    let after = snapshot "True"
    let review = RulesReview.propose "a test" before after
    Assert.Contains("potentially weakened", review)
    Assert.Contains("number >= 0", review)
    Assert.Contains("True", review)
    Assert.Contains("Counter", review)
    Assert.Contains("removed", RulesReview.propose "a test" before [||])

/// Runs git in `folder`, failing the test on a non-zero exit.
let private git (folder: string) (arguments: string list) =
    let start = Diagnostics.ProcessStartInfo("git", RedirectStandardOutput = true, RedirectStandardError = true)
    start.WorkingDirectory <- folder
    for argument in arguments do
        start.ArgumentList.Add argument
    use command = Diagnostics.Process.Start start
    let errors = command.StandardError.ReadToEnd()
    command.WaitForExit()
    Assert.True((command.ExitCode = 0), String.concat " " arguments + ": " + errors)

/// The review compares with the project as it was at a commit: no lock, signature or key. A weakened rule is listed
/// first with its text before and after.
[<Fact>]
let ``a review since a commit compares with the rules at that commit`` () =
    let folder = IO.Directory.CreateTempSubdirectory("dotelm-rule-review-")
    try
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "src")) |> ignore
        let write rule =
            IO.File.WriteAllText(
                IO.Path.Combine(folder.FullName, "src/Counter.elm"),
                "module Counter exposing (Counter, make)\ntype Counter = Counter Int\ninvariant (Counter number) -> "
                + rule
                + "\nmake : Counter\nmake = Counter 1"
            )
        write "number >= 0"
        git folder.FullName [ "init"; "-q" ]
        git folder.FullName [ "add"; "-A" ]
        git folder.FullName [ "-c"; "user.name=test"; "-c"; "user.email=test@invalid"; "commit"; "-qm"; "rule" ]
        write "True"
        let review = IO.Path.Combine(folder.FullName, "review.md")
        let code =
            DotElm.Cli.Program.main [|
                "prove"
                "--project"
                folder.FullName
                "--full"
                "--review"
                review
                "--since"
                "HEAD"
            |]
        let text = IO.File.ReadAllText review
        Assert.Contains("Rule review: changes since HEAD", text)
        Assert.Contains("potentially weakened rule: Counter.Counter.invariant1", text)
        Assert.Contains("number >= 0", text)
        Assert.Equal(0, code)
    finally
        IO.Directory.Delete(folder.FullName, true)

[<Fact>]
let ``typed core reports message specific record changes and opaque producers`` () =
    let core =
        lower [
            source
                "Step"
                "module Step exposing (Msg(..), step)\ntype Msg = Comment | Close\nstep : Msg -> { status : Bool, count : Int } -> ({ status : Bool, count : Int }, Cmd Msg)\nstep msg model = case msg of\n    Comment -> ( { model | count = 1 }, Cmd.none )\n    Close -> ( { model | status = True }, Cmd.none )"
        ]
    let touches = RulesReview.touches core
    let comment = touches |> Array.find (fun t -> t.Message = "Comment")
    let close = touches |> Array.find (fun t -> t.Message = "Close")
    Assert.Equal<string array>([| "count" |], comment.Fields)
    Assert.Equal<string array>([| "status" |], close.Fields)
    Assert.NotEmpty comment.Values

[<Fact>]
let ``background audit shows unnoticed comparison replacements as Elm`` () =
    let core =
        lower [
            source
                "Guarded"
                "module Guarded exposing (Guarded, make)\ntype Guarded = Guarded Int\ninvariant _ -> True\nmake : Int -> Guarded\nmake number = if number >= 0 then Guarded 1 else Guarded 0"
        ]
    let report =
        RulesReview.background
            (Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()))
            core
            60000
            12
    Assert.Contains(
        report.Findings,
        fun f -> f.Contains("no rule notices") && f.Contains(">=") && f.Contains("becomes")
    )
    Assert.True(report.Attempts <= 12)

[<Fact>]
let ``background mutation reports weak rules without changing source`` () =
    let core = modules "True"
    let report =
        RulesReview.background
            (Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()))
            core
            60000
            8
    Assert.Contains(report.Findings, fun f -> f.Contains "accepts every")
    Assert.Contains(report.Findings, fun f -> f.Contains "no rule notices")
    Assert.True(report.Attempts > 0)
    Assert.Equal<string>(core[appModule "Counter"].SourceText, (modules "True").[appModule "Counter"].SourceText)

/// A commit git does not know is a request error that names it, not a crash or an empty review.
[<Fact>]
let ``a review since an unknown commit says so`` () =
    let folder = IO.Directory.CreateTempSubdirectory("dotelm-rule-review-")
    try
        IO.Directory.CreateDirectory(IO.Path.Combine(folder.FullName, "src")) |> ignore
        IO.File.WriteAllText(
            IO.Path.Combine(folder.FullName, "src/Counter.elm"),
            "module Counter exposing (Counter, make)\ntype Counter = Counter Int\ninvariant (Counter number) -> number >= 0\nmake : Counter\nmake = Counter 1"
        )
        git folder.FullName [ "init"; "-q" ]
        let review = IO.Path.Combine(folder.FullName, "review.md")
        let code =
            DotElm.Cli.Program.main [|
                "prove"
                "--project"
                folder.FullName
                "--full"
                "--review"
                review
                "--since"
                "no-such-commit"
            |]
        Assert.Equal(2, code)
        Assert.False(IO.File.Exists review)
    finally
        IO.Directory.Delete(folder.FullName, true)
