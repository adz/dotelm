module DotElm.Tests.RulesReviewTests

open System
open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private withProject (sources: SourceFile list) (action: string -> 'answer) =
    let folder = Directory.CreateTempSubdirectory("dotelm-review-")
    try
        for source in sources do
            let path = Path.Combine(folder.FullName, source.Path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, source.Text)
        action folder.FullName
    finally
        folder.Delete true

let private review (sources: SourceFile list) (title: string) (earlier: string) =
    withProject sources (fun folder ->
        quickCompiler.Force() |> ignore
        Proving.review (TestSurroundings.current ()) folder own sources title earlier
        |> DotElm.Cli.Host.run
        |> Result.defaultWith failwith
        |> Result.defaultWith (Diagnostics.text >> failwith))

let private entries (rules: string) =
    use document = JsonDocument.Parse rules
    [
        for item in document.RootElement.EnumerateArray() ->
            item.GetProperty("Name").GetString(), item.GetProperty("Elm").GetString()
    ]

let private counter rule = [
    source
        "Counter"
        ("module Counter exposing (Counter, make)\ntype Counter =\n    invariant (Counter number) -> "
         + rule
         + "\n    | Counter Int\nmake : Counter\nmake = Counter 1")
]

let private conditions ensures = [
    source
        "Amount"
        ("module Amount exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n"
         + ensures
         + "    number")
]

let private run arguments =
    let code, output, errors = Screen.capture (fun () -> Program.main (List.toArray arguments))
    code, output, errors

[<Fact>]
let ``review records requires even when no ensures or caller creates an answer`` () =
    let _, found =
        review
            [
                source
                    "Amount"
                    "module Amount exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n    number"
            ]
            "a test"
            "[]"
    let entry = entries found.Rules |> List.find (fun (name, _) -> name = "Amount.keep/requires1")
    Assert.Contains("requires number > 0", snd entry)

/// A changed `ensures` is listed with its text before and after even when it is still proved, and a removed one is
/// listed first: removing a promise always loosens what callers are told.
[<Fact>]
let ``review lists changed and removed conditions with their text`` () =
    let _, before = review (conditions "    ensures result > 0\n") "a test" "[]"
    let _, changed = review (conditions "    ensures result >= 0\n") "a test" before.Rules
    Assert.Contains("changed condition: Amount.keep/ensures1", changed.Text)
    Assert.Contains("ensures result > 0", changed.Text)
    Assert.Contains("ensures result >= 0", changed.Text)
    let _, removed = review (conditions "") "a test" before.Rules
    Assert.Contains("removed condition: Amount.keep/ensures1", removed.Text)

[<Fact>]
let ``review puts changed and removed rules first and preserves Elm before and after`` () =
    let _, before = review (counter "number >= 0") "a test" "[]"
    let _, changed = review (counter "True") "a test" before.Rules
    Assert.Contains("potentially weakened", changed.Text)
    Assert.Contains("number >= 0", changed.Text)
    Assert.Contains("True", changed.Text)
    Assert.Contains("Counter", changed.Text)
    let withoutRule = [
        source
            "Counter"
            "module Counter exposing (Counter, make)\ntype Counter = Counter Int\nmake : Counter\nmake = Counter 1"
    ]
    let _, removed = review withoutRule "a test" before.Rules
    Assert.Contains("removed rule", removed.Text)

/// Runs git in `folder`, failing the test on a non-zero exit.
let private git (folder: string) (arguments: string list) =
    let start = System.Diagnostics.ProcessStartInfo("git", RedirectStandardOutput = true, RedirectStandardError = true)
    start.WorkingDirectory <- folder
    for argument in arguments do
        start.ArgumentList.Add argument
    use command = System.Diagnostics.Process.Start start
    let errors = command.StandardError.ReadToEnd()
    command.WaitForExit()
    Assert.True((command.ExitCode = 0), String.concat " " arguments + ": " + errors)

/// The review compares with the project as it was at a commit: no lock, signature or key. A weakened rule is listed
/// first with its text before and after.
[<Fact>]
let ``a review since a commit compares with the rules at that commit`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-rule-review-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        let write rule =
            File.WriteAllText(
                Path.Combine(folder.FullName, "src/Counter.elm"),
                "module Counter exposing (Counter, make)\ntype Counter =\n    invariant (Counter number) -> "
                + rule
                + "\n    | Counter Int\nmake : Counter\nmake = Counter 1"
            )
        write "number >= 0"
        git folder.FullName [ "init"; "-q" ]
        git folder.FullName [ "add"; "-A" ]
        git folder.FullName [ "-c"; "user.name=test"; "-c"; "user.email=test@invalid"; "commit"; "-qm"; "rule" ]
        write "True"
        let path = Path.Combine(folder.FullName, "review.md")
        let code, _, _ = run [ "prove"; "--project"; folder.FullName; "--review"; path; "--since"; "HEAD" ]
        let text = File.ReadAllText path
        Assert.Contains("Rule review: changes since HEAD", text)
        Assert.Contains("potentially weakened rule: Counter.Counter.invariant1", text)
        Assert.Contains("number >= 0", text)
        Assert.Equal(0, code)
    finally
        Directory.Delete(folder.FullName, true)

[<Fact>]
let ``typed core reports message specific record changes and opaque producers`` () =
    let _, found =
        review
            [
                source
                    "Step"
                    "module Step exposing (Msg(..), step)\ntype Msg = Comment | Close\nstep : Msg -> { status : Bool, count : Int } -> ({ status : Bool, count : Int }, Cmd Msg)\nstep msg model = case msg of\n    Comment -> ( { model | count = 1 }, Cmd.none )\n    Close -> ( { model | status = True }, Cmd.none )"
            ]
            "a test"
            "[]"
    let lines = found.Text.Split '\n'
    let footprint message = lines |> Array.find (fun line -> line.StartsWith("- Step.step/" + message + ":"))
    let fieldsOf (line: string) =
        let start = line.IndexOf(": ") + 2
        let finish = line.IndexOf("; values ")
        line.Substring(start, finish - start).Split(", ") |> List.ofArray |> List.filter ((<>) "")
    let valuesOf (line: string) =
        let start = line.IndexOf("; values ") + 9
        line.Substring(start).Trim()
    let comment = footprint "Comment"
    let close = footprint "Close"
    Assert.Equal<string list>([ "count" ], fieldsOf comment)
    Assert.Equal<string list>([ "status" ], fieldsOf close)
    Assert.False((valuesOf comment = ""), comment)

/// A commit git does not know is a request error that names it, not a crash or an empty review.
[<Fact>]
let ``a review since an unknown commit says so`` () =
    let folder = Directory.CreateTempSubdirectory("dotelm-rule-review-")
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        File.WriteAllText(
            Path.Combine(folder.FullName, "src/Counter.elm"),
            "module Counter exposing (Counter, make)\ntype Counter =\n    \
             invariant (Counter number) -> number >= 0\n    | Counter Int\nmake : Counter\nmake = Counter 1"
        )
        git folder.FullName [ "init"; "-q" ]
        let path = Path.Combine(folder.FullName, "review.md")
        let code, _, _ = run [ "prove"; "--project"; folder.FullName; "--review"; path; "--since"; "no-such-commit" ]
        Assert.Equal(2, code)
        Assert.False(File.Exists path)
    finally
        Directory.Delete(folder.FullName, true)
