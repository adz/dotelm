/// Example projects with a committed answer per property, so that a false "proved" or a lost "fails" fails the check.
/// `expected-answers.txt` lines are `CODE property`.
/// Changing one is a reviewed change, like the readability exceptions.
module Termacy.Elm.Tests.AnswerTests

open System
open System.Diagnostics
open System.IO
open System.Text.Json
open Xunit

let private folder name = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "answers", name)

/// Runs `prove --full` as a user would: each answer's code, property and message.
let private report name =
    let start = ProcessStartInfo(RedirectStandardOutput = true, RedirectStandardError = true)
    if Path.GetFileNameWithoutExtension Environment.ProcessPath = "dotnet" then
        start.FileName <- Environment.ProcessPath
        start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "termacy-elm.dll"))
    else
        start.FileName <- Path.Combine(AppContext.BaseDirectory, "termacy-elm")
    for argument in [ "prove"; "--project"; folder name; "--full"; "--format"; "json" ] do
        start.ArgumentList.Add argument
    use command = Process.Start start
    let output = command.StandardOutput.ReadToEndAsync()
    let problems = command.StandardError.ReadToEnd()
    command.WaitForExit()
    let report = JsonDocument.Parse(output.Result).RootElement
    Assert.True(report.TryGetProperty("diagnostics") |> fst, problems + output.Result)
    [
        for answer in report.GetProperty("diagnostics").EnumerateArray() do
            let id = answer.GetProperty("id").GetString()
            yield
                answer.GetProperty("code").GetString(),
                id.Substring(id.LastIndexOf ':' + 1),
                answer.GetProperty("found").GetString()
    ]

/// One `CODE property` line per answer, sorted.
let private answers name = report name |> List.map (fun (code, property, _) -> code + " " + property) |> List.sort

/// Proved and fails are decided answers and must match; the three undecided answers may stand in for each other.
let private decided (code: string) = code = "Q001" || code = "Q002"

let private mismatches (expected: string list) (actual: string list) =
    let parse (line: string) =
        let space = line.IndexOf ' '
        line.Substring(space + 1), line.Substring(0, space)
    let wanted = expected |> List.map parse |> List.groupBy fst |> Map.ofList
    let found = actual |> List.map parse |> List.groupBy fst |> Map.ofList
    let codes key table = Map.tryFind key table |> Option.defaultValue [] |> List.map snd |> List.sort
    let keys = Set.union (Set.ofSeq wanted.Keys) (Set.ofSeq found.Keys)
    [
        for key in keys do
            let before, after = codes key wanted, codes key found
            let same =
                before.Length = after.Length
                && List.forall2 (fun a b -> a = b || not (decided a || decided b)) before after
            if not same then
                let was, now = String.concat "," before, String.concat "," after
                yield $"{key}: expected {was}, now {now}"
    ]

let projects: obj array seq =
    Directory.GetDirectories(Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "answers"))
    |> Seq.map Path.GetFileName
    |> Seq.sort
    |> Seq.map (fun name -> [| box name |])

[<Theory>]
[<MemberData(nameof projects)>]
let ``every decided answer matches its committed answer`` (name: string) =
    let file = Path.Combine(folder name, "expected-answers.txt")
    let actual = answers name
    if Environment.GetEnvironmentVariable "TERMACY_ACCEPT" = "1" then File.WriteAllLines(file, actual)
    let expected = File.ReadAllLines file |> Array.filter (fun line -> line.Trim() <> "") |> List.ofArray
    let problems = mismatches expected actual
    Assert.True(
        problems.IsEmpty,
        "Answers changed; a wrong proof is a prover bug, a better answer updates expected-answers.txt:\n"
        + String.concat "\n" problems
    )

[<Fact>]
let ``undecided answers may change but decided ones may not`` () =
    Assert.Empty(mismatches [ "Q004 a"; "Q001 b" ] [ "Q005 a"; "Q001 b" ])
    Assert.NotEmpty(mismatches [ "Q004 a" ] [ "Q001 a" ])
    Assert.NotEmpty(mismatches [ "Q002 a" ] [ "Q004 a" ])
    Assert.NotEmpty(mismatches [ "Q001 a" ] [ "Q001 a"; "Q001 c" ])

/// The meter with a second promise on add, about litres, which divides: that promise stays unknown, but add's invariant
/// does not depend on it, and the messages use the program's names.
[<Fact>]
let ``a sibling promise does not hold back an invariant and messages use the program's names`` () =
    let answers = report "meter-two-promises"
    let find property = answers |> List.find (fun (_, name, _) -> name = property)
    let code, _, found = find "add/Meter.invariant1"
    Assert.True((code = "Q001"), found)
    for _, property, found in answers do
        Assert.DoesNotContain("$entry", found)
        Assert.DoesNotContain("must first", found)
        Assert.False(found.Contains("depends on Meter.add keeping add/"), property + ": " + found)
