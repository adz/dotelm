module DotElm.Tests.VerificationReportTests

open System.Text.Json.Nodes
open DotElm.Cli
open DotElm.Cli.Verification
open DotElm.Cli.Sources
open Xunit

let private point = { Offset = 7; Line = 2; Column = 3 }
let internal finding kind code identifier = {
    Kind = kind
    Diagnostic = {
        Id = identifier
        Code = code
        Path = "tests/M.elm"
        Range = { Start = point; End = { point with Column = 9 } }
        Expected = "successful execution"
        Found = "evidence for " + identifier
        Hint = "test --test " + identifier
        Related = []
    }
    Basis = "compiled execution"
    Dependencies = [ "src/M.elm" ]
    Seed = Some -17
    Arguments = Some "(0, \"small\")"
    Shrink = Some "best found; 4 attempts"
    Diff = None
    ExceptionReason = None
    Refused = false
}

let internal report results = {
    Scope = Scope.All
    SourceFingerprint = Some "source-hash"
    ConfigurationFingerprint = None
    Options = { defaults with Seed = -17; Count = 12 }
    Complete = true
    Results = results
    Work = { Replayed = Some 1; Generated = Some 12; Admitted = Some 11; Rejected = Some 1; Reused = None }
    Artifacts = [ ".dotelm/test/candidate" ]
    Next = [ "test --test M.suite/broken" ]
    RequestError = None
}

[<Fact>]
let ``text and version two JSON agree about a mixed report`` () =
    let mixed =
        report [
            finding Kind.Unit "V001" "M.suite/good"
            finding Kind.Fuzz "V002" "M.suite/broken"
            { finding Kind.Snapshot "V008" "M.suite/snapshot" with Diff = Some "-old\n+new\n" }
            finding Kind.Proof "Q004" "M.law"
        ]
    let node = JsonNode.Parse(json mixed)
    Assert.Equal(2, node["version"].GetValue<int>())
    Assert.Equal(1, exitCode mixed)
    Assert.False(releaseDecision mixed)
    let written = text mixed
    // Everything that did not pass, with its evidence, and the same counts.
    for code, identifier in [ "V002", "M.suite/broken"; "V008", "M.suite/snapshot"; "Q004", "M.law" ] do
        Assert.Contains($"tests/M.elm:2:3: {code}: ", written)
        Assert.Contains("    evidence for " + identifier, written)
    Assert.Contains("    with (0, \"small\")", written)
    Assert.Contains("    -old\n    +new\n", written)
    Assert.DoesNotContain("M.suite/good", written)
    let counts =
        "4 results: 1 passed, 1 failed, 1 different from the approved snapshot, "
        + "1 passed on samples (12 cases by default, seed -17; not proved)"
    Assert.Contains(counts, written)
    Assert.Equal(4, node["counts"].["total"].GetValue<int>())
    for kind in [ "unit"; "fuzz"; "snapshot"; "proof" ] do
        Assert.Equal(1, node["counts"].["byKind"].[kind].GetValue<int>())
    Assert.Equal(json mixed, node.ToJsonString() + "\n")

[<Theory>]
[<InlineData("V001", 0, true)>]
[<InlineData("V002", 1, false)>]
[<InlineData("V003", 1, false)>]
[<InlineData("V004", 1, false)>]
[<InlineData("V005", 1, false)>]
[<InlineData("V006", 1, false)>]
[<InlineData("V007", 1, false)>]
[<InlineData("V008", 1, false)>]
[<InlineData("V009", 1, false)>]
[<InlineData("V010", 1, false)>]
[<InlineData("V011", 1, false)>]
[<InlineData("V012", 1, false)>]
[<InlineData("Q001", 0, true)>]
[<InlineData("Q002", 1, false)>]
[<InlineData("Q003", 1, false)>]
[<InlineData("Q004", 0, false)>]
[<InlineData("Q006", 0, false)>]
[<InlineData("Q007", 0, true)>]
let ``every policy row has an explicit exit and release decision`` code exit accepted =
    let evidence = report [ finding Kind.Proof code "M.law" ]
    Assert.Equal(exit, exitCode evidence)
    Assert.Equal(accepted, releaseDecision evidence)

[<Fact>]
let ``only unproved properties admit a reviewed release exception, and a passed fuzz test needs none`` () =
    for code in [ "Q004"; "Q006" ] do
        let item = { finding Kind.Proof code "M.law" with ExceptionReason = Some "reviewed domain argument" }
        Assert.True(releaseDecision (report [ item ]))
        Assert.Equal((code = "Q004"), releaseDecision (report [ finding Kind.Fuzz code "M.suite/sampled" ]))
    for code in [ "V002"; "V003"; "V004"; "V006"; "Q002"; "Q003" ] do
        let item = { finding Kind.Unit code "M.law" with ExceptionReason = Some "cannot waive this" }
        Assert.False(releaseDecision (report [ item ]))

[<Fact>]
let ``empty invalid incomplete and selected reports cannot authorize release`` () =
    Assert.Equal(2, exitCode (report []))
    let invalid = { report [] with RequestError = Some "count must be between 1 and 100000" }
    Assert.Equal(2, exitCode invalid)
    let good = report [ finding Kind.Unit "V001" "M.suite/good" ]
    Assert.Equal(1, exitCode { good with Complete = false })
    Assert.False(releaseDecision { good with Complete = false })
    Assert.Equal(0, exitCode { good with Scope = Scope.Selected "M.suite/good" })
    Assert.False(releaseDecision { good with Scope = Scope.Selected "M.suite/good" })

[<Fact>]
let ``the text counts every state in words`` () =
    for number in 1..12 do
        let code = $"V%03d{number}"
        let written = text (report [ finding Kind.Unit code "M.suite/item" ])
        Assert.Matches("(?m)^1 test: 1 [a-z]", written)
        Assert.Equal(number <> 1, written.Contains $" {code}: ")
    Assert.Equal("error: No tests or obligations found.\n", text (report []))

/// Some places only show the message of whatever went wrong.
[<Fact>]
let ``why the tool gave up is told in its own words`` () =
    Assert.Equal<string list>(
        [ "no z3"; "no file" ],
        [ (Host.GivenUp "no z3").Message; (Host.Mistaken "no file").Message ]
    )
