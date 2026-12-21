module DotElm.Tests.VerificationReportTests

open System.Text.Json.Nodes
open DotElm.Cli
open DotElm.Cli.Verification
open DotElm.Compiler
open DotElm.Compiler.Checking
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

let rec private facts prefix (node: JsonNode) =
    match node with
    | :? JsonObject as fields when fields.Count > 0 ->
        fields
        |> Seq.collect (fun field -> facts (if prefix = "" then field.Key else prefix + "." + field.Key) field.Value)
    | :? JsonArray as items when items.Count > 0 ->
        items |> Seq.mapi (fun index item -> facts ($"{prefix}[{index}]") item) |> Seq.concat
    | _ -> Seq.singleton (prefix, if isNull node then "null" else node.ToJsonString())

[<Fact>]
let ``mixed text and version two JSON have every fact and the same decisions`` () =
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
    let fromText =
        (text mixed).Split('\n', System.StringSplitOptions.RemoveEmptyEntries)
        |> Array.map (fun line -> let separator = line.IndexOf(": ") in line[.. separator - 1], line[separator + 2 ..])
        |> Map.ofArray
    Assert.Equal<Map<string, string>>(facts "" node |> Map.ofSeq, fromText)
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
[<InlineData("Q005", 0, false)>]
[<InlineData("Q006", 0, false)>]
[<InlineData("Q007", 0, true)>]
let ``every policy row has an explicit exit and release decision`` code exit accepted =
    let evidence = report [ finding Kind.Proof code "M.law" ]
    Assert.Equal(exit, exitCode evidence)
    Assert.Equal(accepted, releaseDecision evidence)

[<Fact>]
let ``only unproved properties admit a reviewed release exception`` () =
    for code in [ "Q004"; "Q005"; "Q006" ] do
        let item = { finding Kind.Fuzz code "M.law" with ExceptionReason = Some "reviewed domain argument" }
        Assert.True(releaseDecision (report [ item ]))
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
