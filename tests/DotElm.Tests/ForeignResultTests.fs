/// What a function written in .NET gives is untrusted input: any value of its type, until the Elm code tests it.
module DotElm.Tests.ForeignResultTests

open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private reportOf text =
    let folder = Directory.CreateTempSubdirectory "dotelm-foreign-results-"
    try
        let declarations =
            """

details : Int -> Maybe ( ( Int, Bool ), ( List String, String, Meter ) )
details =
    pure
numbers : Int -> List Int
numbers =
    pure
"""
        let addDeclarations (text: string) =
            text.Replace("slowly, refuse)", "slowly, refuse, details, numbers)") + declarations
        let files = BoundaryTests.library |> Map.change "src/Things.elm" (Option.map addDeclarations)
        for KeyValue(path, text) in files do
            let full = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName full) |> ignore
            File.WriteAllText(full, text)
        let library: Native.Own = {
            Libraries.own with
                Folders = [ folder.FullName ]
                Code = [ typeof<Things.Meter>.Assembly ]
        }
        Proofs.runWith (Proofs.known ()) library [
            source "Sizes" ("module Sizes exposing (..)\n\nimport Things\n\n" + text)
        ]
    finally
        folder.Delete true

let private only (report: Checks.Report) = report.Answers |> List.exactlyOne

[<Theory>]
[<InlineData("""least : Int -> Int
least width =
    ensures result >= 1
    max 1 (Things.area { width = width, height = 2 })
""")>]
[<InlineData("""least : Int -> Int
least width =
    ensures result >= 1
    case Things.area { width = width, height = 2 } of
        0 -> 1
        area -> if area > 0 then area else 1
""")>]
let ``a rule holds when the result is tested first`` (text: string) =
    let answer = only (reportOf text)
    Assert.True((answer.Verdict = Checks.Verdict.Proved), string answer)

[<Theory>]
[<InlineData("""least : Int -> Int
least width =
    ensures result >= 0
    Things.area { width = width, height = 2 }
""")>]
[<InlineData("""more : Int -> Int
more width =
    ensures True
    Things.area { width = width, height = 2 } + 1
""")>]
let ``a rule that rests on the result alone is refused`` (text: string) =
    let answer = only (reportOf text)
    Assert.True((answer.Verdict = Checks.Verdict.Refuted), string answer)
    Assert.Contains("Things.area", answer.Diagnostic.Hint)

[<Fact>]
let ``the refusal shows the rule input and the foreign result`` () =
    let text =
        """least : Int -> Int
least width =
    requires width == 0
    ensures result /= -1
    Things.area { width = width, height = 2 }
"""
    let answer = only (reportOf text)
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    let expected =
        "fails: does not hold when Things.area gives -1, with width 0: "
        + "Things.area is written in .NET, and nothing tests what it gives. "
        + "In this case, Things.area was given { height = 2, width = 0 }; condition: `result /= -1`"
    Assert.Equal(expected, answer.Diagnostic.Found)

[<Theory>]
[<InlineData("""invalid : Bool
invalid =
    ensures result
    case Things.details 5 of
        Nothing ->
            True

        Just ( ( amount, active ), _ ) ->
            not (amount == 3 && active)
""",
             "Things.details",
             "Just ((3, True), (unknown list, unknown text, unknown value))",
             5)>]
[<InlineData("""invalid : Bool
invalid =
    ensures result
    case Things.numbers 7 of
        first :: _ ->
            first /= 3

        [] ->
            True
""",
             "Things.numbers",
             "[3, …]",
             7)>]
let ``the refusal shows known parts without inventing the rest`` text name result argument =
    let answer = only (reportOf text)
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    let expected =
        $"fails: does not hold when {name} gives {result}: "
        + $"{name} is written in .NET, and nothing tests what it gives. "
        + $"In this case, {name} was given {argument}; condition: `result`"
    Assert.Equal(expected, answer.Diagnostic.Found)

[<Fact>]
let ``the refusal leaves out the calls that do not contribute to the failing branch`` () =
    let text =
        """invalid : Int -> Bool
invalid width =
    requires width >= 0 && width <= 0
    ensures result
    let
        unused =
            Things.area { width = width, height = 90 }

        usedInOtherBranch =
            Things.area { width = width, height = 91 }

        usedHere =
            Things.area { width = width, height = 92 }
    in
    if width == 0 then
        usedHere /= -1

    else
        usedInOtherBranch /= -2
"""
    let answer = only (reportOf text)
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.True(answer.Diagnostic.Found.Contains("height = 92"), answer.Diagnostic.Found)
    Assert.DoesNotContain("height = 90", answer.Diagnostic.Found)
    Assert.DoesNotContain("height = 91", answer.Diagnostic.Found)

[<Fact>]
let ``the refusal shows at most three results in the same order each time`` () =
    let text =
        """invalid : Bool
invalid =
    ensures result
    not
        (Things.area { width = 0, height = 1 } == 1
            && Things.area { width = 0, height = 2 } == 2
            && Things.area { width = 0, height = 3 } == 3
            && Things.area { width = 0, height = 4 } == 4
        )
"""
    let answer = only (reportOf text)
    Assert.Equal(Checks.Verdict.Refuted, answer.Verdict)
    Assert.Contains("Things.area gives 1; Things.area gives 2; Things.area gives 3:", answer.Diagnostic.Found)
    Assert.DoesNotContain("Things.area gives 4", answer.Diagnostic.Found)
    Assert.Equal(answer.Diagnostic.Found, (only (reportOf text)).Diagnostic.Found)

/// Nothing says that .NET gives the same twice, and a function that it is given may fault.
[<Theory>]
[<InlineData("""same : Int -> Bool
same width =
    ensures result
    Things.area { width = width, height = 2 } == Things.area { width = width, height = 2 }
""")>]
[<InlineData("""least : Int -> Int
least width =
    ensures result >= 1
    max 1 (Things.apply (\number -> number * number) width)
""")>]
let ``nothing more is believed of it`` (text: string) =
    let answer = only (reportOf text)
    Assert.True((answer.Verdict <> Checks.Verdict.Proved), string answer)
