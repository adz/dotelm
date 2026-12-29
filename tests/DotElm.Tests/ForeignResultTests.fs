/// What a function written in .NET gives is untrusted input: any value of its type, until the Elm code tests it.
module DotElm.Tests.ForeignResultTests

open System.IO
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private reportOf text =
    let folder = Directory.CreateTempSubdirectory "dotelm-foreign-results-"
    try
        for KeyValue(path, text) in BoundaryTests.library do
            let full = Path.Combine(folder.FullName, path)
            Directory.CreateDirectory(Path.GetDirectoryName full) |> ignore
            File.WriteAllText(full, text)
        let library: Native.Own = {
            Libraries.own with
                Folders = [ folder.FullName ]
                Code = [ typeof<Things.Meter>.Assembly ]
        }
        Proofs.runWith (Proving.Known []) library [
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
