module Termacy.Elm.Tests.RulesReviewTests

open System
open System.Security.Cryptography
open System.Text
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private modules body =
    lower
        [ source
              "Counter"
              ("module Counter exposing (Counter, make)\ntype Counter = Counter Int\ninvariant (Counter number) -> "
               + body
               + "\nmake : Counter\nmake = Counter 1") ]

let private snapshot body =
    let core = modules body

    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run core

    RulesReview.snapshot core report

[<Fact>]
let ``review records requires even when no ensures or caller creates an answer`` () =
    let core =
        lower
            [ source
                  "Amount"
                  "module Amount exposing (keep)\nkeep : Int -> Int\nkeep number =\n    requires number > 0\n    number" ]

    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value).Run core

    let entry = RulesReview.snapshot core report |> Assert.Single
    Assert.Equal("Amount.keep/requires1", entry.Name)
    Assert.Contains("requires number > 0", entry.Elm)

[<Fact>]
let ``review puts changed and removed rules first and preserves Elm before and after`` () =
    let before = snapshot "number >= 0"
    let after = snapshot "True"
    let review = RulesReview.propose before after
    Assert.Contains("potentially weakened", review)
    Assert.Contains("number >= 0", review)
    Assert.Contains("True", review)
    Assert.Contains("Counter", review)
    Assert.Contains("removed", RulesReview.propose before [||])

[<Fact>]
let ``only a separately signed lock is accepted and tampering is rejected`` () =
    let proposed = RulesReview.payload (snapshot "number >= 0")
    use person = ECDsa.Create(ECCurve.NamedCurves.nistP256)

    let signature =
        person.SignData(Encoding.UTF8.GetBytes proposed, HashAlgorithmName.SHA256)
        |> Convert.ToBase64String

    let approved =
        RulesReview.readApproved (person.ExportSubjectPublicKeyInfoPem()) proposed signature

    Assert.True(Result.isOk approved)

    Assert.True(
        RulesReview.readApproved (person.ExportSubjectPublicKeyInfoPem()) (proposed + " ") signature
        |> Result.isError
    )

    Assert.True(
        RulesReview.readApproved (person.ExportSubjectPublicKeyInfoPem()) proposed ""
        |> Result.isError
    )

[<Fact>]
let ``prove writes a review and unsigned proposal without approving either`` () =
    let folder = System.IO.Directory.CreateTempSubdirectory("termacy-rule-review-")

    try
        System.IO.Directory.CreateDirectory(System.IO.Path.Combine(folder.FullName, "src"))
        |> ignore

        System.IO.File.WriteAllText(
            System.IO.Path.Combine(folder.FullName, "src/Counter.elm"),
            "module Counter exposing (Counter, make)\ntype Counter = Counter Int\ninvariant (Counter number) -> number >= 0\nmake : Counter\nmake = Counter 1"
        )

        let review = System.IO.Path.Combine(folder.FullName, "review.md")
        let proposal = System.IO.Path.Combine(folder.FullName, "rules.proposal.json")

        let code =
            Termacy.Elm.Cli.Program.main
                [| "prove"
                   "--project"
                   folder.FullName
                   "--full"
                   "--review"
                   review
                   "--propose-lock"
                   proposal |]

        Assert.Equal(0, code)
        Assert.Contains("proposal only", System.IO.File.ReadAllText review)
        Assert.Contains("Counter.Counter.invariant1", System.IO.File.ReadAllText proposal)
        Assert.DoesNotContain("signature", System.IO.File.ReadAllText proposal)
    finally
        System.IO.Directory.Delete(folder.FullName, true)

[<Fact>]
let ``typed core reports message specific record changes and opaque producers`` () =
    let core =
        lower
            [ source
                  "Step"
                  "module Step exposing (Msg(..), step)\ntype Msg = Comment | Close\nstep : Msg -> { status : Bool, count : Int } -> ({ status : Bool, count : Int }, Cmd Msg)\nstep msg model = case msg of\n    Comment -> ( { model | count = 1 }, Cmd.none )\n    Close -> ( { model | status = True }, Cmd.none )" ]

    let touches = RulesReview.touches core
    let comment = touches |> Array.find (fun t -> t.Message = "Comment")
    let close = touches |> Array.find (fun t -> t.Message = "Close")
    Assert.Equal<string array>([| "count" |], comment.Fields)
    Assert.Equal<string array>([| "status" |], close.Fields)
    Assert.NotEmpty comment.Values

[<Fact>]
let ``background audit shows unnoticed comparison replacements as Elm`` () =
    let core =
        lower
            [ source
                  "Guarded"
                  "module Guarded exposing (Guarded, make)\ntype Guarded = Guarded Int\ninvariant _ -> True\nmake : Int -> Guarded\nmake number = if number >= 0 then Guarded 1 else Guarded 0" ]

    let report =
        RulesReview.background (Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)) core 60000 12

    Assert.Contains(
        report.Findings,
        fun f -> f.Contains("no rule notices") && f.Contains(">=") && f.Contains("becomes")
    )

    Assert.True(report.Attempts <= 12)

[<Fact>]
let ``background mutation reports weak rules without changing source`` () =
    let core = modules "True"

    let report =
        RulesReview.background (Checks.Checker(Generated.library, Bootstrap.contents catalog.Value)) core 60000 8

    Assert.Contains(report.Findings, fun f -> f.Contains "accepts every")
    Assert.Contains(report.Findings, fun f -> f.Contains "no rule notices")
    Assert.True(report.Attempts > 0)
    Assert.Equal<string>(core[appModule "Counter"].SourceText, (modules "True").[appModule "Counter"].SourceText)
