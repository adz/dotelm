/// What was found about the rules and promises of a program.
module DotElm.Cli.Checks

open DotElm.Cli.Sources

[<RequireQualifiedAccess>]
type Verdict =
    | Proved
    | Refuted
    | Refused
    | Unknown

    override this.ToString() =
        match this with
        | Proved -> "Proved"
        | Refuted -> "Refuted"
        | Refused -> "Refused"
        | Unknown -> "Unknown"

    /// As it stands in a sentence.
    member this.Word = this.ToString().ToLowerInvariant()

type Answer = {
    Property: GlobalName
    Verdict: Verdict
    Counterexample: string option
    Diagnostic: Diagnostic
    Samples: int
    /// The samples that met what the rule requires. Others say nothing about it.
    Met: int
    Bound: int option
    /// Why it is still open.
    Reason: string option
    /// Proved checks the proof used as lemmas: it stands only while each of them is proved.
    Lemmas: GlobalName list
    /// Whether the proof made sure itself of each promise that it uses, so that no other answer can take it back.
    StandsAlone: bool
}

type Report = { Answers: Answer list; Replayed: int; Reused: int; Notice: string option }

let refusalText (diagnostic: Diagnostic) =
    let place = diagnostic.Range.Start
    let indent (text: string) = text.Split '\n' |> Array.map (fun line -> "    " + line) |> String.concat "\n"
    $"{diagnostic.Path}:{place.Line}:{place.Column}: error {diagnostic.Code}\n"
    + indent diagnostic.Found
    + "\n"
    + indent diagnostic.Hint

let text (report: Report) =
    let notice = report.Notice |> Option.map (fun n -> n + "\n") |> Option.defaultValue ""
    let refused, ordinary = report.Answers |> List.partition (fun answer -> answer.Verdict = Verdict.Refused)
    let refusals = refused |> List.map _.Diagnostic |> Diagnostics.arrange |> List.map refusalText
    notice
    + Diagnostics.text (List.map _.Diagnostic ordinary)
    + String.concat "" (List.map (fun text -> text + "\n") refusals)
let json lineAt (report: Report) =
    let notice =
        report.Notice
        |> Option.map (fun n -> ",\"notice\":" + System.Text.Json.JsonSerializer.Serialize n)
        |> Option.defaultValue ""
    let diagnostics = report.Answers |> List.map _.Diagnostic |> Diagnostics.jsonArray lineAt
    $"{{\"version\":1{notice},\"diagnostics\":{diagnostics}}}\n"
