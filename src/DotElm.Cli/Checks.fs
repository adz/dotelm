/// What was found about the rules and promises of a program.
module DotElm.Cli.Checks

open DotElm.Cli.Sources

[<RequireQualifiedAccess>]
type Verdict =
    | Proved
    | Refuted
    | Unknown

    override this.ToString() =
        match this with
        | Proved -> "Proved"
        | Refuted -> "Refuted"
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

let text (report: Report) =
    let notice = report.Notice |> Option.map (fun n -> n + "\n") |> Option.defaultValue ""
    notice + (report.Answers |> List.map _.Diagnostic |> Diagnostics.text)
let json lineAt (report: Report) =
    let notice =
        report.Notice
        |> Option.map (fun n -> ",\"notice\":" + System.Text.Json.JsonSerializer.Serialize n)
        |> Option.defaultValue ""
    let diagnostics = report.Answers |> List.map _.Diagnostic |> Diagnostics.jsonArray lineAt
    $"{{\"version\":1{notice},\"diagnostics\":{diagnostics}}}\n"
