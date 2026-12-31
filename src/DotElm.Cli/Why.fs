/// Why a rule is proved or not: what the prover knew at each place, what it asked there, and what came of it. The
/// compiler in Elm tells each try in lines (`Proof.Explained`), and this puts together those about one condition.
module DotElm.Cli.Why

open System
open System.Text
open System.Text.Json.Nodes
open DotElm
open DotElm.Cli.Sources

/// One end of a condition: what is known there, and what has to hold.
type End = { Known: string list; Asked: string }

/// One way to prove a condition, what came of it, and each question that z3 got, with its answer.
type Try = { How: string; Outcome: string; Questions: (string * string) list }

type Condition = { About: string; At: string; Ends: End list; Tries: Try list }

/// One note of the compiler, as a condition with one try.
let noteOf (note: string) : Condition =
    let lines =
        note.Split '\n' |> List.ofArray |> List.map (fun line -> line.Split '\t' |> List.ofArray |> List.map Told.plain)
    let field word = lines |> List.pick (fun line -> if line.Head = word then Some line.Tail else None)
    let addTo ends line =
        match line, ends with
        | [ "end"; asked ], _ -> { Known = []; Asked = asked } :: ends
        | [ "known"; text ], last :: before -> { last with Known = last.Known @ [ text ] } :: before
        | _ -> ends
    let how, outcome =
        match field "tried" with
        | [ how; outcome ] -> how, outcome
        | _ -> "", ""
    {
        About = (field "about").Head
        At = (field "at").Head
        Ends = lines |> List.fold addTo [] |> List.rev
        Tries = [
            {
                How = how
                Outcome = outcome
                Questions = [
                    for line in lines do
                        match line with
                        | [ "question"; script; answer ] -> script, answer
                        | _ -> ()
                ]
            }
        ]
    }

/// The tries about the same condition at one place come together. A condition can be tried in one way more than once,
/// when more is known the second time: then the last one counts.
let together (notes: Condition list) : Condition list =
    /// Following a value has no condition of its own, so it goes with what is said of the same rule.
    let withEnds (note: Condition) =
        if note.Ends.IsEmpty then
            notes
            |> List.tryFind (fun other -> other.About = note.About && not other.Ends.IsEmpty)
            |> Option.map (fun other -> { note with At = other.At; Ends = other.Ends })
            |> Option.defaultValue note
        else
            note
    notes
    |> List.map withEnds
    |> List.groupBy (fun note -> note.About, note.At, note.Ends)
    |> List.map (fun (_, same) ->
        let last = same |> List.collect _.Tries |> List.rev |> List.distinctBy _.How |> List.rev
        { same.Head with Tries = last })

/// What a rule is about, in words: the prover makes some rules of its own.
let private aboutText (name: string) =
    match name.Split('/', 2) with
    | [| "$requiresSafe"; rule |] -> $"what {rule} requires never faults"
    | [| "$requiresInhabited"; rule |] -> $"nothing meets what {rule} requires, which has to be false"
    | [| owner; "$entry" |] -> $"the body of {owner} never faults"
    | _ -> name

/// Whether a rule with this name is about what the user wrote, as `Explained.isAbout` in the compiler says it.
let isAbout (wanted: string) (rule: GlobalName) =
    let full = String.Join('.', rule.Module.Name) + "." + rule.Name
    [ rule.Name; full ]
    |> List.exists (fun name -> name = wanted || name.StartsWith(wanted + "/", StringComparison.Ordinal))

/// The conditions that a reader needs. When something is not proved, those that were proved don't matter. The prover
/// also asks whether anything meets what a function requires, and hopes to find it false.
let worthTelling (report: Checks.Report) (conditions: Condition list) =
    let isProved condition = condition.Tries |> List.exists (fun attempt -> attempt.Outcome = "proved")
    let isEmpty condition = condition.About.StartsWith("$requiresInhabited/", StringComparison.Ordinal)
    let isOpen condition = isProved condition = isEmpty condition
    let isOwn condition =
        condition.About.StartsWith '$' || condition.About.EndsWith("/$entry", StringComparison.Ordinal)
    if report.Answers |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved) then
        conditions |> List.filter (fun condition -> isProved condition && not (isOwn condition))
    else
        conditions |> List.filter isOpen

let text withQuestions (conditions: Condition list) =
    let written = StringBuilder()
    let line (indent: int) (text: string) =
        written.Append(' ', indent).Append(text.Replace("\n", "\n" + String(' ', indent))).Append('\n') |> ignore
    for condition in conditions do
        line 0 $"\n{condition.At}: {aboutText condition.About}"
        for part in condition.Ends do
            if part.Known.IsEmpty then
                line 2 "Nothing is known here"
            else
                line 2 "Known"
                for known in part.Known do
                    line 4 known
            line 2 "Asked"
            line 4 part.Asked
        line 2 "Tried"
        for attempt in condition.Tries do
            line 4 $"{attempt.How}: {attempt.Outcome}"
            if withQuestions then
                for script, answer in attempt.Questions do
                    line 6 "; the question"
                    line 6 script
                    line 6 "; the answer"
                    line 6 answer
    written.ToString()

let json withQuestions (conditions: Condition list) : JsonNode =
    let text (value: string) = JsonValue.Create value :> JsonNode
    let texts values = JsonArray(values |> List.map text |> Array.ofList) :> JsonNode
    let fields (pairs: (string * JsonNode) list) =
        let node = JsonObject()
        for name, value in pairs do
            node[name] <- value
        node :> JsonNode
    let several (items: JsonNode list) = JsonArray(Array.ofList items) :> JsonNode
    let ofTry attempt =
        fields [
            "how", text attempt.How
            "outcome", text attempt.Outcome
            if withQuestions then
                "questions",
                attempt.Questions
                |> List.map (fun (script, answer) -> fields [ "z3", text script; "answer", text answer ])
                |> several
        ]
    conditions
    |> List.map (fun condition ->
        fields [
            "about", text condition.About
            "at", text condition.At
            "ends",
            condition.Ends
            |> List.map (fun part -> fields [ "known", texts part.Known; "asked", text part.Asked ])
            |> several
            "tried", condition.Tries |> List.map ofTry |> several
        ])
    |> several

/// One line for each definition that has a rule, with the worst that is said of any of them.
let list (report: Checks.Report) =
    let ownerOf (answer: Checks.Answer) =
        let name = answer.Property.Name
        let own =
            match name.IndexOf '/' with
            | -1 -> name
            | at -> name.Substring(0, at)
        String.Join('.', answer.Property.Module.Name) + "." + own
    let standing (answer: Checks.Answer) =
        match answer.Verdict, answer.Diagnostic.Code with
        | Checks.Verdict.Proved, _ -> 0, "proved"
        | Checks.Verdict.Unknown, "Q004" -> 1, "tested"
        | Checks.Verdict.Unknown, _ -> 2, "open"
        | Checks.Verdict.Refused, _ -> 3, "refused"
        | Checks.Verdict.Refuted, _ -> 4, "false"
    report.Answers
    |> List.groupBy ownerOf
    |> List.sortBy fst
    |> List.map (fun (owner, answers) ->
        let worst = answers |> List.map standing |> List.max |> snd
        let first = answers |> List.minBy (fun answer -> -(fst (standing answer)))
        let place = $"{first.Diagnostic.Path}:{first.Diagnostic.Range.Start.Line}"
        let rules = if answers.Length = 1 then "1 rule" else $"{answers.Length} rules"
        worst, owner, rules, place)
    |> fun lines ->
        let widest = lines |> List.map (fun (_, owner, _, _) -> owner.Length) |> List.fold max 0
        lines
        |> List.map (fun (worst, owner, rules, place) -> $"{worst, -8} {owner.PadRight widest}  {rules, -8}  {place}\n")
        |> String.concat ""
