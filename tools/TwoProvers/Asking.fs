/// Asks Dafny about a project until it is clear what it has against each function.
module DotElm.TwoProvers.Asking

open System
open System.Text.RegularExpressions

/// A function with how many rules it has, and what it calls.
type Part = { Rules: int; Uses: string list }

type Answer = {
    Program: string
    Parts: Map<string, Part>
    /// What Dafny has against a function, or against the lemma that it always gives `True`.
    Refused: Map<string, string list>
    /// The functions that may fault, which are only called where they don't.
    Partial: string list
    /// The promises that Dafny doesn't prove, such as `List_reverse/2`. They were taken out, and it was asked again.
    Without: Set<string>
    LeftOut: Map<string, string>
    Rounds: int
}

/// What is added to the name of a function for the lemma that it always gives `True`.
let lemma = "_holds"

let private isLemma (name: string) = name.EndsWith(lemma, StringComparison.Ordinal)

let private partsOf (program: string) =
    let named (mark: string) =
        program.Split '\n'
        |> List.ofArray
        |> List.filter _.StartsWith(mark, StringComparison.Ordinal)
        |> List.map (fun line -> line.Substring(mark.Length).Split " | " |> List.ofArray)
    let parts =
        named "// part "
        |> List.map (fun fields ->
            fields[0],
            {
                Rules = int fields[1]
                Uses = fields[2].Split(' ', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
            })
    Map.ofList parts, named "// left out " |> List.map (fun fields -> fields[0], fields[1]) |> Map.ofList

/// The function that each line is in, and the number of the promise when it is one.
let private places (program: string) =
    (("", 0), program.Split '\n')
    ||> Array.scan (fun (owner, _) line ->
        if line.StartsWith("// part ", StringComparison.Ordinal) then
            line.Substring(8).Split(" | ")[0], 0
        elif line.StartsWith("lemma ", StringComparison.Ordinal) then
            // Nothing else rests on a lemma.
            owner + lemma, 0
        elif line.StartsWith("  ensures /* ", StringComparison.Ordinal) then
            owner, int (line.Substring("  ensures /* ".Length).Split(' ')[0])
        else
            owner, 0)
    |> Array.tail

type private Problem = { Owner: string; Promise: int; Text: string }

/// An error about a promise names the line of the promise after it.
let private problemsIn (program: string) (said: string) =
    let places = places program
    let at (line: string) = places[int line - 1]
    let error = @"Rules\.dfy\((\d+),\d+\): (?:Error|Verification (?:out of resource|inconclusive)[^:\n]*)(?:: )?(.*)"
    let promise = @"(?:\n.*Rules\.dfy\((\d+),\d+\): Related location: this is the postcondition.*)?"
    Regex.Matches(said, error + promise)
    |> Seq.map (fun found -> {
        Owner = fst (at found.Groups[1].Value)
        Promise = if found.Groups[3].Success then snd (at found.Groups[3].Value) else 0
        Text = found.Groups[2].Value
    })
    |> List.ofSeq

/// `write` gives the program for a wish, which begins with `dafny`, and `dafny` what Dafny says of it.
///
/// A function without rules that Dafny refuses may fault, and is asked about again as one that is only called where it
/// doesn't. A promise that Dafny doesn't prove is taken out, as others may rest on it. Dafny can't read everything that
/// Elm can: what it can't read is left out.
let ask (write: string -> string) (dafny: string -> string) : Answer =
    let rec again round (partial: string list) (without: Set<string>) =
        let program = write (String.Join(" ", "dafny" :: partial @ List.ofSeq without))
        let parts, leftOut = partsOf program
        let said = dafny program
        let isRead = said.Contains "program verifier finished"
        if not isRead && not (said.Contains "resolution/type errors detected") then
            failwith $"Dafny gave no answer. It comes with `dotnet tool restore`.\n{said}"
        let problems = problemsIn program said
        let refused = problems |> List.groupBy _.Owner |> Map.ofList
        if not isRead then
            let unread = [ for name in refused.Keys -> name + "/0" ] |> Set.ofList
            if Set.isSubset unread without then failwith $"Dafny can't read the program.\n{said}"
            again (round + 1) partial (Set.union without unread)
        else
            let mayFault = [
                for name in refused.Keys do
                    if
                        name <> "" && not (isLemma name) && parts[name].Rules = 0 && not (List.contains name partial)
                    then
                        name
            ]
            let broken =
                Set.ofList [
                    for KeyValue(name, found) in refused do
                        if found |> List.forall (fun problem -> problem.Promise > 0) then
                            for problem in found -> $"{name}/{problem.Promise}"
                ]
            if not mayFault.IsEmpty then
                again (round + 1) (partial @ mayFault) without
            elif not broken.IsEmpty then
                again (round + 1) partial (Set.union without broken)
            else
                {
                    Program = program
                    Parts = parts
                    Refused = refused |> Map.map (fun _ found -> found |> List.map _.Text |> List.distinct)
                    Partial = partial
                    Without = without
                    LeftOut = leftOut
                    Rounds = round
                }
    again 1 [] Set.empty

/// The functions that stand with everything that they call. A lemma can still be wrong, as nothing rests on it.
let standing (answer: Answer) =
    let rec without (found: Set<string>) =
        let next =
            found
            |> Set.filter (fun name ->
                answer.Parts[name].Uses |> List.forall (fun used -> used = name || found.Contains used))
        if next = found then found else without next
    answer.Parts.Keys |> Seq.filter (fun name -> not (answer.Refused.ContainsKey name)) |> Set.ofSeq |> without

/// The functions whose rules are all proved, with those of everything that they call.
let proved (answer: Answer) =
    let keepsAll name =
        answer.Without |> Seq.exists (fun promise -> promise.StartsWith(name + "/", StringComparison.Ordinal)) |> not
    standing answer |> Set.filter (fun name -> not (answer.Refused.ContainsKey(name + lemma)) && keepsAll name)
