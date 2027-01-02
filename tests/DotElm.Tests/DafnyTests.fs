/// The rules of a project as the compiler writes them out for Dafny, and what Dafny says of them. Nothing else uses
/// this yet: it shows how far Dafny gets with what comes out of Core, and it is a second opinion on the prover.
module DotElm.Tests.DafnyTests

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

/// What Dafny writes about a file. Its effort is counted in steps of z3, so a slow computer gives the same answers.
let private dafny (options: string list) (program: string) : string =
    let folder = Directory.CreateTempSubdirectory "dotelm-dafny-"
    try
        let path = Path.Combine(folder.FullName, "Rules.dfy")
        File.WriteAllText(path, program)
        let start = ProcessStartInfo("dotnet", RedirectStandardOutput = true, WorkingDirectory = root)
        let solver = Solver.findZ3 (TestSurroundings.current ()).Z3
        for argument in
            [
                "dafny"
                "verify"
                "--solver-path"
                solver
                "--resource-limit"
                "20000000"
                "--show-snippets:false"
                "--allow-warnings"
                yield! options
                path
            ] do
            start.ArgumentList.Add argument
        use running = Process.Start start
        let said = running.StandardOutput.ReadToEnd()
        running.WaitForExit()
        if not (said.Contains "program verifier finished") then
            failwith $"Dafny gave no answer. It comes with `dotnet tool restore`.\n{said}"
        said
    finally
        folder.Delete true

/// A function with how many rules it has, and what it calls.
type private Part = { Rules: int; Uses: string list }

type private Answer = {
    Program: string
    Parts: Map<string, Part>
    /// What Dafny has against a function.
    Refused: Map<string, string>
    /// The functions that may fault, which are only called where they don't.
    Partial: string list
    LeftOut: Map<string, string>
}

let private partsOf (program: string) =
    let lines = program.Split '\n' |> List.ofArray
    let named (mark: string) =
        lines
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

/// The function that each line is in.
let private owners (program: string) =
    (None, program.Split '\n')
    ||> Array.scan (fun owner line ->
        if line.StartsWith("// part ", StringComparison.Ordinal) then
            Some(line.Substring(8).Split(" | ")[0])
        else
            owner)
    |> Array.tail

/// Asks again while there are functions without rules that Dafny refuses: these may fault.
let private ask (sources: SourceFile list) : Answer =
    let rec again (partial: string list) =
        let program = said own sources (String.Join(" ", "dafny" :: partial))
        let parts, leftOut = partsOf program
        let owners = owners program
        let refused =
            Regex.Matches(dafny [] program, @"Rules\.dfy\((\d+),\d+\): Error: (.*)")
            |> Seq.choose (fun found ->
                owners[int found.Groups[1].Value - 1] |> Option.map (fun owner -> owner, found.Groups[2].Value))
            |> Map.ofSeq
        let found =
            refused.Keys
            |> Seq.filter (fun name -> parts[name].Rules = 0 && not (List.contains name partial))
            |> List.ofSeq
        if found.IsEmpty then
            { Program = program; Parts = parts; Refused = refused; Partial = partial; LeftOut = leftOut }
        else
            again (partial @ found)
    again []

/// The functions whose rules are all proved, with those of everything that they call.
let private provedIn (answer: Answer) =
    let rec without (proved: Set<string>) =
        let next =
            proved
            |> Set.filter (fun name ->
                answer.Parts[name].Uses |> List.forall (fun used -> used = name || proved.Contains used))
        if next = proved then proved else without next
    answer.Parts.Keys |> Seq.filter (fun name -> not (answer.Refused.ContainsKey name)) |> Set.ofSeq |> without

let private rulesIn (answer: Answer) (names: string seq) = names |> Seq.sumBy (fun name -> answer.Parts[name].Rules)

let private duplicates (change: string -> string) =
    let folder = Path.Combine(root, "examples", "duplicates")
    [
        for part in [ "src"; "checks" ] do
            for path in Directory.GetFiles(Path.Combine(folder, part), "*.elm") |> Array.sort do
                let name = Path.GetFileNameWithoutExtension path
                { source name (change (File.ReadAllText path)) with Path = part + "/" + name + ".elm" }
    ]

[<Fact>]
let ``Dafny proves every rule of the example that finds duplicates, and nothing is added by hand`` () =
    let answer = ask (duplicates id)
    Assert.Empty answer.LeftOut
    Assert.Empty answer.Partial
    Assert.Empty answer.Refused
    // As many as the prover here has answers.
    Assert.Equal(81, rulesIn answer (provedIn answer))

[<Fact>]
let ``Dafny refuses a wrong bound, and shows a number that is too large`` () =
    let answer =
        ask (
            duplicates
                _.Replace("if List.all (Table.isWithin 65536) values", "if List.all (Table.isWithin 65700) values")
        )
    Assert.Equal<string list>([ "Duplicates_hasDuplicate" ], List.ofSeq answer.Refused.Keys)
    let shown = dafny [ "--extract-counterexample"; "--filter-symbol"; "hasDuplicate" ] answer.Program
    let numbers = Regex.Matches(shown, @"\b6\d{4}\b") |> Seq.map (fun found -> int found.Value)
    Assert.True(numbers |> Seq.exists (fun number -> number >= 65536 && number < 65700), shown)

[<Fact>]
let ``Dafny refuses a promise that only its own calls keep`` () =
    let text =
        """module Small exposing (kept, never, other)


never : List Int -> Bool
never values =
    ensures False
    case values of
        [] ->
            True

        _ :: later ->
            never later


other : Int -> List Int -> Int
other count values =
    ensures result == count
    case values of
        [] ->
            count

        value :: later ->
            if value == 77777 then
                other 5 later

            else
                other count later


kept : Int -> List Int -> Int
kept count values =
    ensures result == count
    case values of
        [] ->
            count

        _ :: later ->
            kept count later
"""
    let answer = ask [ source "Small" text ]
    Assert.Equal<string list>([ "Small_kept" ], provedIn answer |> List.ofSeq)

let private numbers =
    """module Numbers exposing (..)


trueDivides : Bool
trueDivides =
    (-7 // 2 == -3) && (7 // -2 == -3) && (-7 // -2 == 3) && (-6 // 2 == -3) && (5 // 0 == 0)


trueModBy : Bool
trueModBy =
    (modBy 4 -5 == 3) && (modBy -4 5 == -3) && (modBy -4 -5 == -1) && (modBy 4 -8 == 0) && (modBy -4 8 == 0)


trueRemainder : Bool
trueRemainder =
    (remainderBy 4 -5 == -1) && (remainderBy -4 5 == 1) && (remainderBy -4 -5 == -1) && (remainderBy 4 -8 == 0)


trueHalves : Int -> Bool
trueHalves number =
    number // 2 * 2 + remainderBy 2 number == number


trueModStays : Int -> Bool
trueModStays number =
    modBy 10 number >= 0 && modBy 10 number < 10


trueAdds : Int -> Bool
trueAdds number =
    number == 9223372036854775807 || number + 1 > number


falseAdds : Int -> Bool
falseAdds number =
    number + 1 > number


falseNegates : Int -> Bool
falseNegates number =
    -number == 0 - number


falseMultiplies : Int -> Bool
falseMultiplies number =
    number * 2 // 2 == number


falseDividesByAny : Int -> Int -> Bool
falseDividesByAny number divisor =
    number // divisor == number // divisor


falseModByAny : Int -> Int -> Bool
falseModByAny number divisor =
    modBy divisor number == modBy divisor number


falseDividesDown : Bool
falseDividesDown =
    -7 // 2 == -4


falseRemainderStays : Int -> Bool
falseRemainderStays number =
    remainderBy 10 number >= 0
"""

[<Fact>]
let ``numbers are those of Elm in 64 bits`` () =
    let sources = [ Libraries.rules "Numbers" numbers ]
    let answer = ask sources
    let report = Proofs.run sources
    let proved = provedIn answer
    Assert.Equal(13, answer.Parts.Count)
    for part in answer.Parts.Keys do
        let name = part.Replace("Numbers_", "")
        Assert.True((proved.Contains part = name.StartsWith "true"), name)
        // What is wrong fails in the compiled program too.
        Assert.True(
            (name.StartsWith "false" = (Proofs.verdict report name = Checks.Verdict.Refuted)),
            Checks.text report
        )

[<Fact>]
let ``a function that may fault is only called where it does not`` () =
    let text =
        """module Sums exposing (add, far, near, total)


add : Int -> Int -> Int
add first second =
    first + second


near : Int -> Int
near number =
    requires number > 0 && number < 100
    ensures result > number
    add number 1


far : Int -> Int
far number =
    ensures result > number
    add number 1


total : List Int -> Int
total values =
    case values of
        [] ->
            0

        first :: later ->
            add first (total later)
"""
    let rules =
        """module SumRules exposing (falseAny, trueShort)

import Sums exposing (total)


trueShort : Bool
trueShort =
    total [ 1, 2, 3 ] == 6


falseAny : List Int -> Bool
falseAny values =
    total values == total values
"""
    let answer = ask [ source "Sums" text; Libraries.rules "SumRules" rules ]
    Assert.Equal<string list>([ "Sums_add"; "Sums_total" ], List.sort answer.Partial)
    Assert.Equal<string list>([ "SumRules_falseAny"; "Sums_far" ], List.ofSeq answer.Refused.Keys)

/// What these functions promise and require, each wrong in its own way. `expected-answers.txt` has the answers of the
/// prover here: Q002 is a rule that fails in the compiled program. A type with an invariant is left out.
[<Theory>]
[<InlineData("attacks", "Score_score", "")>]
[<InlineData("attacks2", "Attacks_positive Attacks_treeTrue Attacks_trueOnPath Score_score", "")>]
[<InlineData("attacks3", "Bump_bump Bump_halves Bump_plain Laws_plainStaysSmall", "Bump_make")>]
[<InlineData("attacks3-poly", "First_same", "")>]
[<InlineData("attacks4", "Hidden_bump", "")>]
[<InlineData("attacks5", "Sly_goodSame Sly_small", "Sly_badMake Sly_badStep Sly_goodStep")>]
[<InlineData("vacuous", "CounterChecks_doubleAdds CounterChecks_reflexive Counter_clamp Counter_double", "")>]
let ``Dafny refuses the rules that are there to trick a prover`` (project: string) (right: string) (leftOut: string) =
    let folder = "tests/DotElm.Tests/fixtures/answers/" + project
    let answer = ask (Edits.sourcesOf folder)
    Assert.Equal(leftOut, String.Join(" ", answer.LeftOut.Keys))
    let proved = provedIn answer |> Seq.filter (fun name -> answer.Parts[name].Rules > 0) |> List.ofSeq
    Assert.Equal<string list>(List.ofArray (right.Split ' '), proved)
    for line in File.ReadAllLines(Path.Combine(root, folder, "expected-answers.txt")) do
        if line.StartsWith "Q002 " then
            let name = "_" + line.Substring(5).Split('/')[0]
            Assert.True(proved |> List.forall (fun part -> not (part.EndsWith(name, StringComparison.Ordinal))), line)

let private types =
    """module Types exposing (..)


type Name
    = Name String


type Endless
    = Endless Endless


type Rose
    = Rose Int (List Rose)


texts : String -> String -> Bool
texts first second =
    ensures result
    first == second


characters : Char -> Char -> Bool
characters first second =
    ensures result
    first == second


floats : Float -> Float -> Bool
floats first second =
    ensures result
    first == second


names : Name -> Name -> Bool
names first second =
    ensures result
    first == second


endless : Endless -> Bool
endless _ =
    ensures False
    True


functions : (Int -> Int) -> Bool
functions given =
    ensures result
    given == given


anyOrder : comparable -> comparable -> Bool
anyOrder first second =
    ensures result || second <= first
    first < second


rose : Rose -> Int
rose (Rose number _) =
    ensures result == number
    number
"""
/// With a type of one value for it, all of its values would be equal.
[<Fact>]
let ``a type that Dafny would know nothing of is not written out`` () =
    let answer = ask [ source "Types" types ]
    Assert.Equal<string list>([ "Types_rose" ], provedIn answer |> List.ofSeq)
    Assert.Equal<(string * string) list>(
        [
            "Types_anyOrder", "its rules are for every number or comparable value, and only Int is written out"
            "Types_characters", "characters are not written out yet"
            "Types_endless", "Endless is not written out, because no first value of it is found"
            "Types_floats", "Float is not written out yet"
            "Types_functions", "functions can't be compared"
            "Types_names", "texts are not written out yet"
            "Types_texts", "texts are not written out yet"
        ],
        Map.toList answer.LeftOut
    )

[<Fact>]
let ``what can't be written out is named, and no rule that needs it is told`` () =
    let text =
        """module Names exposing (agrees, double, matters, shout)


isNamed : String -> Bool
isNamed name =
    name /= ""


isListed : Int -> Bool
isListed number =
    number > 0 && isNamed "a"


agrees : Int -> Bool
agrees number =
    ensures result == isListed number
    isListed number


shout : String -> Bool
shout name =
    ensures result == isNamed name
    isNamed name


matters : Int -> Bool
matters number =
    ensures result || number <= 0
    number > 0 || isNamed "a"


double : Int -> Int
double number =
    requires number > 0 && number < 100
    ensures result > number
    number * 2
"""
    let answer = ask [ source "Names" text ]
    Assert.Equal<string list>([ "Names_double" ], provedIn answer |> List.ofSeq)
    Assert.Equal<(string * string) list>(
        [
            "Names_agrees", "it needs Names.isListed"
            "Names_isListed", "texts are not written out yet"
            "Names_matters", "texts are not written out yet"
            "Names_shout", "texts are not written out yet"
        ],
        Map.toList answer.LeftOut
    )

[<Fact>]
let ``the same source gives the same program`` () =
    let program () = said own (duplicates id) "dafny"
    Assert.Equal(program (), program ())
