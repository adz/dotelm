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
open DotElm.TwoProvers
open DotElm.TwoProvers.Asking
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
        said
    finally
        folder.Delete true

let private ask (sources: SourceFile list) : Answer = Asking.ask (said own sources) (dafny [])

let private proved (answer: Answer) =
    Asking.proved answer |> Seq.filter (fun name -> answer.Parts[name].Rules > 0) |> List.ofSeq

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
    Assert.Equal(81, rulesIn answer (proved answer))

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
    Assert.Equal<string list>([ "Small_kept" ], proved answer)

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
    let proved = Asking.proved answer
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
    let refused = List.ofSeq answer.Refused.Keys
    Assert.Equal<string list>([ "SumRules_falseAny"; "SumRules_falseAny_holds"; "Sums_far" ], refused)

/// What these functions promise and require, each wrong in its own way. `expected-answers.txt` has the answers of the
/// prover here: Q002 is a rule that fails in the compiled program. A rule about `==` for any type is left out.
[<Theory>]
[<InlineData("attacks", "Score_score", "")>]
[<InlineData("attacks2", "Attacks_positive Attacks_treeTrue Attacks_trueOnPath Score_score", "")>]
[<InlineData("attacks3", "Bump_bump Bump_halves Bump_plain Laws_plainStaysSmall", "")>]
[<InlineData("attacks3-poly", "", "First_same")>]
[<InlineData("attacks4", "Hidden_bump", "")>]
[<InlineData("attacks5", "Sly_small", "Sly_goodSame")>]
[<InlineData("vacuous", "CounterChecks_doubleAdds CounterChecks_reflexive Counter_clamp Counter_double", "")>]
let ``Dafny refuses the rules that are there to trick a prover`` (project: string) (right: string) (leftOut: string) =
    let folder = "tests/DotElm.Tests/fixtures/answers/" + project
    let answer = ask (Edits.sourcesOf folder)
    Assert.Equal(leftOut, String.Join(" ", answer.LeftOut.Keys))
    let proved = proved answer
    Assert.Equal<string list>(List.ofArray (right.Split(' ', StringSplitOptions.RemoveEmptyEntries)), proved)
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
let ``nothing is proved of a type that Dafny knows nothing of`` () =
    let answer = ask [ source "Types" types ]
    Assert.Equal<string list>([ "Types_rose" ], proved answer)
    Assert.Equal<(string * string) list>(
        [
            "Types_anyOrder", "its rules are for every comparable value"
            "Types_endless", "Endless is not written out, because no first value of it is found"
            "Types_functions", "functions can't be compared"
        ],
        Map.toList answer.LeftOut
    )

[<Fact>]
let ``what can't be written out is named, and no rule that needs it is told`` () =
    let text =
        """module Names exposing (agrees, double, matters, shout)


isNamed : { item | name : Int } -> Bool
isNamed item =
    item.name /= 0


isListed : Int -> Bool
isListed number =
    number > 0 && isNamed { name = 1 }


agrees : Int -> Bool
agrees number =
    ensures result == isListed number
    isListed number


shout : { item | name : Int } -> Bool
shout item =
    ensures result == isNamed item
    isNamed item


matters : Int -> Bool
matters number =
    ensures result || number <= 0
    number > 0 || isNamed { name = 1 }


double : Int -> Int
double number =
    requires number > 0 && number < 100
    ensures result > number
    number * 2
"""
    let reason = "a function for every record with some fields is not written out yet"
    let answer = ask [ source "Names" text ]
    Assert.Equal<string list>([ "Names_double" ], proved answer)
    Assert.Equal<(string * string) list>(
        [
            "Names_agrees", "it needs Names.isListed"
            "Names_isListed", "it needs Names.isNamed"
            "Names_isNamed", reason
            "Names_matters", "it needs Names.isNamed"
            "Names_shout", reason
        ],
        Map.toList answer.LeftOut
    )

let private values =
    """module Values exposing (..)

import Dict exposing (Dict)


type alias Place =
    { name : String, at : ( Int, Int ) }


type alias Box item =
    { item : item, more : List item }


move : Int -> Place -> Place
move step place =
    requires step >= 0 && step < 100 && Tuple.first place.at >= 0 && Tuple.first place.at < 100
    { place | at = ( Tuple.first place.at + step, Tuple.second place.at ) }


firstOf : comparable -> comparable -> comparable
firstOf first second =
    if first < second then
        first

    else
        second


trueMoves : Bool
trueMoves =
    move 2 { name = "a", at = ( 1, 5 ) } == { at = ( 3, 5 ), name = "a" }


trueKeepsName : Place -> Bool
trueKeepsName place =
    { place | at = ( 0, 0 ) }.name == place.name


trueBoxes : Box Int -> Bool
trueBoxes box =
    { box | item = 1 }.more == box.more


trueTexts : Bool
trueTexts =
    "a" ++ "b" == "ab" && "é" /= "e" && String.length "a🙂" == 3 && "" == String.append "" ""


trueJoins : String -> Bool
trueJoins text =
    "" ++ text == text


trueCharacters : Char -> Bool
trueCharacters letter =
    letter /= 'a' || letter == '\u{0061}'


trueOrders : Bool
trueOrders =
    firstOf 2 1 == 1


trueSameCall : Float -> Float -> Bool
trueSameCall first second =
    first + second /= 3 || True


falseNameStays : Place -> Bool
falseNameStays place =
    { place | name = "a" } == place


falseFieldsAreSwapped : Int -> Int -> Bool
falseFieldsAreSwapped first second =
    { one = first, two = second } == { one = second, two = first }


falseTexts : String -> Bool
falseTexts text =
    text ++ "a" == "a" ++ text


falseLength : String -> Bool
falseLength text =
    String.length text < 5


falseUnits : Bool
falseUnits =
    String.length "🙂" == 1


falseFloatIsItself : Float -> Bool
falseFloatIsItself number =
    number == number


falseFloatInRecord : Float -> Bool
falseFloatInRecord number =
    { number = number } == { number = number }


falseFloatInCase : Maybe Float -> Bool
falseFloatInCase number =
    number == number


falseFloatsAdd : Float -> Bool
falseFloatsAdd number =
    number + 1 > number


falseTextOrder : Bool
falseTextOrder =
    firstOf "b" "a" == "b"


falseDicts : Dict Int Int -> Dict Int Int -> Bool
falseDicts first second =
    first == second
"""

[<Fact>]
let ``records, texts and numbers with a point are those of Elm`` () =
    let sources = [ Libraries.rules "Values" values ]
    let answer = ask sources
    let proved = Asking.proved answer
    let named = [
        for part in answer.Parts.Keys do
            if
                part.StartsWith("Values_true", StringComparison.Ordinal)
                || part.StartsWith("Values_false", StringComparison.Ordinal)
            then
                part
    ]
    Assert.Equal(19, named.Length)
    for part in named do
        Assert.True((proved.Contains part = part.StartsWith("Values_true", StringComparison.Ordinal)), part)

let private joined =
    """module Joined exposing (..)


next : Int -> Int
next number =
    requires number >= 0 && number < 1000
    ensures result == number + 1
    number + 1


double : Int -> Int
double number =
    if number > 1000 || number < 0 then
        0

    else
        number * 2


trueFoldKeeps : List Int -> Bool
trueFoldKeeps values =
    List.foldl (\_ count -> count) 7 values == 7


trueFoldCopies : List Int -> Bool
trueFoldCopies values =
    List.foldr (::) [] values == values


trueBothMaps : List Int -> Bool
trueBothMaps values =
    (List.map double >> List.map double) values == List.map (double >> double) values


trueIsWithin : Int -> Bool
trueIsWithin number =
    number < 0 || number > 900 || (next >> next) number == number + 2


trueOrder : (Int -> Int) -> (Int -> Int) -> (Int -> Int) -> Int -> Bool
trueOrder first second third number =
    (first >> second >> third) number == (third << second << first) number


falseIsWithin : Int -> Bool
falseIsWithin number =
    number < 0 || number > 999 || (next >> next) number == number + 2


falseOrder : Int -> Bool
falseOrder number =
    (double >> max 7) number == (max 7 >> double) number


falseMost : List Int -> Bool
falseMost values =
    List.foldl max 0 values < 1000


falseFoldCopies : List Int -> Bool
falseFoldCopies values =
    List.foldl (::) [] values == values
"""

[<Fact>]
let ``folds go through a list, and functions joined with >> run one after the other`` () =
    let answer = ask [ Libraries.rules "Joined" joined ]
    let expected = [ "FoldCopies"; "BothMaps"; "FoldKeeps"; "IsWithin"; "Order" ]
    Assert.Equal<string list>(
        "Joined_next" :: (expected |> List.map (fun name -> "Joined_true" + name) |> List.sort) |> List.sort,
        proved answer
    )
    Assert.Empty answer.LeftOut

let private ruled =
    """module Ruled exposing (Even, broken, double, half, lent, next, same, tooFar, weak, widened)


type Even =
    invariant (Even number) -> modBy 2 number == 0
    | Even Int


type alias Line =
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Plain =
    { name : String, count : Int }


half : Even -> Int
half (Even number) =
    ensures result * 2 == number || number < 0
    number // 2


double : Int -> Even
double number =
    requires number > 0 && number < 100
    Even (number * 2)


{-| The next number is odd. -}
next : Even -> Even
next (Even number) =
    Even (modBy 100 number + 1)


{-| The rules of `==` for any type are not those of numbers with a point. -}
same : item -> item -> Bool
same first second =
    ensures result || first /= second
    first == second


counted : List Line -> Int
counted lines =
    ensures result >= 0
    List.foldl (\line most -> max line.count most) 0 lines


lent : List Plain -> List Line
lent lines =
    lines |> List.filter (\line -> line.count >= 1)


tooFar : Line -> Line
tooFar line =
    { line | count = line.count // 2 }


broken : List Line
broken =
    List.map (\count -> { name = "", count = count }) [ 1, 0 ]


widened : List Line -> List Plain
widened lines =
    ensures result == lines
    lines


weak : Plain -> Int
weak line =
    counted [ line ]
"""

[<Fact>]
let ``a type with rules has only values that keep them, in every place where its name is`` () =
    let answer = ask [ source "Ruled" ruled ]
    Assert.Equal<string list>([ "Ruled_double"; "Ruled_half"; "Ruled_widened" ], proved answer)
    for name in [ "broken"; "lent"; "next"; "tooFar"; "weak" ] do
        Assert.True(answer.Refused.ContainsKey("Ruled_" + name), name)

/// Each of these files has functions that hand on a value without its rules, in all the ways that were thought of.
/// Their names begin with `wrong`, and those of the others with `right`.
[<Theory>]
[<InlineData("Flags", "")>]
[<InlineData("Shares Shared Carriers", "")>]
// It gives a record of which nobody asks that it keeps a rule.
[<InlineData("Reading", "Reading_wrongPlain")>]
let ``Dafny lets no value through without its rules`` (files: string) (harmless: string) =
    let folder = Path.Combine(root, "tests", "DotElm.Tests", "fixtures", "kept")
    let names = files.Split ' ' |> List.ofArray
    let answer = ask [ for name in names -> source name (File.ReadAllText(Path.Combine(folder, name + ".elm"))) ]
    let starting (word: string) =
        answer.Parts.Keys |> Seq.filter _.StartsWith(names.Head + "_" + word, StringComparison.Ordinal) |> List.ofSeq
    let standing = Asking.standing answer
    Assert.Equal(harmless, starting "wrong" |> List.filter standing.Contains |> String.concat " ")
    Assert.Empty(starting "right" |> List.filter (standing.Contains >> not))
    Assert.NotEmpty(starting "right")

[<Fact>]
let ``the same source gives the same program`` () =
    let program () = said own (duplicates id) "dafny"
    Assert.Equal(program (), program ())
