/// What a proof reads in place of elm/core's faster code for lists, and the rules about lists that this is there for.
module DotElm.Tests.PlainListsTests

open System
open DotElm.Cli
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

/// Each says what a function gives for an empty list, and for a first item and the rest. Together they say all that it
/// does, so a function that runs and keeps them is the one that the proof reads. Of `foldr` that is enough with `::`: a
/// function for every type can't know which one it is given. `take` counts down, and a proof doesn't see that this
/// never goes below the smallest Int, so what is said of it is about the first items.
let private equations =
    """module Equations exposing (..)


foldrEmpty : Int -> Bool
foldrEmpty start =
    List.foldr (+) start [] == start


foldrMore : List Int -> Int -> List Int -> Bool
foldrMore start first rest =
    List.foldr (::) start (first :: rest) == (first :: List.foldr (::) start rest)


appendEmpty : List Int -> Bool
appendEmpty right =
    ([] ++ right) == right && List.append [] right == right


appendMore : Int -> List Int -> List Int -> Bool
appendMore first rest right =
    ((first :: rest) ++ right)
        == (first :: (rest ++ right))
        && List.append (first :: rest) right
        == (first :: List.append rest right)


takeNone : Int -> List Int -> Bool
takeNone count items =
    count > 0 || List.take count items == []


takeEmpty : Int -> Bool
takeEmpty count =
    List.isEmpty (List.take count [])


takeMore : Int -> Int -> Int -> List Int -> Bool
takeMore count first second rest =
    count
        <= 0
        || count
        > 2
        || List.take count (first :: second :: rest)
        == (if count == 1 then
                [ first ]

            else
                [ first, second ]
           )


takeShort : Int -> Int -> Int -> Int -> Bool
takeShort count first second third =
    List.take count [ first, second, third ]
        == (if count <= 0 then
                []

            else if count == 1 then
                [ first ]

            else if count == 2 then
                [ first, second ]

            else
                [ first, second, third ]
           )
"""

/// A rule about lists, what makes it provable, and a wrong version of it. The proof is by induction, as in the lemmas
/// of Dafny's standard library: `later` is the rest of the list, for which the rule is known.
type private Law = { Name: string; Takes: (string * string) list; Says: string; Wrong: string; Step: string }

let private items = "List Int"

let private laws = [
    for name, takes, says, wrong, step in
        [
            "appendGroups",
            [ "a", items; "b", items; "c", items ],
            "((a ++ b) ++ c) == (a ++ (b ++ c))",
            "((a ++ b) ++ c) == (a ++ (c ++ b))",
            "appendGroups later b c"

            "appendEmpty", [ "a", items ], "(a ++ []) == a", "(a ++ []) == []", "appendEmpty later"

            "lastOfAppend",
            [ "a", items; "item", "Int" ],
            "last (a ++ [ item ]) == Just item",
            "last (a ++ [ item ]) == Nothing",
            "lastOfAppend later item"

            "takeAndDrop",
            [ "count", "Int"; "a", items ],
            "(List.take count a ++ List.drop count a) == a",
            "(List.take count a ++ List.drop (count + 1) a) == a",
            "(count <= 0 || takeAndDrop (count - 1) later)"

            "takeOfTake",
            [ "less", "Int"; "more", "Int"; "a", items ],
            "less > more || List.take less (List.take more a) == List.take less a",
            "List.take less (List.take more a) == List.take less a",
            "(less <= 0 || more <= 0 || takeOfTake (less - 1) (more - 1) later)"

            "memberOfAppend",
            [ "item", "Int"; "a", items; "b", items ],
            "List.member item (a ++ b) == (List.member item a || List.member item b)",
            "List.member item (a ++ b) == (List.member item a && List.member item b)",
            "memberOfAppend item later b"

            "uniqueOfAppend",
            [ "a", items; "b", items ],
            "not (isUnique a && isUnique b && isApart a b) || isUnique (a ++ b)",
            "not (isUnique a && isUnique b) || isUnique (a ++ b)",
            "memberOfAppend first later b && uniqueOfAppend later b"

            "uniqueParts",
            [ "a", items; "b", items ],
            "not (isUnique (a ++ b)) || (isUnique a && isUnique b && isApart a b)",
            "isUnique (a ++ b) || not (isUnique a && isUnique b)",
            "memberOfAppend first later b && uniqueParts later b"

            "joinedOfAppend",
            [ "a", "List (List Int)"; "b", "List (List Int)" ],
            "joined (a ++ b) == (joined a ++ joined b)",
            "joined (a ++ b) == (joined b ++ joined a)",
            "joinedOfAppend later b && appendGroups first (joined later) (joined b)"

            "mapOfAppend",
            [ "a", items; "b", items ],
            "List.map third (a ++ b) == (List.map third a ++ List.map third b)",
            "List.map third (a ++ b) == (List.map third a ++ b)",
            "mapOfAppend later b"

            "filterOfAppend",
            [ "a", items; "b", items ],
            "List.filter isSmall (a ++ b) == (List.filter isSmall a ++ List.filter isSmall b)",
            "List.filter isSmall (a ++ b) == (a ++ List.filter isSmall b)",
            "filterOfAppend later b"

            "foldlOfAppend",
            [ "start", "Int"; "a", items; "b", items ],
            "List.foldl step start (a ++ b) == List.foldl step (List.foldl step start a) b",
            "List.foldl step start (a ++ b) == List.foldl step (List.foldl step start b) b",
            "foldlOfAppend (step first start) later b"

            "foldrOfAppend",
            [ "a", items; "b", items ],
            "List.foldr step 0 (a ++ b) == List.foldr step (List.foldr step 0 b) a",
            "List.foldr step 0 (a ++ b) == List.foldr step (List.foldr step 1 b) a",
            "foldrOfAppend later b"

            "foldlIsLoop",
            [ "start", "Int"; "a", items ],
            "List.foldl step start a == repeatedly start a",
            "List.foldl step start a == repeatedly (start + 1) a",
            "foldlIsLoop (step first start) later"

            "foldlStaysIn",
            [ "start", "Int"; "a", items ],
            "not (0 <= start && start < 1000) || List.foldl step start a < 1000",
            "not (0 <= start && start < 1000) || List.foldl step start a < 999",
            "foldlStaysIn (step first start) later"

            "allOfAppend",
            [ "a", items; "b", items ],
            "List.all isSmall (a ++ b) == (List.all isSmall a && List.all isSmall b)",
            "List.all isSmall (a ++ b) == (List.all isSmall a || List.all isSmall b)",
            "allOfAppend later b"

            "allOfFilter",
            [ "a", items ],
            "List.all isSmall (List.filter isSmall a)",
            "List.all isSmall (List.filter (isSmall >> not) a)",
            "allOfFilter later"

            "mapThen",
            [ "a", items ],
            "List.map (third >> third) a == List.map third (List.map third a)",
            "List.map (third >> third) a == List.map third a",
            "mapThen later"

            "sumOfAppend",
            [ "a", items; "b", items ],
            "summed (a ++ b) == modBy 1000 (summed a + summed b)",
            "summed (a ++ b) == modBy 1000 (summed a + summed b + 1)",
            "sumOfAppend later b"
        ] -> { Name = name; Takes = takes; Says = says; Wrong = wrong; Step = step }
]

let private used =
    """

isSmall : Int -> Bool
isSmall number =
    number < 100


third : Int -> Int
third number =
    number // 3


step : Int -> Int -> Int
step item total =
    modBy 1000 (modBy 1000 item + modBy 1000 total)


last : List Int -> Maybe Int
last items =
    case items of
        [] ->
            Nothing

        [ item ] ->
            Just item

        _ :: later ->
            last later


joined : List (List Int) -> List Int
joined lists =
    case lists of
        [] ->
            []

        first :: later ->
            first ++ joined later


isUnique : List Int -> Bool
isUnique items =
    case items of
        [] ->
            True

        first :: later ->
            not (List.member first later) && isUnique later


isApart : List Int -> List Int -> Bool
isApart left right =
    List.all (\item -> not (List.member item right)) left


repeatedly : Int -> List Int -> Int
repeatedly start items =
    case items of
        [] ->
            start

        first :: later ->
            repeatedly (step first start) later


summed : List Int -> Int
summed items =
    case items of
        [] ->
            0

        first :: later ->
            step first (summed later)
"""

/// The laws as functions that promise them, and with `isWrong` the wrong versions beside them. The steps of those call
/// the right ones.
let private written isWrong =
    let one isWrong law =
        let names = law.Takes |> List.map fst
        let kinds = law.Takes |> List.map snd
        let name =
            if isWrong then "wrong" + law.Name.Substring(0, 1).ToUpperInvariant() + law.Name.Substring 1 else law.Name
        let list = law.Takes |> List.find (fun (_, kind) -> kind.StartsWith "List") |> fst
        let step = if isWrong then law.Step.Replace(law.Name + " ", name + " ") else law.Step
        $"\n\n{name} : "
        + String.Join(" -> ", kinds)
        + " -> Bool\n"
        + $"{name} "
        + String.Join(" ", names)
        + " =\n"
        + $"    ensures result && ({if isWrong then law.Wrong else law.Says})\n"
        + $"    case {list} of\n        [] ->\n            True\n\n        first :: later ->\n            {step}\n"
    let all = (laws |> List.map (one false)) @ (if isWrong then laws |> List.map (one true) else [])
    "module Laws exposing (..)\n" + used + String.Concat all

/// Two that the prover can't show yet. They add or subtract, and nothing tells it that this never faults on a list of
/// any length.
let private stillOpen = set [ "foldlOfAppend"; "takeOfTake" ]

[<Fact>]
let ``rules about joined lists and the functions of elm/core are proved, and wrong ones are not`` () =
    let report = Proofs.run [ source "Laws" (written true) ]
    let isProved name = Proofs.verdict report (name + "/ensures1") = Checks.Verdict.Proved
    for law in laws do
        Assert.True((isProved law.Name = not (stillOpen.Contains law.Name)), law.Name + "\n" + Checks.text report)
        let wrong = "wrong" + law.Name.Substring(0, 1).ToUpperInvariant() + law.Name.Substring 1
        Assert.True((not (isProved wrong)), wrong + "\n" + Checks.text report)

/// elm/core's `foldr` and `take` do otherwise beyond 500 and 1,000 items.
let private tries =
    """

{-| `drop` is elm/core's own in a proof, so a `take` that fits together with it is the right one. -}
takeDropped : Int -> Bool
takeDropped length =
    let
        whole =
            List.range 1 length
    in
    List.all
        (\count ->
            (List.length (List.take count whole) == clamp 0 length count)
                && (List.take count whole ++ List.drop count whole == whole)
        )
        [ -1, 0, 1, 2, 3, 4, 5, 999, 1000, 1001, 1002, 5002, 5003, 5004 ]


outcomes : List String
outcomes =
    let
        lengths =
            List.range 0 9 ++ [ 499, 500, 501, 502, 999, 1000, 1001, 1002, 1999, 2000, 2001, 2002, 2003, 2004, 5003 ]

        counts =
            List.range -2 9 ++ [ 999, 1000, 1001, 1002, 1003, 4001, 9000 ]

        listOf length =
            List.range 1 length |> List.map (\item -> modBy 7 (item * item) - item)

        each name holds values =
            if List.all holds values then
                name

            else
                name ++ " does not hold"
    in
    [ each "foldrEmpty" foldrEmpty counts
    , each "foldrMore" (\length -> foldrMore [ 1, 2 ] 7 (listOf length)) lengths
    , each "appendEmpty" (\length -> appendEmpty (listOf length)) lengths
    , each "appendMore"
        (\length -> [ 0, 1, 5, 2001 ] |> List.all (\other -> appendMore 7 (listOf length) (listOf other)))
        lengths
    , each "takeNone" (\length -> List.all (\count -> takeNone count (listOf length)) counts) lengths
    , each "takeEmpty" takeEmpty counts
    , each "takeMore" (\length -> List.all (\count -> takeMore count 7 8 (listOf length)) counts) lengths
    , each "takeShort" (\count -> takeShort count 7 8 9) counts
    , each "takeDropped" takeDropped lengths
    ]
"""

[<Fact>]
let ``what a proof reads of a list function is what runs`` () =
    let report = Proofs.run [ Libraries.rules "Equations" equations ]
    Assert.Equal(8, report.Answers.Length)
    for answer in report.Answers do
        Assert.True((answer.Verdict = Checks.Verdict.Proved), Checks.text report)
    let program = running [ source "Equations" (equations + tries) ]
    let value, _ = program.Value("Equations", "outcomes")
    Assert.Equal<string list>(
        "takeDropped" :: (report.Answers |> List.map _.Property.Name) |> List.sort,
        (value :?> DotElm.ElmList<string>).ToArray() |> List.ofArray |> List.sort
    )

[<Fact>]
let ``nothing is known of two texts that are joined`` () =
    let text =
        """module Texts exposing (..)


sameJoined : String -> String -> Bool
sameJoined first second =
    first ++ second == second ++ first


longer : String -> Bool
longer text =
    text ++ "," /= text
"""
    let report = Proofs.run [ Libraries.rules "Texts" text ]
    for answer in report.Answers do
        Assert.True((answer.Verdict <> Checks.Verdict.Proved), Checks.text report)
