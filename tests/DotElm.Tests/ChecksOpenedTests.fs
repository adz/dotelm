/// The trial prover: what it must never prove, and what it is there for.
module DotElm.Tests.ChecksOpenedTests

open System.Reflection
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private code =
    """module Bad exposing (append, below, count, down, endless, equalTo, first, isIn, last, sum, tag, without)


count : List Int -> Int
count items =
    ensures result >= 0
    case items of
        [] ->
            0

        _ :: rest ->
            1 + count rest


sum : List Int -> Int
sum items =
    ensures result == result
    case items of
        [] ->
            0

        x :: rest ->
            x + sum rest


below : List Int -> Int
below items =
    ensures result < 3
    case items of
        [] ->
            0

        _ :: rest ->
            if below rest < 2 then
                below rest + 1

            else
                3


append : List Int -> List Int -> List Int
append a b =
    ensures (result == []) == (a == [] && b == [])
    case a of
        [] ->
            b

        x :: rest ->
            x :: append rest b


endless : List Int -> Int
endless items =
    1 + endless (0 :: items)


down : Int -> Int
down n =
    if n <= 0 then
        0

    else
        down (n - 1)


first : List Int -> Int
first items =
    case items of
        [] ->
            0

        x :: _ ->
            x


last : List Int -> Int
last items =
    case items of
        [] ->
            0

        [ x ] ->
            x

        _ :: rest ->
            last rest


isIn : Int -> List Int -> Bool
isIn n items =
    case items of
        [] ->
            False

        x :: rest ->
            x == n || isIn n rest


without : Int -> List Int -> List Int
without n items =
    case items of
        [] ->
            []

        x :: rest ->
            if x == n then
                without n rest

            else
                x :: without n rest


equalTo : a -> a -> Bool
equalTo a b =
    a == b


tag : Int -> Int
tag n =
    modBy n 7
"""

let private rules =
    """module BadChecks exposing (..)

import Bad exposing (..)


falseAppendSwaps : List Int -> List Int -> Bool
falseAppendSwaps a b =
    append a b == append b a


falseLastIsFirst : List Int -> Bool
falseLastIsFirst items =
    last items == first items


falseEndless : List Int -> Bool
falseEndless items =
    endless items == endless items + 1


falseCountFits : List Int -> Bool
falseCountFits items =
    count items == count items


falseSumStays : Int -> List Int -> Bool
falseSumStays x items =
    sum (x :: items) - sum items == x


falseModulo : Int -> Bool
falseModulo n =
    tag n == tag n


falseIsInTail : Int -> List Int -> Bool
falseIsInTail n items =
    case items of
        [] ->
            True

        _ :: rest ->
            isIn n items == isIn n rest


trueDown : Int -> Bool
trueDown n =
    down n == 0


falseLong : List Int -> Bool
falseLong items =
    case items of
        _ :: _ :: _ :: _ :: _ :: _ :: _ :: _ ->
            False

        _ ->
            True


falseSumInList : Int -> List Int -> Bool
falseSumInList x items =
    let
        one =
            [ 3 - x ]
    in
    without x (append one items) == append (without x one) (without x items)


trueAppendNothing : List Int -> Bool
trueAppendNothing items =
    append items [] == items


trueAppendThrice : List Int -> List Int -> List Int -> Bool
trueAppendThrice a b c =
    append (append a b) c == append a (append b c)


trueIsInAppend : Int -> List Int -> List Int -> Bool
trueIsInAppend n a b =
    isIn n (append a b) == (isIn n a || isIn n b)
"""

/// Functions written in place: two are one function only when they are made of the same and hold the same.
let private inPlace =
    """module InPlace exposing (..)


implies : Bool -> Bool -> Bool
implies first second =
    not first || second


trueSame : Int -> List Int -> Bool
trueSame limit items =
    implies (List.all (\number -> number < limit) items) (List.all (\other -> other < limit) items)


falseOther : Int -> Int -> List Int -> Bool
falseOther low high items =
    implies (List.all (\number -> number < low) items) (List.all (\number -> number < high) items)


falseTurned : Int -> Int -> List Int -> Bool
falseTurned low high items =
    implies
        (List.all (\number -> low < high || number == 0) items)
        (List.all (\number -> high < low || number == 0) items)


trueRest : Int -> List Int -> Bool
trueRest limit items =
    case items of
        [] ->
            True

        _ :: rest ->
            implies (List.all (\number -> number < limit) items) (List.all (\number -> number < limit) rest)


falseRest : Int -> List Int -> Bool
falseRest limit items =
    case items of
        [] ->
            True

        _ :: rest ->
            implies (List.all (\number -> number < limit) rest) (List.all (\number -> number < limit) items)


falseInner : List Int -> Bool
falseInner items =
    implies
        (List.any (\one -> List.any (\other -> other < one) items) items)
        (List.any (\one -> List.all (\other -> one < other) items) items)


falseText : String -> List String -> Bool
falseText name items =
    implies
        (List.all (\item -> item == "a" || name == "b") items)
        (List.all (\item -> item == "b" || name == "a") items)


falseShort : Int -> List Int -> Bool
falseShort limit items =
    implies (List.all (\number -> number < limit) items) (List.length items < 60)


falseFault : List Int -> Bool
falseFault items =
    implies (List.all (\number -> number + 9223372036854775807 > 0) items) True


falseBranch : Bool -> Int -> List Int -> Bool
falseBranch isLow limit items =
    let
        test =
            if isLow then
                \number -> number < limit

            else
                \number -> number > limit
    in
    implies (List.all test items) (List.all (\number -> number < limit) items)


trueFilter : Int -> List Int -> Bool
trueFilter limit items =
    items |> List.filter (\number -> number < limit) |> List.all (\number -> number < limit)
"""

/// Promises that are broken where the function does not call itself. Taken for granted there, each would prove itself.
let private neverCalled =
    """module NeverCalled exposing (..)


type Tree
    = Leaf
    | Node Tree Int Tree


falseNothing : List Int -> Bool
falseNothing values =
    ensures False
    case values of
        [] ->
            True

        _ :: later ->
            falseNothing later


falseNumber : Int -> List Int -> Int
falseNumber least values =
    ensures result == least && least <= 1000
    case values of
        [] ->
            least

        _ :: later ->
            falseNumber least later


falseTree : Tree -> Bool
falseTree tree =
    ensures result && False
    case tree of
        Leaf ->
            True

        Node left _ right ->
            falseTree left && falseTree right


falseIf : Int -> List Int -> Bool
falseIf number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            if first == 7 then
                falseIf number later

            else
                True


falseAnd : Int -> List Int -> Bool
falseAnd number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            first == 7 && falseAnd number later


falseOr : Int -> List Int -> Bool
falseOr number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            first == 7 || falseOr number later


falseLet : Int -> List Int -> Bool
falseLet number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            let
                others =
                    falseLet number later
            in
            first == 7 || others


falseLambda : Int -> List Int -> Bool
falseLambda number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            let
                others _ =
                    falseLambda number later
            in
            first == 7 || others ()


falseHanded : Int -> List Int -> Bool
falseHanded number values =
    ensures number /= 5
    case values of
        [] ->
            True

        _ :: later ->
            List.all (\_ -> falseHanded number later) [ 1, 2 ]


changed : (Bool -> Bool) -> Bool -> Bool
changed change value =
    change value


falseInPlace : Int -> List Int -> Bool
falseInPlace number values =
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            changed (\isSeven -> isSeven && falseInPlace number later) (first == 7)


falseSecond : Int -> List Int -> Bool
falseSecond number values =
    ensures number /= 5
    case values of
        _ :: _ :: later ->
            falseSecond number later

        _ ->
            True


falseRequired : Int -> List Int -> Bool
falseRequired number values =
    requires number > 3
    ensures number /= 5
    case values of
        [] ->
            True

        first :: later ->
            first == 7 || falseRequired number later


falseMaybe : Int -> List (Maybe Int) -> Int
falseMaybe number values =
    ensures result >= 0 && number /= 5
    case values of
        (Just _) :: later ->
            falseMaybe number later

        _ ->
            0


falseList : Int -> List Int -> List Int
falseList number values =
    ensures number /= 5 || result == [ 1 ]
    case values of
        [] ->
            []

        first :: later ->
            first :: falseList number later


falseEven : Int -> List Int -> Bool
falseEven number values =
    ensures number /= 5
    case values of
        [] ->
            True

        _ :: later ->
            falseOdd number later


falseOdd : Int -> List Int -> Bool
falseOdd number values =
    ensures number /= 5
    case values of
        [] ->
            False

        _ :: later ->
            falseEven number later


falseCountdown : Int -> Int -> Bool
falseCountdown number left =
    requires left >= 0
    ensures number /= 5
    if left == 0 then
        True

    else
        falseCountdown number (left - 1)


trueRequired : Int -> List Int -> Bool
trueRequired number values =
    requires number > 5
    ensures number /= 5 && result
    case values of
        [] ->
            True

        first :: later ->
            first == 7 || trueRequired (number - 0) later


trueTree : Int -> Tree -> Bool
trueTree number tree =
    ensures result || number < 3
    case tree of
        Leaf ->
            True

        Node left _ right ->
            number < 2 || (trueTree number left && trueTree 3 right)


trueSecond : Int -> List Int -> Int
trueSecond least values =
    ensures result >= least
    case values of
        _ :: second :: later ->
            max second (trueSecond least later)

        _ ->
            least
"""

let private bad = source "Bad" code
let private badChecks = { source "BadChecks" rules with Path = "checks/BadChecks.elm" }

[<Fact>]
let ``only what is true is proved, and a sum that can grow too large is no proof`` () =
    let report = Proofs.run [ bad; badChecks ]
    let answer name = report.Answers |> List.find (fun item -> item.Property.Name = name)
    Assert.Equal(Checks.Verdict.Proved, (answer "append/ensures1").Verdict)
    for name in [ "trueAppendNothing"; "trueAppendThrice"; "trueIsInAppend" ] do
        Assert.True((answer name).Verdict = Checks.Verdict.Proved, Checks.text report)
    for name in
        [
            "falseAppendSwaps"
            "falseLastIsFirst"
            "falseEndless"
            "falseCountFits"
            "falseSumStays"
            "falseModulo"
            "falseIsInTail"
            "falseLong"
            "falseSumInList"
        ] do
        Assert.True((answer name).Verdict <> Checks.Verdict.Proved, Checks.text report)

/// The same rules through the whole check: a rule that is proved stays proved when a promise it could use is open.
[<Fact>]
let ``a full check asks this prover first and keeps what it proves`` () =
    let known = Proofs.known ()
    let provedBy (report: Checks.Report) =
        report.Answers
        |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Proved)
        |> List.map _.Property.Name
        |> List.filter (fun name -> name.StartsWith "true" || name.StartsWith "false")
        |> List.sort
    let expected = [ "trueAppendNothing"; "trueAppendThrice"; "trueDown"; "trueIsInAppend" ]
    Assert.Equal<string list>(expected, provedBy (Proofs.runWith known own [ bad; badChecks ]))
    // The second time the answers come from the first.
    Assert.Equal<string list>(expected, provedBy (Proofs.runWith known own [ bad; badChecks ]))

[<Fact>]
let ``a function that is written in place is known by what it is made of`` () =
    let report = Proofs.run [ Libraries.rules "InPlace" inPlace ]
    let names = report.Answers |> List.map _.Property.Name
    for name in names |> List.filter (fun name -> name.StartsWith "true") do
        Assert.True(Proofs.verdict report name = Checks.Verdict.Proved, Checks.text report)
    for name in names |> List.filter (fun name -> name.StartsWith "false") do
        Assert.True(Proofs.verdict report name <> Checks.Verdict.Proved, Checks.text report)
    Assert.Equal(11, names |> List.filter (fun name -> name <> "implies") |> List.length)

[<Fact>]
let ``a promise is not taken for granted where the function does not call itself`` () =
    let report = Proofs.run [ source "NeverCalled" neverCalled ]
    let promises = report.Answers |> List.filter (fun answer -> answer.Property.Name.EndsWith "/ensures1")
    Assert.Equal(20, promises.Length)
    for promise in promises do
        let isProved = promise.Verdict = Checks.Verdict.Proved
        Assert.True(
            (isProved = promise.Property.Name.StartsWith "true"),
            promise.Property.Name + ": " + promise.Diagnostic.Found
        )

// ---- rules made at random, judged by the compiled program

let private helpers =
    """type Tree
    = Leaf
    | Node Tree Int Tree


keep : (Int -> Bool) -> List Int -> List Int
keep isKept items =
    case items of
        [] ->
            []

        x :: rest ->
            if isKept x then
                x :: keep isKept rest

            else
                keep isKept rest


join : List Int -> List Int -> List Int
join a b =
    case a of
        [] ->
            b

        x :: rest ->
            x :: join rest b


without : Int -> List Int -> List Int
without n items =
    case items of
        [] ->
            []

        x :: rest ->
            if x == n then
                without n rest

            else
                x :: without n rest


has : Int -> List Int -> Bool
has n items =
    case items of
        [] ->
            False

        x :: rest ->
            x == n || has n rest


total : List Int -> Int
total items =
    case items of
        [] ->
            0

        x :: rest ->
            x + total rest


largest : List Int -> Maybe Int
largest items =
    case items of
        [] ->
            Nothing

        x :: rest ->
            case largest rest of
                Just y ->
                    Just (max x y)

                Nothing ->
                    Just x


mirror : Tree -> Tree
mirror tree =
    case tree of
        Leaf ->
            Leaf

        Node left n right ->
            Node (mirror right) n (mirror left)


values : Tree -> List Int
values tree =
    case tree of
        Leaf ->
            []

        Node left n right ->
            join (values left) (n :: values right)


orElse : Int -> Maybe Int -> Int
orElse other maybe =
    case maybe of
        Just n ->
            n

        Nothing ->
            other


"""

/// Rules made at random. Some put a value in place of an input, so that a wrong sum can't hide among all others.
type private Writer(seed: int) =
    let random = System.Random seed
    let pick (items: 'a list) = items[random.Next items.Length]
    let numbers = [ "0"; "1"; "2"; "3"; "7"; "-1"; "-2"; "-7"; "9223372036854775807"; "-9223372036854775807" ]
    member private this.Two depth (write: int -> string) = write (depth - 1), write (depth - 1)
    /// A function written in place, that also uses what is around it.
    member this.Test() : string =
        let sign = pick [ "<"; ">="; "=="; "/=" ]
        $"(\\item -> item {sign} {this.Number(random.Next 2)})"
    member this.Number(depth: int) : string =
        let a, b = if depth > 0 then this.Two depth this.Number else "", ""
        match (if depth = 0 then random.Next 3 else 3 + random.Next 13) with
        | 0 -> "x"
        | 1 -> "y"
        | 2 -> $"({pick numbers})"
        | 3
        | 4 -> $"({a} + {b})"
        | 5 -> $"({a} - {b})"
        | 6 -> $"({a} * {b})"
        | 7 -> $"({a} // {b})"
        | 8 -> $"(modBy {a} {b})"
        | 9 -> $"(remainderBy {a} {b})"
        | 10 -> $"(max {a} {b})"
        | 11 -> $"(negate {a})"
        | 12 -> $"(total {this.Items(depth - 1)})"
        | 13 -> $"(orElse {a} (largest {this.Items(depth - 1)}))"
        | 14 -> $"(if {this.Truth(depth - 1)} then {a} else {b})"
        | _ -> $"(orElse {a} option)"
    member this.Items(depth: int) : string =
        match (if depth <= 0 then random.Next 4 else 4 + random.Next 12) with
        | 0
        | 1 -> "items"
        | 2 -> "[]"
        | 3 -> "[ x, y ]"
        | 4
        | 5 -> $"(join {this.Items(depth - 1)} {this.Items(depth - 1)})"
        | 6 -> $"({this.Number(depth - 1)} :: {this.Items(depth - 1)})"
        | 7 -> $"(without {this.Number(depth - 1)} {this.Items(depth - 1)})"
        | 8 -> $"(keep {this.Test()} {this.Items(depth - 1)})"
        | 9 -> $"(values {this.Tree(depth - 1)})"
        | 10
        | 11 -> $"({this.Items(depth - 1)} ++ {this.Items(depth - 1)})"
        | 12 -> $"(List.take {this.Number(depth - 1)} {this.Items(depth - 1)})"
        | 13 -> $"(List.map (\\item -> item // 2) {this.Items(depth - 1)})"
        | 14 -> $"(List.filter {this.Test()} {this.Items(depth - 1)})"
        | _ -> $"(List.foldr (::) {this.Items(depth - 1)} {this.Items(depth - 1)})"
    member this.Tree(depth: int) : string =
        match (if depth <= 0 then random.Next 2 else 1 + random.Next 3) with
        | 0 -> "Leaf"
        | 1 -> "tree"
        | 2 -> $"(mirror {this.Tree(depth - 1)})"
        | _ -> $"(Node {this.Tree(depth - 1)} {this.Number(depth - 1)} {this.Tree(depth - 1)})"
    member this.Truth(depth: int) : string =
        let numbers () = this.Two (max 1 depth) this.Number
        match random.Next(if depth <= 0 then 4 else 13) with
        | 0 -> let a, b = numbers () in $"({a} == {b})"
        | 1 -> let a, b = numbers () in $"({a} < {b})"
        | 2 -> let a, b = numbers () in $"({a} >= {b})"
        | 3 -> $"(has {this.Number 0} {this.Items(depth - 1)})"
        | 4 -> $"({this.Items(depth - 1)} == {this.Items(depth - 1)})"
        | 5 -> $"({this.Tree(depth - 1)} == {this.Tree(depth - 1)})"
        | 6 -> $"({this.Truth(depth - 1)} && {this.Truth(depth - 1)})"
        | 7 -> $"({this.Truth(depth - 1)} || {this.Truth(depth - 1)})"
        | 8 -> $"(not {this.Truth(depth - 1)})"
        | 9 -> $"(List.all {this.Test()} {this.Items(depth - 1)})"
        | 10 -> $"(List.any {this.Test()} {this.Items(depth - 1)})"
        | 11 ->
            let items = this.Items(depth - 1)
            $"(not (List.all {this.Test()} {items}) || List.all {this.Test()} {items})"
        | _ -> $"(xor {this.Truth(depth - 1)} {this.Truth(depth - 1)})"
    /// Calls `name` on the rest of a list, often only after a test.
    member this.Walk (name: string) (depth: int) : string =
        let test () =
            let sign = pick [ "<"; ">="; "=="; "/=" ]
            $"""({pick [ "x"; "first" ]} {sign} ({pick numbers}))"""
        let further () = this.Walk name (depth - 1)
        match (if depth <= 0 then 0 else random.Next 7) with
        | 0 -> $"""({name} {pick [ "x"; "x"; "first"; "2" ]} later)"""
        | 1 -> $"(if {test ()} then {further ()} else {further ()})"
        | 2 -> $"({test ()} && {further ()})"
        | 3 -> $"({test ()} || {further ()})"
        | 4 -> $"(let others{depth} = {further ()} in {test ()} || others{depth})"
        | 5 -> $"(List.any (\\_ -> {further ()}) [ 1 ])"
        | _ -> $"(not {further ()})"
    /// What it gives for an empty list.
    member this.Start() : string = pick [ "True"; "False"; "(x < 3)"; "(x == 7)" ]
    /// What such a function promises, which is often wrong.
    member this.Promise() : string =
        let about () =
            let sign = pick [ "<"; ">="; "=="; "/=" ]
            $"""(x {sign} {pick [ "0"; "2"; "3"; "7" ]})"""
        let other = pick [ "result"; "(not result)"; "(items == [])"; "(has x items)" ]
        pick [
            about ()
            $"({about ()} && {other})"
            $"({about ()} || {other})"
            $"({about ()} || {about ()} || {other})"
            $"(items == [] || {about ()} || {other})"
        ]
    member this.Rule() : string =
        let truth () = this.Truth(1 + random.Next 2)
        match random.Next 6 with
        | 0 -> truth ()
        | 1 -> $"(let same = {this.Number 2} in same == same)"
        | 2 -> $"(let same = {this.Items 2} in without x (join same items) == join (without x same) (without x items))"
        | 3 -> $"({truth ()} || not {truth ()})"
        | _ -> $"(x /= ({pick numbers}) || y /= ({pick numbers}) || {truth ()})"

/// Functions that call themselves and promise something, and for each a rule that says the same of what it gives.
let private promising seed count =
    let writer = Writer seed
    let made = [
        for number in 1..count ->
            let name = $"promising{number}"
            let promise = writer.Promise()
            let text =
                $"{name} : Int -> List Int -> Bool\n{name} x items =\n    ensures {promise}\n    case items of\n"
                + $"        [] ->\n            {writer.Start()}\n\n"
                + $"        first :: later ->\n            {writer.Walk name 2}\n\n\n"
            text, ($"rule{number}", $"(let result = {name} x items in {promise})")
    ]
    made |> List.map fst |> String.concat "", made |> List.map snd

let private written seed count =
    let writer = Writer seed
    [ for number in 1..count -> $"rule{number}", writer.Rule() ]

/// What the rules are tried with: `caseOf` puts together numbers, lists and trees that are hard on them.
let private samples =
    """caseOf : (Int -> Int -> List Int -> Maybe Int -> Tree -> Bool) -> Int -> Bool
caseOf rule number =
    let
        at place =
            [ 0, 1, 2, 3, 7, -1, -2, -7, 9223372036854775807, -9223372036854775807 ]
                |> List.drop (modBy 10 (number * (2 * place + 1) + number // 10 + place * place))
                |> List.head
                |> Maybe.withDefault 0

        items =
            List.range 1 (modBy 4 number) |> List.map at

        tree =
            case modBy 3 (number // 4) of
                0 ->
                    Leaf

                1 ->
                    Node Leaf (at 5) (Node Leaf (at 6) Leaf)

                _ ->
                    Node (Node Leaf (at 7) Leaf) (at 8) (Node Leaf (at 9) Leaf)

        option =
            if modBy 2 (number // 3) == 0 then
                Nothing

            else
                Just (at 4)
    in
    rule (at 1) (at 2) items option tree


"""

let private writtenOut (rules: (string * string) list) =
    let text = [
        for name, body in rules ->
            $"{name} : Int -> Int -> List Int -> Maybe Int -> Tree -> Bool\n"
            + $"{name} x y items option tree =\n    {body}\n\n\n"
    ]
    helpers + String.concat "" text

let private provedOf rules =
    let report = Proofs.run [ Libraries.rules "Written" ("module Written exposing (..)\n\n\n" + writtenOut rules) ]
    rules |> List.filter (fun (name, _) -> Proofs.verdict report name = Checks.Verdict.Proved)

/// Those that are False or a fault for some case in the compiled program.
let private brokenWith (functions: string) (rules: (string * string) list) =
    let tries = [
        for name, _ in rules -> $"try_{name} : Int -> Bool\ntry_{name} number =\n    caseOf {name} number\n\n\n"
    ]
    let text = "module Written exposing (..)\n\n\n" + writtenOut rules + functions + samples + String.concat "" tries
    let program = Generated.running [ source "Written" text ]
    let holds (name: string) (number: int) =
        let rule = program.Assembly.GetType("Written").GetMethod("try_" + name)
        try
            rule.Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| box (int64 number) |], null) :?> bool
        with :? DotElm.ElmFault ->
            false
    rules |> List.filter (fun (name, _) -> not (List.forall (holds name) [ 0..999 ]))

let private brokenOf = brokenWith ""

[<Theory>]
[<InlineData(2)>]
[<InlineData(3)>]
let ``nothing is proved that the compiled program shows to be wrong`` seed =
    let rules = written seed 80
    // Otherwise the cases would find nothing.
    Assert.True((brokenOf rules).Length > 20)
    let proved = provedOf rules
    Assert.True(proved.Length > 10, $"only {proved.Length} proved")
    let broken = brokenOf proved |> List.map (fun (name, body) -> name + ": " + body)
    Assert.True(broken.IsEmpty, $"{broken.Length} of {proved.Length}:\n" + String.concat "\n" broken)

[<Theory>]
[<InlineData(4)>]
[<InlineData(5)>]
let ``no promise is proved that the compiled program breaks`` seed =
    let functions, rules = promising seed 120
    let broken = brokenWith functions rules |> List.map fst |> Set.ofList
    Assert.True(broken.Count > 20)
    let text = "module Promising exposing (..)\n\n\n" + helpers + functions
    let report = Proofs.run [ source "Promising" text ]
    let isProved (name: string) =
        Proofs.verdict report (name.Replace("rule", "promising") + "/ensures1") = Checks.Verdict.Proved
    let proved = rules |> List.filter (fst >> isProved)
    Assert.True(proved.Length > 10, $"only {proved.Length} proved")
    let wrong = proved |> List.filter (fun (name, _) -> broken.Contains name)
    Assert.True(wrong.IsEmpty, $"{wrong.Length} of {proved.Length}:\n" + String.concat "\n" (List.map snd wrong))
