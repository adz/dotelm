/// The trial prover: what it must never prove, and what it is there for.
module DotElm.Tests.ChecksOpenedTests

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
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

let private source name text : SourceFile = {
    Id = { Package = "app"; Name = [ name ] }
    Path = $"src/{name}.elm"
    Text = text
}

/// What is proved, promises by the name of their function.
let private proved () =
    let catalog = Libraries.catalog.Value
    let snapshot, reply =
        Session.empty catalog
        |> Session.update 1L [ Session.Replace(source "Bad" code); Session.Replace(source "BadChecks" rules) ]
    Assert.True(reply.Diagnostics.IsEmpty, Diagnostics.text reply.Diagnostics)
    let modules = Session.modules snapshot |> Map.map (fun _ -> Lower.run (Bootstrap.meanings catalog) reply.Interfaces)
    let types = modules.Values |> Seq.collect _.Types |> Seq.map (fun item -> item.Name, item) |> Map.ofSeq
    let roots = modules.Values |> Seq.collect Definitions.ofModule |> Seq.map _.Name
    let library = ChecksOpened.library ChecksPrimitives.views Set.empty types modules roots
    let all =
        modules.Values
        |> Seq.filter (fun owner -> owner.Id.Name = [ "BadChecks" ])
        |> Seq.collect Definitions.ofModule
        |> List.ofSeq
    let answers = ChecksOpened.prove (ChecksZ3.findZ3 None) 2000000 2 library modules all
    [
        for item, answer in answers.Promises do
            if answer.IsProved then item.Function.Name
        for rule, answer in answers.Rules do
            if answer.IsProved then rule.Name.Name
    ]
    |> List.sort

[<Fact>]
let ``only what is true is proved, and a sum that can grow too large is no proof`` () =
    Assert.Equal<string list>([ "append"; "trueAppendNothing"; "trueAppendThrice"; "trueIsInAppend" ], proved ())

// ---- the same rules, judged by the compiled program and by the other prover

let private helpers =
    """type Tree
    = Leaf
    | Node Tree Int Tree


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
        match (if depth <= 0 then random.Next 4 else 4 + random.Next 5) with
        | 0
        | 1 -> "items"
        | 2 -> "[]"
        | 3 -> "[ x, y ]"
        | 4
        | 5 -> $"(join {this.Items(depth - 1)} {this.Items(depth - 1)})"
        | 6 -> $"({this.Number(depth - 1)} :: {this.Items(depth - 1)})"
        | 7 -> $"(without {this.Number(depth - 1)} {this.Items(depth - 1)})"
        | _ -> $"(values {this.Tree(depth - 1)})"
    member this.Tree(depth: int) : string =
        match (if depth <= 0 then random.Next 2 else 1 + random.Next 3) with
        | 0 -> "Leaf"
        | 1 -> "tree"
        | 2 -> $"(mirror {this.Tree(depth - 1)})"
        | _ -> $"(Node {this.Tree(depth - 1)} {this.Number(depth - 1)} {this.Tree(depth - 1)})"
    member this.Truth(depth: int) : string =
        let numbers () = this.Two (max 1 depth) this.Number
        match random.Next(if depth <= 0 then 4 else 10) with
        | 0 -> let a, b = numbers () in $"({a} == {b})"
        | 1 -> let a, b = numbers () in $"({a} < {b})"
        | 2 -> let a, b = numbers () in $"({a} >= {b})"
        | 3 -> $"(has {this.Number 0} {this.Items(depth - 1)})"
        | 4 -> $"({this.Items(depth - 1)} == {this.Items(depth - 1)})"
        | 5 -> $"({this.Tree(depth - 1)} == {this.Tree(depth - 1)})"
        | 6 -> $"({this.Truth(depth - 1)} && {this.Truth(depth - 1)})"
        | 7 -> $"({this.Truth(depth - 1)} || {this.Truth(depth - 1)})"
        | 8 -> $"(not {this.Truth(depth - 1)})"
        | _ -> $"(xor {this.Truth(depth - 1)} {this.Truth(depth - 1)})"
    member this.Rule() : string =
        let truth () = this.Truth(1 + random.Next 2)
        match random.Next 6 with
        | 0 -> truth ()
        | 1 -> $"(let same = {this.Number 2} in same == same)"
        | 2 -> $"(let same = {this.Items 2} in without x (join same items) == join (without x same) (without x items))"
        | 3 -> $"({truth ()} || not {truth ()})"
        | _ -> $"(x /= ({pick numbers}) || y /= ({pick numbers}) || {truth ()})"

let private written seed count =
    let writer = Writer seed
    [ for number in 1..count -> $"rule{number}", writer.Rule() ]

let private lowered (rules: (string * string) list) =
    let text = [
        for name, body in rules ->
            $"{name} : Int -> Int -> List Int -> Maybe Int -> Tree -> Bool\n"
            + $"{name} x y items option tree =\n    {body}\n\n\n"
    ]
    let source = source "Written" ("module Written exposing (..)\n\n\n" + helpers + String.concat "" text)
    GenerateTests.lower [ { source with Path = "checks/Written.elm" } ]

/// Those that the trial proves.
let private provedOf rules =
    let modules = lowered rules
    let types = modules.Values |> Seq.collect _.Types |> Seq.map (fun item -> item.Name, item) |> Map.ofSeq
    let roots = modules.Values |> Seq.collect Definitions.ofModule |> Seq.map _.Name
    let library = ChecksOpened.library ChecksPrimitives.views Set.empty types modules roots
    let names = rules |> List.map fst |> Set.ofList
    let definitions = library.Definitions.Values |> Seq.filter (fun item -> names.Contains item.Name.Name) |> List.ofSeq
    let answers = ChecksOpened.prove (ChecksZ3.findZ3 None) 2000000 2 library modules definitions
    let proved =
        answers.Rules
        |> List.filter (fun (_, answer) -> answer.IsProved)
        |> List.map (fun (rule, _) -> rule.Name.Name)
        |> Set.ofList
    rules |> List.filter (fun (name, _) -> proved.Contains name)

/// Those that are wrong for some values, as the compiled program shows.
let private brokenOf rules =
    let checker =
        Checks.Checker(Generated.library, Bootstrap.contents GenerateTests.catalog.Value, TestSurroundings.current ())
    let broken =
        (checker.Run(lowered rules)).Answers
        |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Refuted)
        |> List.map _.Property.Name
        |> Set.ofList
    rules |> List.filter (fun (name, _) -> broken.Contains name)

[<Theory>]
[<InlineData(2)>]
let ``nothing is proved that the compiled program shows to be wrong`` seed =
    let proved = provedOf (written seed 80)
    Assert.True(proved.Length > 10, $"only {proved.Length} proved")
    let broken = brokenOf proved |> List.map (fun (name, body) -> name + ": " + body)
    Assert.True(broken.IsEmpty, $"{broken.Length} of {proved.Length}:\n" + String.concat "\n" broken)

/// The same rules through the whole check: a rule that is proved stays proved when a promise it could use is open.
[<Fact>]
let ``a full check asks this prover first and keeps what it proves`` () =
    let modules =
        GenerateTests.lower [ source "Bad" code; { source "BadChecks" rules with Path = "checks/BadChecks.elm" } ]
    let checker =
        Checks.Checker(Generated.library, Bootstrap.contents GenerateTests.catalog.Value, TestSurroundings.current ())
    let provedBy (report: Checks.Report) =
        report.Answers
        |> List.filter (fun answer -> answer.Verdict = Checks.Verdict.Proved)
        |> List.map _.Property.Name
        |> List.filter (fun name -> name.StartsWith "true" || name.StartsWith "false")
        |> List.sort
    let expected = [ "trueAppendNothing"; "trueAppendThrice"; "trueDown"; "trueIsInAppend" ]
    Assert.Equal<string list>(expected, provedBy (checker.Run modules))
    // The second time the proofs come from the first.
    Assert.Equal<string list>(expected, provedBy (checker.Run modules))
