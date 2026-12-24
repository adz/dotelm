/// What the prover takes to be true of a multiplication or a division must be true of all of them.
module DotElm.Tests.ChecksFactsTests

open DotElm.Compiler
open DotElm.Compiler.ChecksFacts
open DotElm.Tests.GenerateTests
open Xunit

let private width = 5
let private facts = Facts width
let private numbers = [ -(1 <<< (width - 1)) .. (1 <<< (width - 1)) - 1 ]

/// A number of this width, going on from the other end when it is too large.
let private around value = ((value + 16) % 32 + 32) % 32 - 16
let private isOutside value = around value <> value

type private Tree =
    | Word of string
    | Many of Tree list

let private read (text: string) =
    let rec one words =
        match words with
        | "(" :: rest -> many [] rest
        | word :: rest -> Word word, rest
        | [] -> failwith text
    and many found words =
        match words with
        | ")" :: rest -> Many(List.rev found), rest
        | _ ->
            let item, rest = one words
            many (item :: found) rest
    text.Replace("(", " ( ").Replace(")", " ) ").Split(' ', System.StringSplitOptions.RemoveEmptyEntries)
    |> List.ofArray
    |> one
    |> fst

/// What an expression of the solver gives, with 0 for false and 1 for true.
let rec private value (known: Map<string, int>) tree =
    let truth condition = if condition then 1 else 0
    match tree with
    | Word word -> known |> Map.tryFind word |> Option.defaultWith (fun () -> int word)
    | Many(Word name :: items) ->
        match name, List.map (value known) items with
        | "-", [ a ] -> -a
        | "-", [ a; b ] -> a - b
        | "+", [ a; b ] -> a + b
        | "*", [ a; b ] -> a * b
        | "<", [ a; b ] -> truth (a < b)
        | "<=", [ a; b ] -> truth (a <= b)
        | "=", [ a; b ] -> truth (a = b)
        | "=>", [ a; b ] -> truth (a = 0 || b = 1)
        | "not", [ a ] -> 1 - a
        | "and", all -> truth (List.forall ((=) 1) all)
        | "or", all -> truth (List.contains 1 all)
        | "ite", [ a; b; c ] -> if a = 1 then b else c
        | _ -> failwith name
    | Many _ -> failwith "a list without a name"

/// A result with the numbers it is made from, as the compiled code works it out.
let private operation kind left right name (known: Map<string, int>) =
    let number (text: string) =
        known |> Map.tryFind text |> Option.defaultWith (fun () -> int (text.Split(' ').[1].Substring 2))
    let a, b = number left, number right
    let known =
        match kind with
        | Kind.Product tooLarge -> known.Add(name, around (a * b)).Add(tooLarge, (if isOutside (a * b) then 1 else 0))
        | Kind.Quotient answer when b = 0 -> known.Add(name, (if a < 0 then 1 else -1)).Add(answer, 0)
        | Kind.Quotient answer -> known.Add(name, around (a / b)).Add(answer, around (a / b))
        | Kind.Modulo when b = 0 -> known.Add(name, a)
        | Kind.Modulo -> known.Add(name, a - b * int (floor (float a / float b)))
        | Kind.Remainder -> known.Add(name, (if b = 0 then a else a % b))
    known, { Name = name; Kind = kind; Left = left; Right = right }

let private product left right name = operation (Kind.Product(name + "o")) left right name
let private quotient left right name = operation (Kind.Quotient(name + "a")) left right name

/// The numbers a, b and c for which one of these is not true.
let private exceptions operations (said: Use list -> string list) =
    let zero = Map.ofList [ "a", 1; "b", 1; "c", 1 ]
    let run known =
        (((known, []): Map<string, int> * Use list), operations)
        ||> List.fold (fun (known, uses) operation ->
            let known, found = operation known
            known, uses @ [ found ])
    let trees = said (snd (run zero)) |> List.map (fun fact -> fact, read fact)
    Assert.NotEmpty trees
    [
        for a in numbers do
            for b in numbers do
                for c in (if List.length operations > 1 then numbers else [ 0 ]) do
                    let known, _ = run (Map.ofList [ "a", a; "b", b; "c", c ])
                    for fact, tree in trees do
                        if value known tree <> 1 then a, b, c, fact
    ]

let private written divisor = $"(_ bv{divisor} {width})"

[<Fact>]
let ``what is said of one result is true for every number`` () =
    let kinds = [ Kind.Modulo; Kind.Remainder; Kind.Quotient "qa"; Kind.Product "qo" ]
    for kind in kinds do
        for right in "b" :: [ for divisor in 2..15 -> written divisor ] do
            Assert.Empty(exceptions [ operation kind "a" right "q" ] (List.collect facts.Of))

[<Fact>]
let ``what is said of two results together is true for every number`` () =
    for operations in
        [
            [ product "a" "b" "p"; product "c" "b" "s" ]
            [ product "a" "b" "p"; product "b" "c" "s" ]
            [ quotient "a" "b" "q"; quotient "c" "b" "u" ]
            [ quotient "a" "b" "q"; quotient "a" "c" "u" ]
            [ quotient "a" "b" "q"; product "qa" "b" "p" ]
            [ quotient "a" "b" "q"; product "b" "qa" "p" ]
            [ product "a" "b" "p"; quotient "p" "b" "q" ]
            [ product "a" "b" "p"; quotient "p" "a" "q" ]
        ] do
        Assert.Empty(exceptions operations (between facts))

[<Fact>]
let ``sums and comparisons mean the same for whole numbers as for bits`` () =
    let whole step = facts.Whole step |> Option.get |> read
    let truth condition = if condition then 1 else 0
    for name, right in
        [
            "bvadd", (fun a b -> around (a + b))
            "bvsub", (fun a b -> around (a - b))
            "bvsaddo", (fun a b -> truth (isOutside (a + b)))
            "bvssubo", (fun a b -> truth (isOutside (a - b)))
            "bvslt", (fun a b -> truth (a < b))
        ] do
        let tree = whole $"({name} a b)"
        for a in numbers do
            for b in numbers do
                Assert.Equal(right a b, value (Map.ofList [ "a", a; "b", b ]) tree)
    // 31 of these five bits is -1.
    Assert.Equal(1, value (Map.ofList [ "a", -1 ]) (whole $"(= a {written 31})"))
    Assert.Equal(None, facts.Whole "(bvmul a b)")

[<Fact>]
let ``something untrue would be noticed`` () =
    Assert.NotEmpty(exceptions [ quotient "a" "b" "q" ] (fun _ -> [ "(=> (< 0 b) (<= q a))" ]))

[<Fact>]
let ``rules about unknown divisors are proved`` () =
    let proved body =
        let files = [ source "M" ("module M exposing (..)\n" + body) ]
        Checks
            .Checker(Generated.library, Checking.Bootstrap.contents catalog.Value, TestSurroundings.current ())
            .Run(lower files)
            .Answers
        |> List.map (fun answer -> answer.Property.Name, answer.Verdict)
    let rule name parameters body =
        let types = String.replicate parameters "Int -> "
        let names = List.take parameters [ "a"; "b"; "c" ] |> String.concat " "
        $"{name} : {types}Bool\n{name} {names} =\n    {body}\n"
    let expected = [
        rule "shareIsNoMore" 2 "a < 0 || b <= 0 || a // b <= a"
        rule "remainderIsLess" 2 "b <= 0 || (modBy b a >= 0 && modBy b a < b)"
        rule "moreGivesMore" 3 "c <= 0 || a > b || a // c <= b // c"
        rule "nothingIsLost" 2 "a < 0 || b <= 0 || (a - (a // b) * b >= 0 && a - (a // b) * b < b)"
        rule "undone" 2 "a < 0 || a > 1000000 || b <= 0 || b > 1000000 || (a * b) // b == a"
    ]
    for one in expected do
        for _, verdict in proved one do
            Assert.True((verdict = Checks.Verdict.Proved), $"{one}: {verdict}")
    for _, verdict in proved (rule "wrong" 2 "b <= 0 || a // b <= a") do
        Assert.True((verdict = Checks.Verdict.Refuted), $"{verdict}")
