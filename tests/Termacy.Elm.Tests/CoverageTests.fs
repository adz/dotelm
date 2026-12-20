module Termacy.Elm.Tests.CoverageTests

open System
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.MarkedSource
open Termacy.Elm.Tests.CheckingFixtures
open Xunit

let private runWith dependencies (text: string) =
    let resolved = Resolve.run (application dependencies text) (parse text)
    let inferred = Infer.run resolved.Value
    inferred.Value, Diagnostics.arrange (resolved.Diagnostics @ inferred.Diagnostics @ Coverage.check inferred.Value)
let private rejects body expected =
    let fixture = inModule body
    sameErrors fixture expected (snd (runWith [] fixture.Text))
let private accepts body = rejects body []
let private lacks mark witnesses = error mark "C001" "exhaustive patterns" $"missing {witnesses}"
let private covered mark = error mark "C002" "useful pattern" "pattern already covered"
/// A case over `x`, with one branch for each pattern. The first use of `x` after `case` is the marked place.
let private branches patterns =
    "f x =\n    case «x» of\n"
    + String.Join("\n", patterns |> List.map (fun pattern -> $"        {pattern} ->\n            0\n"))

[<Fact>]
let ``complete branches are accepted, however deep the cases go`` () =
    for patterns in
        [
            [ "Nothing"; "Just True"; "Just False" ]
            [ "[]"; "_ :: _" ]
            [ "[]"; "[ _ ]"; "_ :: _ :: _" ]
            [ "(True, True)"; "(True, False)"; "(False, True)"; "(False, False)" ]
            [ "(True, _)"; "(_, True)"; "(False, False)" ]
            [ "0"; "1"; "_" ]
            [ "(Ok (Just True) as all)"; "Ok (Just False)"; "Ok Nothing"; "Err []"; "Err (_ :: _)" ]
            [ "()" ]
            [ "{ name }" ]
        ] do
        accepts (branches patterns)
    accepts
        "type Box a = Box a\nf { x } (a, Box b) _ () =\n    let\n        (c, Box d) = (a, Box b)\n    in\n    (\\(Box e) -> e) (Box d)"
    accepts
        "type Tree = Leaf | Node Tree Tree\nf t = case t of\n        Node (Node _ _) Leaf -> 1\n        Node Leaf _ -> 2\n        Node _ (Node _ _) -> 3\n        Leaf -> 4"

[<Fact>]
let ``missing cases are listed in the order they are declared`` () =
    for patterns, witnesses in
        [
            [ "Just _" ], "Nothing"
            [ "Nothing"; "Just True" ], "Just False"
            [ "[]"; "[ _ ]" ], "_ :: _ :: _"
            [ "[]" ], "_ :: _"
            [ "_ :: _" ], "[]"
            [ "0"; "1" ], "_"
            [ "\"a\"" ], "_"
            [ "(True, 'a')"; "(False, _)" ], "(True, _)"
            [ "(True, True)"; "(False, False)" ], "(True, False), (False, True)"
            [ "Just (Just True)"; "Nothing" ], "Just (Just False), Just Nothing"
            [ "[ [] ]" ], "[], [] :: _ :: _, (_ :: _) :: _"
            [ "(True, True, True)" ], "(True, True, False), (True, False, _), (False, _, _)"
            [ "Ok (Just True)" ], "Ok (Just False), Ok Nothing, Err _"
            [ "Ok (Just (Just True))" ], "Ok (Just (Just False)), Ok (Just Nothing), Ok Nothing and more"
        ] do
        rejects (branches patterns) [ lacks 1 witnesses ]

[<Fact>]
let ``a branch that nothing can reach is an error`` () =
    for patterns in
        [
            [ "_"; "«2:Just _»" ]
            [ "(True, _)"; "(False, _)"; "«2:(_, True)»" ]
            [ "0"; "«2:0»"; "_" ]
            [ "\"a\""; "«2:\"a\"»"; "_" ]
            [ "'a'"; "«2:'a'»"; "_" ]
            [ "Nothing"; "Just _"; "«2:_»" ]
            [ "[]"; "x1 :: rest"; "«2:[ 1, 2 ]»" ]
            [ "Just True"; "Just False"; "«2:Just (_ as b)»"; "Nothing" ]
            [ "a"; "«2:b»" ]
        ] do
        rejects (branches patterns) [ covered 2 ]
    // A branch that can never be chosen does not count towards the ones after it, or hide what is missing.
    rejects (branches [ "Just True"; "«2:Just True»"; "«3:Just True»" ]) [
        lacks 1 "Just False, Nothing"
        covered 2
        covered 3
    ]

[<Fact>]
let ``patterns without other branches must accept everything`` () =
    rejects "f «(Just x)» = x" [ lacks 1 "Nothing" ]
    rejects "f =\n    let\n        «Just x» = Nothing\n    in\n    x" [ lacks 1 "Nothing" ]
    rejects "f = \\«1:(Ok x)» «2:[]» -> x" [ lacks 1 "Err _"; lacks 2 "_ :: _" ]
    rejects "f ((«1:_», «2:_») as pair) = 1\ng «3:((True, _) as pair)» = 1" [ lacks 3 "(False, _)" ]
    rejects "f «0» = 1" [ lacks 1 "_" ]

[<Fact>]
let ``a mistake elsewhere does not hide missing cases, and a mistaken pattern invents none`` () =
    rejects "f x =\n    case «x» of\n        Just _ -> String.length «2:True»" [
        lacks 1 "Nothing"
        error 2 "T001" "String" "Bool"
    ]
    rejects "f x =\n    case x of\n        Just y -> 1\n        «[]» -> 2" [ error 1 "T001" "Maybe.Maybe a" "List b" ]
    rejects "f : Maybe Int -> Int\nf x =\n    case x of\n        Just y -> 1\n        «[]» -> 2" [
        error 1 "T001" "Maybe.Maybe Int" "List a"
    ]
    rejects "f x =\n    case x of\n        Just y «z» -> 1" [
        error 1 "R008" "1 constructor argument" "2 constructor arguments"
    ]
    rejects "f =\n    case «missing» of\n        Just y -> 1" [
        error 1 "R001" "value in scope" "unknown value 'missing'"
    ]
    rejects "f x = case «1:x» of\n        True -> case «2:x» of\n            False -> 1\ng «3:(Just y)» = y" [
        lacks 1 "False"
        lacks 2 "True"
        lacks 3 "Nothing"
    ]

[<Fact>]
let ``a type that hides its constructors needs a branch for everything`` () =
    let hidden = signatures "app" "A" coreModules "module A exposing (Token)\ntype Token = Token | Other\n"
    let text =
        "module M exposing (..)\nimport A exposing (Token)\nf : Maybe Token -> Int\nf x = case x of\n        Just _ -> 1\n        Nothing -> 2\n"
    Assert.Empty(snd (runWith [ hidden ] text))
    let shown = app "B" "type Shape = Circle Int | Square\n"
    let fixture = inModule "import B exposing (Shape(..))\nf x = case «x» of\n        Circle _ -> 1"
    sameErrors fixture [ lacks 1 "Square" ] (snd (runWith [ shown ] fixture.Text))

/// A value of the small type below.
type private Node = Node of string * Node list
type private Shape =
    | Anything
    | Shape of string * Shape list

/// Judges a set of branches by trying every value, which the checker never does.
[<Fact>]
let ``answers agree with trying every value`` () =
    // type T = A | B T | C T T, cut off at two levels, where anything deeper behaves like `_`.
    let rec values depth =
        if depth = 0 then
            [ "A", [] ]
        else
            let inner = values (depth - 1)
            [
                yield "A", []
                for a in inner -> "B", [ a ]
                for a in inner do
                    for b in inner -> "C", [ a; b ]
            ]
        |> List.map (fun (name, parts) -> Node(name, parts))
    let everything = values 3
    for seed in 1..400 do
        let random = Random(seed: int)
        let rec pattern depth =
            match random.Next(if depth = 0 then 2 else 5) with
            | 0 -> Anything
            | 1 -> Shape("A", [])
            | 2 -> Shape("B", [ pattern (depth - 1) ])
            | _ -> Shape("C", [ pattern (depth - 1); pattern (depth - 1) ])
        let rec write pattern =
            match pattern with
            | Anything -> "_"
            | Shape(name, []) -> name
            | Shape(name, parts) -> "(" + String.Join(" ", name :: List.map write parts) + ")"
        let rec accepts pattern (Node(name, parts)) =
            match pattern with
            | Anything -> true
            | Shape(wanted, inner) -> wanted = name && List.forall2 accepts inner parts
        let patterns = [ for _ in 1 .. random.Next(1, 8) -> pattern 2 ]
        let mutable left = everything
        let unreachable = [
            for pattern in patterns do
                let taken, rest = left |> List.partition (accepts pattern)
                left <- rest
                taken.IsEmpty
        ]
        let body = String.Join("\n", patterns |> List.map (fun pattern -> $"        {write pattern} -> 0"))
        let _, diagnostics =
            runWith [] $"module M exposing (..)\ntype T = A | B T | C T T\nf x =\n    case x of\n{body}\n"
        let found =
            diagnostics
            |> List.filter (fun item -> item.Code = "C002")
            |> List.map (fun item -> item.Range.Start.Line - 5)
            |> Set.ofList
        let wanted = unreachable |> List.indexed |> List.filter snd |> List.map fst |> Set.ofList
        Assert.Equal<Set<int>>(wanted, found)
        Assert.Equal(not left.IsEmpty, diagnostics |> List.exists (fun item -> item.Code = "C001"))

[<Fact>]
let ``wide and long patterns finish on a small stack`` () =
    let union = String.Join(" | ", [ for index in 1..200 -> $"C{index} Int" ])
    let all = String.Join("\n", [ for index in 1..200 -> $"        C{index} _ -> {index}" ])
    let literals = String.Join("\n", [ for index in 1..400 -> $"        {index} -> {index}" ])
    let long = "[" + String.Join(", ", Seq.replicate 1_000 "_") + "]"
    let body =
        $"type Wide = {union}\nf x = case x of\n{all}\ng x = case x of\n{literals}\n        _ -> 0\nh x = case x of\n        {long} -> 1\n        _ -> 2"
    let mutable failure: exn = null
    let thread =
        Threading.Thread(
            (fun () ->
                try
                    accepts body
                with error ->
                    failure <- error),
            1024 * 1024
        )
    thread.Start()
    thread.Join()
    if not (isNull failure) then raise failure

[<Fact>]
let ``a whole number must fit where it is an Int`` () =
    let tooBig mark found = error mark "T004" "Int from -9223372036854775808 to 9223372036854775807" found
    accepts "a : Int\na = 9223372036854775807\nb : Int\nb = -9223372036854775808\nc : Float\nc = 9223372036854775808"
    // Its users decide what this one is.
    accepts "d = 9223372036854775808"
    rejects "a : Int\na = «9223372036854775808»" [ tooBig 1 "9223372036854775808" ]
    rejects "a : Int\na = «-9223372036854775809»" [ tooBig 1 "-9223372036854775809" ]
    rejects "f x = case x of\n        «9223372036854775808» -> 1\n        _ -> 2" [ tooBig 1 "9223372036854775808" ]
    // Nothing decides, and then it is an Int.
    rejects "a = (\\_ -> 'x') «9223372036854775808»" [ tooBig 1 "9223372036854775808" ]
