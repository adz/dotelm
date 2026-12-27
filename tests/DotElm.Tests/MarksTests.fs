/// A finished program writes into values that nobody else has. It must give what one that always copies gives.
module DotElm.Tests.MarksTests

open System
open System.IO
open System.Security.Cryptography
open System.Text
open DotElm
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

let private started home text names =
    let program = running [ source home text ]
    names |> List.map (fun name -> program.Show(home, name))

/// The first characters of the hash of each line. The whole answers are 4 MB.
let private hashes (answer: string) =
    answer.Split "\\n"
    |> Array.map (fun line -> Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes line)).Substring(0, 8))
    |> List.ofArray

/// Many programs that keep old values while they make new ones. What they have to give was written down when there was
/// a
/// compiler that never changed a value in place.
[<Fact>]
let ``a program that changes values in place gives what one that copies gives`` () =
    let folder = Path.Combine(root, "tests/elm/marks")
    let expected = [
        for line in File.ReadAllLines(Path.Combine(folder, "holders-answers.txt")) ->
            let words = line.Split ' ' |> List.ofArray
            words.Head, words.Tail
    ]
    let works = [
        for seed in 1 .. expected.Length - 1 -> $"\n\n\nwork{seed} : String\nwork{seed} =\n    work {seed * 7919}\n"
    ]
    let text = File.ReadAllText(Path.Combine(folder, "Holders.elm")) + String.Concat works
    let answers = started "Holders" text (List.map fst expected)
    for (name, expected), answer in List.zip expected answers do
        let found = hashes answer
        if found <> expected then
            let version = List.zip expected found |> List.findIndex (fun (one, other) -> one <> other)
            let line = answer.Split "\\n" |> Array.item version
            failwith $"{name}, line {version}:\n{line}"

/// Counts in the array of a record. The helper says nothing about its types, so it takes any record with these fields,
/// and it reads the array twice.
let private counting =
    """module Counting exposing (..)

import Array


work : String
work =
    let
        add n model =
            let
                place =
                    modBy 1000 n
            in
            { model
                | counts = Array.set place (Maybe.withDefault 0 (Array.get place model.counts) + 1) model.counts
                , total = model.total + 1
            }

        done =
            List.foldl add { counts = Array.repeat 1000 0, total = 0 } (List.range 1 20000)
    in
    String.fromInt (done.total + Array.foldl (+) 0 done.counts)
"""

[<Fact>]
let ``a helper without annotation changes the array of a record in place`` () =
    let program = Generated.Running(image [ source "Counting" counting ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    program.Start()
    let taken = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("\"40000\"", program.Show("Counting", "work"))
    // Each of the 20,000 steps would copy 8,000 bytes.
    Assert.True(taken < 20_000_000L, $"{taken} bytes")

/// `worth` takes any record with these fields, and the functions inside it use the types of what is in them.
let private inner =
    """module Inner exposing (..)

import Dict exposing (Dict)
import Set exposing (Set)


type alias Uses =
    { passed : List ( Int, String ), updated : Set String, aliases : List ( String, String ) }


spread : Dict Int Uses -> Dict Int (Set String)
spread uses =
    let
        renamed ( name, old ) found =
            if Set.member name found then
                Set.insert old found

            else
                found

        worth _ found =
            found.passed
                |> List.filter (\( number, _ ) -> number > 1)
                |> List.foldl (Tuple.second >> Set.insert) found.updated
                |> (\all -> found.aliases |> List.foldl renamed all)
    in
    Dict.map worth uses


work : String
work =
    Dict.fromList
        [ ( 1, { passed = [ ( 1, "a" ), ( 2, "b" ) ], updated = Set.singleton "c", aliases = [ ( "c", "d" ) ] } ) ]
        |> spread
        |> Dict.values
        |> List.concatMap Set.toList
        |> String.join " "
"""

[<Fact>]
let ``a function inside a helper for any record knows the types of that helper`` () =
    Assert.Equal<string list>([ "\"b c d\"" ], started "Inner" inner [ "work" ])

/// The first has types without end, and the second a function that is made again for one record.
[<Theory>]
[<InlineData("Nested", "\"5 5 5\"")>]
[<InlineData("Kept", "\"1777\"")>]
let ``a program with unusual types is made and gives its answer`` name answer =
    let text = File.ReadAllText(Path.Combine(root, $"tests/DotElm.Tests/fixtures/types/src/{name}.elm"))
    Assert.Equal<string list>([ answer ], started name text [ "work" ])

[<Fact>]
let ``a function for any record is valid .NET code when only .NET calls it`` () =
    let text =
        """module Anything exposing (..)


type alias Counted a =
    { a | total : Int, inner : { left : Int } }


next : Counted a -> ( Counted a, { left : Int } )
next model =
    ( { model | total = model.total + 1 }, model.inner )
"""
    image [ source "Anything" text ] |> ignore

/// Types with one case that has one value, in the ways that could go wrong when a finished program leaves them out.
let private wrappers =
    """module Wrappers exposing (..)

import Dict


type Id = Id Int


type Box a = Box a


type Tagged tag a = Tagged a


type Parser a = Parser (String -> Maybe ( a, String ))


type Chain = Chain (List Chain)


type Shown = Shown Int


type Counter = Counter { count : Int, last : Id }


type Outer = Outer (Box (Tagged Id (List Id)))


number : Id -> Int
number (Id n) =
    n


mapBox : (a -> b) -> Box a -> Box b
mapBox change (Box item) =
    Box (change item)


next : Counter -> Counter
next (Counter counter) =
    Counter { counter | count = counter.count + 1, last = Id counter.count }


run : Parser a -> String -> Maybe ( a, String )
run (Parser parse) text =
    parse text


character : Parser Char
character =
    Parser String.uncons


both : Parser a -> Parser b -> Parser ( a, b )
both first second =
    Parser
        (\text ->
            case run first text of
                Just ( one, rest ) ->
                    run second rest |> Maybe.map (\( two, end ) -> ( ( one, two ), end ))

                Nothing ->
                    Nothing
        )


depth : Chain -> Int
depth (Chain inner) =
    1 + List.foldl (depth >> max) 0 inner


total : Outer -> Int
total outer =
    case outer of
        Outer (Box (Tagged [])) ->
            0

        Outer (Box (Tagged ((Id 7) :: _))) ->
            -1

        Outer (Box (Tagged ids)) ->
            List.sum (List.map number ids)


work : String
work =
    let
        ids =
            List.map Id (List.range 1 5)

        counter =
            Counter { count = 0, last = Id 9 }

        later =
            next (next counter)

        named =
            Dict.fromList [ ( 1, Box (Id 4) ), ( 2, Box (Id 5) ) ]
    in
    String.join " "
        [ String.fromInt (total (Outer (Box (Tagged ids))))
        , String.fromInt (total (Outer (Box (Tagged (Id 7 :: ids)))))
        , String.fromInt (total (Outer (Box (Tagged []))))
        , if ids == List.map Id [ 1, 2, 3, 4, 5 ] && Box (Id 1) /= Box (Id 2) && counter /= later then "same" else "not"
        , if next counter == next counter then "again" else "not"
        , String.fromInt (depth (Chain [ Chain [], Chain [ Chain [] ] ]))
        , run (both character character) "abc" |> Maybe.map (\( _, rest ) -> rest) |> Maybe.withDefault "none"
        , mapBox (\(Id n) -> Shown (n * 2)) (Box (Id 21)) |> Debug.toString
        , Dict.get 2 named |> Maybe.map (\(Box id) -> number id) |> Maybe.withDefault 0 |> String.fromInt
        ]
"""

[<Fact>]
let ``a finished program without the objects of wrappers gives the same`` () =
    let expected = "\"15 -1 0 same again 3 c Box (Shown 42) 5\""
    Assert.Equal<string list>([ expected ], started "Wrappers" wrappers [ "work" ])

/// `Array` is made of the same blocks, so what is kept is compared with a list, which is not.
let private flatArrays =
    """module Flats exposing (..)

import Array exposing (Array)
import FlatArray exposing (FlatArray)


type alias Both =
    { flat : FlatArray Int, tree : Array Int, seed : Int, kept : List ( FlatArray Int, List Int ) }


scattered : Int -> Int
scattered n =
    modBy 1000003 (n * 7919 + 12345)


step : Int -> Both -> Both
step _ both =
    let
        seed =
            scattered both.seed

        place =
            modBy 23 seed - 2

        changed =
            { both | seed = seed }
    in
    case modBy 9 (seed // 7) of
        0 ->
            { changed | flat = FlatArray.push seed both.flat, tree = Array.push seed both.tree }

        1 ->
            { changed | kept = ( both.flat, Array.toList both.tree ) :: List.take 5 both.kept }

        2 ->
            { changed
                | flat = FlatArray.slice (modBy 2 seed) -1 both.flat
                , tree = Array.slice (modBy 2 seed) -1 both.tree
            }

        3 ->
            { changed
                | flat = FlatArray.append both.flat both.flat |> FlatArray.slice 0 20
                , tree = Array.append both.tree both.tree |> Array.slice 0 20
            }

        4 ->
            { changed | flat = FlatArray.map (\n -> n + 1) both.flat, tree = Array.map (\n -> n + 1) both.tree }

        5 ->
            { changed | flat = FlatArray.indexedMap (+) both.flat, tree = Array.indexedMap (+) both.tree }

        _ ->
            { changed | flat = FlatArray.set place seed both.flat, tree = Array.set place seed both.tree }


same : ( FlatArray Int, Array Int ) -> Bool
same ( flat, tree ) =
    (FlatArray.toList flat == Array.toList tree)
        && (FlatArray.length flat == Array.length tree)
        && (FlatArray.isEmpty flat == Array.isEmpty tree)
        && List.all (\n -> FlatArray.get n flat == Array.get n tree) (List.range -2 25)
        && (flat == FlatArray.fromList (Array.toList tree))


isKept : ( FlatArray Int, List Int ) -> Bool
isKept ( flat, items ) =
    FlatArray.toList flat == items


work : String
work =
    let
        start =
            { flat = FlatArray.initialize 5 identity, tree = Array.initialize 5 identity, seed = 1, kept = [] }

        go count both =
            if count == 0 then
                "same"

            else if same ( both.flat, both.tree ) && List.all isKept both.kept then
                go (count - 1) (step count both)

            else
                "different with " ++ String.fromInt count ++ " to go"
    in
    if FlatArray.isEmpty (FlatArray.repeat -3 'a') && FlatArray.empty == FlatArray.fromList [ 'a' ] |> not then
        go 3000 start

    else
        "wrong at the edges"
"""

[<Fact>]
let ``a flat array gives what Array gives, also when old ones are kept`` () =
    Assert.Equal<string list>([ "\"same\"" ], started "Flats" flatArrays [ "work" ])

/// Each of these holds functions of its own while it takes apart what calls give, so both steps that make up names for
/// values have some in the same method. How many of each differs, so that numbers of the two meet somewhere.
let private holding =
    let one name functions choices =
        let letters = [ for number in 1..functions -> $"found{number}" ]
        let found letter = $"        {letter} id =\n            Dict.get id table |> Maybe.withDefault [ wanted ]\n"
        let others number =
            $"        others{number} =\n            case Dict.get (wanted ++ \"{number}\") table of\n"
            + "                Just items ->\n                    items\n\n"
            + "                Nothing ->\n                    Dict.keys table\n"
        let results = [
            for number in 1..choices do
                for letter in letters -> $"List.concatMap {letter} others{number}"
        ]
        $"{name} table wanted =\n    let\n"
        + String.concat "\n" (List.map found letters @ List.map others [ 1..choices ])
        + "    in\n    "
        + String.concat " ++ " results
        + "\n"
    let all = [ for number in 1..90 -> $"held{number}", (if number <= 30 then 3, 1 else 1, 3) ]
    let calls = all |> List.map (fun (name, _) -> $"{name} start \"a\"") |> String.concat ", "
    "module Holding exposing (..)\n\nimport Dict exposing (Dict)\n\n\n"
    + "start =\n    Dict.fromList [ ( \"a1\", [ \"b\" ] ), ( \"b\", [ \"c\" ] ) ]\n\n\n"
    + $"work =\n    [ {calls} ]\n\n\n"
    + String.concat "\n\n" [ for name, (functions, choices) in all -> one name functions choices ]

[<Fact>]
let ``values that steps make up names for keep apart`` () =
    let answers = started "Holding" holding [ "work" ]
    // `others1` finds [ "b" ], and `others2` and `others3` find nothing and give the keys, [ "a1", "b" ].
    let first = [ for _ in 1..30 -> "[\"c\",\"c\",\"c\"]" ]
    let rest = [ for _ in 1..60 -> "[\"c\",\"b\",\"c\",\"b\",\"c\"]" ]
    Assert.Equal<string list>([ "[" + String.concat "," (first @ rest) + "]" ], answers)

/// `start` and `add` are called from .NET, which may use the same value as often as it likes.
let private hosted =
    """module Hosted exposing (..)

import Array exposing (Array)


type alias Model =
    { counts : Array Int, total : Int }


type Tree
    = Leaf
    | Node Tree Int Tree


start : Model
start =
    { counts = Array.repeat 3 0, total = 0 }


add : Int -> Model -> Model
add place model =
    { model | counts = Array.set place 1 model.counts, total = model.total + 1 }


tree : Tree
tree =
    Node Leaf 1 Leaf


grow : Tree -> Tree
grow found =
    case found of
        Leaf ->
            Leaf

        Node left value right ->
            Node left (value + 1) right
"""

[<Fact>]
let ``a value that other .NET code still has is not changed`` () =
    let program = running [ source "Hosted" hosted ]
    let home = program.Assembly.GetType "Hosted"
    let shown (value: obj) =
        typeof<Display>.GetMethod("Of").MakeGenericMethod(value.GetType()).Invoke(null, [| value |]) :?> string
    let call name (given: obj list) = home.GetMethod(name: string).Invoke(null, List.toArray given)
    let start, tree = home.GetProperty("start").GetValue null, home.GetProperty("tree").GetValue null
    let before = program.Show("Hosted", "start"), program.Show("Hosted", "tree")
    let once = call "add" [ 1L; start ]
    call "add" [ 2L; once ] |> ignore
    call "grow" [ tree ] |> ignore
    Assert.Equal(before, (program.Show("Hosted", "start"), program.Show("Hosted", "tree")))
    Assert.Equal<string>("{ counts = Array.fromList [0,1,0], total = 1 }", shown once)
