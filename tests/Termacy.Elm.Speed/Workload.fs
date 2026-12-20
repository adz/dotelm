/// Writes the 100,000-line application that the speed limits are stated for: 100 modules of 1,000 lines.
module Termacy.Elm.Speed.Workload

open System

let seed = 20261220
let lines = 1000

/// Kinds of code, each with the value it makes from the one before it, so that nothing is left unused.
let private templates: (int -> int -> string list) array =
    let value index body = [ $"v{index} : Int"; $"v{index} ="; $"    {body}" ]
    [| // A union of its own, taken apart by a recursive function without a signature.
        fun i k ->
            [
                $"type Shape{i}"
                $"    = Circle{i} Int"
                $"    | Box{i} Int Int"
                $"    | Group{i} (List Shape{i})"
                $"area{i} shape ="
                "    case shape of"
                $"        Circle{i} r ->"
                $"            r * r * {k}"
                $"        Box{i} w h ->"
                "            w * h"
                $"        Group{i} items ->"
                $"            List.sum (List.map area{i} items)"
            ]
            @ value i $"area{i} (Group{i} [ Circle{i} v{i - 1}, Box{i} {k} v{i - 1} ])"
        // Nested library types.
        fun i k ->
            [
                $"pick{i} found ="
                "    case found of"
                "        Just (Ok (first :: _)) ->"
                "            first"
                "        Just (Ok []) ->"
                $"            {k}"
                "        Just (Err message) ->"
                "            String.length message"
                "        Nothing ->"
                "            0"
            ]
            @ value i $"pick{i} (Just (Ok [ v{i - 1}, {k} ])) + pick{i} (Just (Err \"none\")) + pick{i} Nothing"
        // Open and closed records, and updates.
        fun i k ->
            [
                $"type alias Row{i} ="
                "    { name : String"
                "    , count : Int"
                "    , tags : List String"
                "    }"
                $"grow{i} r ="
                $"    {{ r | count = r.count + {k} }}"
                $"size{i} : Row{i} -> Int"
                $"size{i} row ="
                "    row.count + List.length row.tags + String.length row.name"
            ]
            @ value i $"size{i} (grow{i} (Row{i} \"row\" v{i - 1} [ \"a\", \"b\" ]))"
        // Constrained variables, inferred.
        fun i k ->
            [
                $"least{i} a b ="
                "    if a < b then"
                "        a"
                "    else"
                "        b"
                $"join{i} a b ="
                "    a ++ b ++ a"
            ]
            @ value
                i
                $"least{i} v{i - 1} {k} + String.length (join{i} (least{i} \"a\" \"b\") \"c\") + List.length (join{i} [ 1 ] [ 2 ])"
        // Functions over functions.
        fun i k ->
            [
                $"twice{i} f ="
                "    f >> f"
                $"fold{i} step start items ="
                "    case items of"
                "        [] ->"
                "            start"
                "        item :: rest ->"
                $"            fold{i} step (step item start) rest"
            ]
            @ [
                $"v{i} : Int"
                $"v{i} ="
                $"    [ v{i - 1}, {k}, 3 ]"
                $"        |> List.map (twice{i} (\\n -> n + {k}))"
                $"        |> fold{i} (+) 0"
            ]
        // One local function used at two types.
        fun i k ->
            [
                $"both{i} x ="
                "    let"
                "        pair y ="
                "            ( y, x )"
                "        ( number, _ ) ="
                $"            pair {k}"
                "        ( text, _ ) ="
                "            pair \"text\""
                "    in"
                "    ( number + String.length text, x )"
            ]
            @ value i $"Tuple.first (both{i} v{i - 1}) + Tuple.second (both{i} v{i - 1})"
        // Functions that call one another.
        fun i k ->
            [
                $"even{i} n ="
                "    if n <= 0 then"
                "        True"
                "    else"
                $"        odd{i} (n - 1)"
                $"odd{i} n ="
                "    if n <= 0 then"
                "        False"
                "    else"
                $"        even{i} (n - 1)"
            ]
            @ value i $"if even{i} v{i - 1} && not (odd{i} {k}) then 1 else v{i - 1}"
        // A library with type parameters that must be comparable.
        fun i k ->
            [
                $"index{i} : List ( String, Int ) -> Dict String Int"
                $"index{i} pairs ="
                "    List.foldl (\\( key, count ) all -> Dict.insert key (count + Maybe.withDefault 0 (Dict.get key all)) all) Dict.empty pairs"
            ]
            @ value i $"Dict.values (index{i} [ ( \"a\", v{i - 1} ), ( \"b\", {k} ) ]) |> List.sum"
    |]

/// A module's code after its own first lines, filled to exactly the length asked for.
let private body (random: Random) count first =
    let written = ResizeArray<string>([ "v0 : Int"; "v0 ="; $"    {first}" ])
    let mutable index = 1
    let mutable more = true
    while more do
        let next = templates.[random.Next templates.Length] index (random.Next(1, 100))
        if written.Count + next.Length + 4 <= count then
            written.AddRange next
            index <- index + 1
        else
            more <- false
    while written.Count < count - 1 do
        written.Add $"u{index} = v{index - 1} + {index}"
        written.Add $"v{index} = u{index} * 2"
        index <- index + 1
    if written.Count < count then written.Add $"last = v{index - 1}"
    List.ofSeq written

let private whole head random first = String.Join("\n", head @ body random (lines - List.length head) first) + "\n"

/// What `Root` offers, in each of the versions the scenarios switch between.
type Root =
    | Plain
    | WithReady
    | TextValue

let root version =
    let fields, made =
        match version with
        | Plain -> "value : Int, name : String", "value = n, name = \"root\""
        | WithReady -> "value : Int, name : String, ready : Bool", "value = n, name = \"root\", ready = True"
        | TextValue -> "value : String, name : String", "value = String.fromInt n, name = \"root\""
    whole
        [
            "module Root exposing (Payload, make)"
            "import Dict exposing (Dict)"
            $"type alias Payload = {{ {fields} }}"
            "make : Int -> Payload"
            "make n ="
            $"    {{ {made} }}"
        ]
        (Random seed)
        "7"

let private branchName index = $"Branch%02d{index}"
let private leafName index = $"Leaf%03d{index}"

/// The line of a branch that uses Root's value as a number.
let branchUse = 8
let private branch index =
    whole
        [
            $"module {branchName index} exposing (forward, made)"
            "import Dict exposing (Dict)"
            "import Root"
            "forward : Root.Payload -> Root.Payload"
            "forward payload ="
            "    payload"
            "made = Root.make 1"
            "seen = made.value + 1"
        ]
        (Random(seed + 1 + index))
        "seen"

/// The versions of a leaf's private line.
type Leaf =
    | One
    | Two
    | Wrong
let leaf version index =
    let change =
        match version with
        | One -> "    1"
        | Two -> "    2"
        | Wrong -> "    True"
    let home = branchName (index / 10)
    whole
        [
            $"module {leafName index} exposing (payload, again)"
            "import Dict exposing (Dict)"
            $"import {home}"
            $"payload = {home}.forward {home}.made"
            $"again = {home}.forward >> {home}.forward"
            "changing : Int"
            "changing ="
            change
        ]
        (Random(seed + 100 + index))
        "changing"

/// The whole application: module names and their text.
let application: (string * string) list = [
    yield "Root", root Plain
    for index in 0..8 do
        yield branchName index, branch index
    for index in 0..89 do
        yield leafName index, leaf One index
]
