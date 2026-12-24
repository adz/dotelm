/// The Elm version finds the same in every module: what names mean, every type, missing cases, what importers see,
/// and every error.
module DotElm.Tests.ElmCheckingTests

open System
open System.IO
open System.Text.RegularExpressions
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

type LanguageTypes = {
    Int: GlobalName
    Float: GlobalName
    Bool: GlobalName
    Char: GlobalName
    String: GlobalName
    List: GlobalName
}

/// What Context.elm calls the surroundings of a module.
type Surroundings = {
    Home: ModuleId
    Path: string
    Problems: Diagnostic list
    Damage: (ParseDamage * DiagnosticId list) list
    Visible: Map<string list, ModuleId>
    Dependencies: Map<ModuleId, Dependency>
    Origins: Map<ModuleId, Map<string, Related>>
    Defaults: Import list
    Language: LanguageTypes
    Headers: Map<GlobalName, TypeInfo>
    Hidden: Set<ModuleId>
    Primitives: Map<string, TypeInfo>
    Added: Map<string, ValueInfo>
    KernelViews: Map<string, Map<string list, ValueInfo>>
    AllowOperators: bool
    AllowKernel: bool
    AllowPorts: bool
    AllowForeign: bool
    LastCounts: bool
    PortRules: PortRule list
    PortPayload: PayloadPolicy
}

let private surroundings (context: ModuleContext) = {
    Home = context.Source.Id
    Path = context.Source.Path
    Problems = context.Problems
    Damage = context.Damage
    Visible = context.VisibleModules
    Dependencies = context.Dependencies
    Origins =
        context.Origins
        |> Map.map (fun _ all ->
            Map.ofList [
                for KeyValue(key, related) in all do
                    match key with
                    | OriginKey.Value name -> name.Name, related
                    | _ -> ()
            ])
    Defaults = context.Defaults
    Language = {
        Int = context.Primitives[Primitive.Int]
        Float = context.Primitives[Primitive.Float]
        Bool = context.Primitives[Primitive.Bool]
        Char = context.Primitives[Primitive.Char]
        String = context.Primitives[Primitive.String]
        List = context.Primitives[Primitive.List]
    }
    Headers = context.TypeHeaders
    Hidden = context.Hidden
    Primitives = context.PrimitiveScope |> Map.map (fun _ name -> context.TypeHeaders[name])
    Added = context.AddedValues
    KernelViews = context.KernelViews
    AllowOperators = context.AllowOperators
    AllowKernel = context.AllowKernel
    AllowPorts = context.AllowPorts
    AllowForeign = context.AllowForeign
    LastCounts = (context.RepeatedImports = RepeatedImports.LastCounts)
    PortRules = context.PortRules
    PortPayload = context.PortPayload
}

/// What Resolve.elm calls a resolved module.
type Resolution = {
    Surface: Surface
    Exports: ExportSelection
    Types: Map<string, TypeInfo>
    Operators: Map<string, ResolvedOperator>
    Statics: Map<string, ValueInfo>
    Origins: Map<OriginKey, Related>
    Groups: BindingGroup<unit> list
    Mentions: Mention array
    Errors: Diagnostic list
}

let private resolution (result: StageResult<ResolvedModule>) =
    let resolved = result.Value
    {
        Surface = resolved.Surface
        Exports = resolved.Exports
        Types = Map.ofList [ for KeyValue(name, info) in resolved.Types -> name.Name, info ]
        Operators = resolved.Operators
        Statics = resolved.StaticValues
        Origins = resolved.Origins
        Groups = resolved.Groups
        Mentions = resolved.Mentions
        Errors = result.Diagnostics
    }

/// What Infer.elm calls a module with its types.
type Typing = {
    Groups: BindingGroup<Type> list
    Variables: TypeVariable list
    Schemes: Map<int, Scheme>
    Quantifiers: Map<int, int list>
    Instantiations: Map<int, Type list>
    Unknowns: Set<DiagnosticId>
    Errors: Diagnostic list
}

let private typing (found: Candidate) errors =
    let sorted items = Map.ofSeq (items |> Seq.map (fun (KeyValue(id: int, item)) -> id, item))
    {
        Groups = found.Groups
        Variables = found.Variables.Values |> Seq.sortBy _.Id |> List.ofSeq
        Schemes = sorted found.Schemes
        Quantifiers = sorted found.Quantifiers
        Instantiations = sorted found.Instantiations
        Unknowns = found.Unknowns
        Errors = errors
    }

let private resolving = lazy (InElm.typesOf "Resolve" "resolve")
let private checking = lazy (InElm.typesOf "Checking" "check")

/// What Checking.elm gives.
type Checked = { Resolved: Resolution; Typed: Typing; Dependency: Dependency; Errors: Diagnostic list }

let private lowering = lazy (InElm.typesOf "Lowered" "lowered")
let private meanings = lazy (ElmValues.toElm (fst lowering.Value).Head (Bootstrap.meanings Libraries.catalog.Value))
let private libraryOffers = lazy (snd (Libraries.coreOf []))
let private libraryOffersInElm = lazy (ElmValues.toElm (List.item 1 (fst lowering.Value)) libraryOffers.Value)

let private core found = Core.Lower.run (Bootstrap.meanings Libraries.catalog.Value) libraryOffers.Value found

let private same (context: ModuleContext) (report: ParseReport) =
    let text = context.Source.Text
    match report.Tree with
    | None -> ()
    | Some tree ->
        let demand target expected actual =
            match ElmValues.difference target "" expected actual with
            | Some difference -> failwith $"{difference}\nin {context.Source.Path}\n{text}"
            | None -> ()
        let given, _ = resolving.Value
        let surrounding = ElmValues.toElm given[0] (surroundings context)
        let names = InElm.call "Resolve" "resolve" [ surrounding; InElm.call "Parsing" "parse" [ text ] ]
        let theirs = InElm.call "Checking" "check" [ surrounding; names.GetType().GetField("Item0").GetValue names ]
        let resolved = Resolve.run context tree
        let inferred = Infer.run resolved.Value
        let candidate, result = Checker.examine context tree
        theirs
        |> demand (snd checking.Value) {
            Resolved = resolution resolved
            Typed = typing candidate inferred.Diagnostics
            Dependency = result.Dependency
            Errors = result.Diagnostics
        }
        match result.Checked with
        | None -> ()
        | Some found ->
            let offered = theirs.GetType().GetField("dependency").GetValue theirs
            let contract = offered.GetType().GetField("Item0").GetValue offered
            Assert.Equal(
                Text.Encoding.UTF8.GetString(Interfaces.canonical found.Interface),
                InElm.call "Interfaces" "canonical" [ contract ] :?> string
            )
            InElm.call "Lowered" "lowered" [ meanings.Value; libraryOffersInElm.Value; surrounding; text; theirs ]
            |> demand (snd lowering.Value) (Some(Result<Core.Module, string list>.Ok(core found)))

/// The surroundings of a text in a project that has the libraries.
let private contextOf source =
    match Session.examine (withLibraries ()) source with
    | report, Some candidate -> Some(candidate.Resolved.Context, report)
    | _ -> None

let private sources =
    lazy
        [
            for folder in [ "src"; "examples"; "tests/elm" ] do
                for path in Directory.GetFiles(Path.Combine(root, folder), "*.elm", SearchOption.AllDirectories) do
                    let text = File.ReadAllText path
                    if (Parser.parsePartial text).Tree.IsSome then moduleOf text
            for KeyValue(_, source) in Session.sources (withLibraries ()) do
                source
        ]

[<Fact>]
let ``every Elm file here checks the same`` () =
    for source in sources.Value do
        contextOf source |> Option.iter (fun (context, report) -> same context report)

/// Things that few files have, and a few names that many of them share.
let private rare = [
    String.concat "\n" [
        "port module M exposing (a, f, T(..), R, (+++), send)"
        "import Platform.Cmd exposing (Cmd)"
        "import Json.Encode as E"
        "import Dict as E exposing (Dict)"
        "port send : E.Value -> Cmd msg"
        "port other : List { a : Int } -> Cmd msg"
        "port third : T -> Cmd msg"
        "port fifth : E.Value -> Cmd Int"
        "port fourth : (Int -> msg) -> Sub msg"
        "infix left 5 (+++) = f"
        "type T = A Int | B { x : Int } | C"
        "type alias R = { x : Int, y : T }"
        "a = f 1 2 +++ 3 * 4 - 5"
        "f x y = if x == y then R x C else if x < y then R y C else R (f x y).x (A 1)"
        "r = { x = 1, x = 2, y = B { x = 3 } }"
        ""
    ]
    String.concat "\n" [
        "module M exposing (T, make, f)"
        "type T = T Int Int"
        "invariant (T a b) -> a < b"
        "invariant (T a b) -> make a == T b c"
        "type U a = U a"
        "invariant (U a) -> g a"
        "make : Int -> T"
        "make a ="
        "    requires a > 0"
        "    ensures result == T a a"
        "    T a a"
        "f : Int -> Int"
        "f a ="
        "    requires a > 1 && result > 2"
        "    ensures result > a && a < 10 && f result == b"
        "    let"
        "        (b, c) = (a, d)"
        "        d = b"
        "        g x = h x"
        "        h y = g y"
        "    in"
        "    case a :: [ b, c ] of"
        "        [] -> 0"
        "        [ 1, x ] -> x"
        "        (T p q as t) :: _ -> p"
        "        { x, y } :: rest -> x"
        "result a ="
        "    ensures result > a"
        "    if a > 0 then"
        "        requires a > 0"
        "        a"
        "    else"
        "        ensures (a > 1)"
        "g result ="
        "    ensures result > 0"
        "    invariant result"
        "h a = requires a"
        ""
    ]
    String.concat "\n" [
        "module M exposing (T(..), V(..), f)"
        "type T = T Int"
        "invariant (T a) -> a > 0"
        "type V = V"
        "invariant V -> invariant V"
        "p a ="
        "    requires result > a"
        "    ensures result > a || p a == result"
        "    a"
        "f ="
        "    case Just (T 1) of"
        "        Just (T a b) -> a"
        "        Just T -> p"
        "        (Just (T a)) as b -> { a = b }"
        "        Nothing c -> Nothing"
        ""
    ]
    String.concat "\n" [
        "foreign module M exposing (Handle, open)"
        "type Handle"
        "invariant (Handle a) -> a > 0"
        "type Own = Own Int"
        "invariant (Own a) -> a > 0"
        "open : Own -> Handle"
        ""
    ]
    String.concat "\n" [
        "foreign module M exposing (..)"
        "type Handle"
        "type Bad = Bad"
        "open : String -> Handle"
        "read : { a : Int } -> List { b : Int }"
        "deep : { a : { b : Int } } -> Int"
        "other = 1"
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "import List exposing (..)"
        "import Set exposing (Set, map)"
        "import Maybe as List"
        "a = b"
        "b = c 1"
        "c x = a"
        "f = \\x -> \\x -> f x"
        "g (x, y) = { x | a = y, b = .a y, a = (+) } 'a' \"b\" 0x1F 1.5e3"
        "h = [ map, List.map, Set.map, Missing.map, filter ] |> foldl >> foldr"
        "k = -a ^ 2 ^ 3 == 4 == 5 < 6"
        "l = (1, 2, 3, 4)"
        "m ="
        "    ensures True"
        "    let x = x in let y = \\z -> y in x"
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "import Dict exposing (Dict, Missing(..), empty)"
        "import Set exposing (empty, Set(..))"
        "import Dict as D exposing (empty)"
        "import Nowhere exposing (thing)"
        "type alias R a = { a | x : Int }"
        "type alias S = { value : thing }"
        "a : Dict"
        "a = empty"
        "b : c"
        "b = S (D.insert 1 2 empty)"
        "b = Elm.Kernel.List.cons"
        "last : Int"
        ""
    ]
    String.concat "\n" [
        "module M exposing (T(..), R(..), S(..), f, f, g, gone, Gone, (+++))"
        "import Basics"
        "import Maybe as Basics"
        "import Result as M"
        "import Char exposing (Char(..), toCode, (+))"
        "type T a a = T a | U (T a a)"
        "type T = V"
        "type alias R = { x : S, x : b }"
        "type alias S = R"
        "f a = a"
        "g = a"
        "h (x, x) = f <| ensures x"
        "g = 2"
        "infix non 4 (==) = b"
        "infix right 4 (==) = missing"
        "k = (T, (U, T.a), [ Basics.max, Basics.withDefault, M.Ok, Char.toCode, (-) ])"
        "l = if a then { a | b = c } else if b then let a = a in a else \\{ x, y } z -> [ a.b.c, .d, -e ]"
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "import Task exposing (..)"
        "import Platform.Sub as Sub"
        "import Platform.Cmd as Sub exposing (none)"
        "import Tuple exposing (first)"
        "import Tuple exposing (first, second)"
        "import Json.Decode exposing (map, Value)"
        "import Json.Encode exposing (Value, list, int)"
        "a = map first (succeed 1) |> andThen b"
        "b x = Sub.none :: [ none, Sub.batch [], list int [ 1 ] ]"
        "c : Value -> Value"
        "c v = d v 1"
        "d v w = e v w 2"
        "e v w x = c v + a"
        "f = \\_ -> g"
        "g = h f"
        "h = \\x -> f"
        "i = let (j, p) = (p, 1) in j"
        "k ="
        "    let"
        "        s x = t"
        "        t = s 1"
        "        (l, m) = (m, n)"
        "        n = l"
        "        o = \\p -> o p"
        "    in"
        "    o"
        ""
    ]
]

/// Texts in which every name means something, so that what goes wrong is in the types.
let private typed = [
    String.concat "\n" [
        "module M exposing (..)"
        "import Dict exposing (Dict)"
        "type alias Point = { x : Int, y : Float }"
        "type alias Named a = { a | name : String }"
        "type Tree a = Leaf | Node (Tree a) a (Tree a)"
        "point = { x = 1, y = 2 }"
        "moved p = { p | x = p.x + 1, y = p.y * 2 }"
        "name : Named { b | x : Int } -> String"
        "name { name, x } = name ++ String.fromInt x"
        "both p = p.x + p.name.y"
        "other p = if p.x > 1 then { p | z = p.y } else p"
        "wrong = point.z"
        "wrong2 = { point | z = 1 }"
        "wrong3 = moved { x = 1 }"
        "wrong4 = [ point, { x = 1 }, { x = 1, y = 2, z = 3 } ]"
        "all : List (Named a) -> List String"
        "all = List.map .name"
        "twice f x = f (f x)"
        "swap ( a, b ) = ( b, a )"
        "depth tree ="
        "    case tree of"
        "        Leaf -> 0"
        "        Node left _ right -> 1 + max (depth left) (depth right)"
        "insert : comparable -> Tree comparable -> Tree comparable"
        "insert value tree ="
        "    case tree of"
        "        Leaf -> Node Leaf value Leaf"
        "        Node left here right ->"
        "            if value < here then Node (insert value left) here right"
        "            else Node left here (insert value right)"
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "f : a -> List a -> ( a, number )"
        "f item items ="
        "    let"
        "        g : a -> List a"
        "        g one = one :: item :: items"
        "        h : b -> a"
        "        h _ = item"
        "        ( first, rest ) = ( List.head (g item), List.tail items )"
        "        id x = x"
        "        pair = ( id 1, id \"a\" )"
        "        { left, right } = { left = 1.5, right = 'c' }"
        "        same = g (h \"text\")"
        "    in"
        "    case ( first, pair ) of"
        "        ( Just ((_) as x), ( 1, \"a\" ) ) -> ( x, 2 )"
        "        ( Nothing, ( n, _ ) ) -> ( item, n )"
        "        _ -> ( h left, 3 )"
        "rigid : a -> b -> a"
        "rigid a b = b"
        "rigid2 : number -> number"
        "rigid2 a = a ++ a"
        "apply f = f 1 \"a\""
        "loop x = x x"
        "bad = f 1"
        "bad2 = f 1 [ \"a\" ] 2 3"
        "join a b = a ++ b"
        "order a b = ( a < b, a == b )"
        "joined a b = if a < b then a ++ b else b"
        "numbers = [ 1, 2.5, 3 ]"
        "use = ( joined \"a\" \"b\", joined [ 1 ] [ 2 ], joined 1 2 )"
        "negative = -\"a\""
        "negative2 a = -a + a / 2 + a // 2"
        "curried = \\a b -> \\{ c } -> a + b + c"
        "used = curried 1 2 { c = 3, d = 4 }"
        "used2 = List.map (\\x y -> x) [ 1 ] |> List.map ((|>) \"a\")"
        "result a ="
        "    ensures result a > a"
        "    a"
        "chars : List Char -> String"
        "chars = List.foldl (\\c all -> all ++ String.fromChar c) \"\""
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "infix left 6 (+++) = plus"
        "infix left 6 (***) = one"
        "infix left 6 (---) = generic"
        "plus a b = a + b"
        "one a = [ a ]"
        "generic a = a"
        "even n = n == 0 || odd (n - 1)"
        "odd n = n /= 0 && even (n - 1)"
        "first : { r | a : { s | b : t } } -> t"
        "first r = r.a.b"
        "second = first { a = { b = 1, c = 2 }, d = 3 }"
        "third = first { a = { c = 2 } }"
        "fourth r = [ r.a, r.b, first r ]"
        "fifth r = ( { r | a = 1 }, r.a \"x\" )"
        "sixth r s = if True then { r | a = 1 } else { s | b = 2 }"
        "seventh r s = [ r, s, { a = 1, b = 2 } ] == [ { r | c = 3 } ]"
        "eighth r = if True then r else { r | a = r }"
        "ninth = ( \\r -> r.x, .x, { x = .y } )"
        "tenth = List.map .x [ { x = 1 }, { y = 2 } ]"
        ""
    ]
    String.concat "\n" [
        "module M exposing (..)"
        "rest : { r | x : Int } -> r"
        "rest r = rest r"
        "grow : r -> { r | x : Int }"
        "grow r = grow r"
        "stuck : () -> a"
        "stuck unit = stuck unit"
        "plain : a -> a"
        "plain a = if True then rest (stuck ()) else a"
        "text = rest (stuck ()) ++ \"a\""
        "number = rest (stuck ()) + 1"
        "direct = if True then rest (stuck ()) else \"a\""
        "inside = ( rest (stuck ()), 1 ) < ( rest (stuck ()), 2 )"
        "hidden = (grow { x = \"a\" }).x ++ \"b\""
        "hidden2 = (grow { x = \"a\" }).x + 1"
        "scopes r ="
        "    let"
        "        h s = ( s.b, [ s, r ], r.a )"
        "        k s = ( s.b, [ r, s ], r.a )"
        "    in"
        "    ( h, k )"
        "deep : a -> ( a, List a )"
        "deep a ="
        "    let"
        "        middle : b -> ( a, b )"
        "        middle b ="
        "            let"
        "                inner : b -> List b"
        "                inner c = [ b, c ]"
        "                other : c -> ( a, b, c )"
        "                other c = ( a, b, c )"
        "                same : b -> a"
        "                same c = c"
        "            in"
        "            ( a, List.head (inner b) |> Maybe.withDefault b )"
        "    in"
        "    ( Tuple.first (middle 1), [ a ] )"
        ""
    ]
    String.concat "\n" [
        "module M exposing (T(..), U, Pair, f, g, h, i, j, k, l, m, n, o, w)"
        "type T = A | B Int | C T T"
        "type U a = U (List a) { b | c : a }"
        "type alias Pair a = ( a, T )"
        "f x = case x of"
        "    A -> 9223372036854775807"
        "    B 1 -> 9223372036854775808"
        "    C (B _) A -> -9223372036854775808"
        "    C _ (C A _) -> -9223372036854775809"
        "g x = case x of"
        "    ( [], \"a\" ) -> 0x7FFFFFFFFFFFFFFF"
        "    ( _ :: [], _ ) -> 0x8000000000000000"
        "    ( [ a, b ], \"c\" ) -> 0xFFFFFFFFFFFFFFFFFFFF"
        "    ( _ :: _ :: _ :: _, \"a\" ) -> 1"
        "h x = case x of"
        "    16 -> 1"
        "    0x10 -> 2"
        "    99999999999999999999 -> 3"
        "    0xFFFFFFFFFFFFFFFFF -> 4"
        "i x = case x of"
        "    'a' -> 1"
        "    'b' -> 2"
        "    'a' -> 3"
        "    _ -> 4"
        "    'c' -> 5"
        "j (B x) [ y ] = x + y"
        "k = \\ ( a, B b ) -> let (C c d) = a in 1"
        "l x y = case ( x, y ) of"
        "    ( Just True, Nothing ) -> 1"
        "    ( Nothing, Just (Ok 1) ) -> 2"
        "    ( Just False, Just (Err ()) ) -> 3"
        "m x = case x of"
        "    A -> 1"
        "    B _ -> 2"
        "    C ((C _ _) as c) _ -> 3"
        "    C { a } _ -> 4"
        "    C _ _ -> 5"
        "    B 2 -> 6"
        "n x = 99999999999999999999 + x"
        "o x = 99999999999999999999 + x + 1.5"
        "w : T -> Pair Int"
        "w x = ( 1, x )"
        ""
    ]
    String.concat "\n" [
        "module M exposing (Swapped(..), Shown, page, table, swap)"
        "import Html"
        "import Dict"
        "type Swapped a b = Swapped b a | Other a"
        "type alias Shown = List (Dict.Dict Int String)"
        "page = Html.text \"a\""
        "table = [ Dict.empty, Dict.singleton 1 page ]"
        "swap (Swapped b a) ="
        "    Swapped a b"
        ""
    ]
]

/// Without errors, so that it is also turned into core.
let private sound =
    String.concat "\n" [
        "module M exposing (Even, T(..), Point, divided, further)"
        "type T = A | B Int | C T { a : Int }"
        "type Box a = Box a (List a)"
        "type Even = Even Int"
        "invariant (Even number) -> modBy 2 number == 0"
        "type alias Point = { x : Int, y : Int }"
        "type alias Pair a = ( a, a )"
        "restOfRecord = List.length [ \\r -> { r | x = 1 } ]"
        "appended = List.length [ \\x -> x ++ x ]"
        "appendedAndCompared = List.length [ \\x -> x ++ x < x ]"
        "compared = List.length [ \\x y -> x < y ]"
        "counted = List.length [ \\x -> x + 1 ]"
        "anything = List.length []"
        "further = let none = [] in let first x = x :: none in ( first 1, first \"a\" )"
        "furtherTwice = let none = [] in let first x = ( x :: none, none ) in let second y = y :: none in"
        "    ( first 1, second \"a\", 'c' :: none )"
        "unused = let none = [] in 1"
        "copies = let none = [] in ( 1 :: none, \"a\" :: none, 'c' :: none )"
        "sameCopy = let none = [] in ( 1 :: none, 2 :: none, \"a\" :: none )"
        "apart = let ( p, q ) = ( [], Nothing ) in ( 1 :: p, \"a\" :: p, ( q, q == Just 'c' ) )"
        "apartFurther = let ( ( p, _ ) as whole, { x } ) = ( ( [], [] ), { x = 1 } ) in let first z = z :: p in"
        "    ( first 1, first \"a\", x )"
        "both = let ( p, q ) = let r = [] in ( r, r ) in ( 1 :: p, \"a\" :: q )"
        "zeros = [ -0.0, -1.5, 1.5e3, -0e5, 0.0 ]"
        "wholes = [ -0, -5, -0x10, 0xFF ]"
        "opposite x = -x + -(x * 2)"
        "logic a b c = a && b || c && not a"
        "prefix = List.map2 (&&) [ True ] [ False ]"
        "left f x = f <| x + 1"
        "right x = x |> (+) 1 |> max 2 |> Box |> (\\box -> box [])"
        "point = Point 1 2"
        "half = Point 1"
        "made = List.map2 Point [ 1 ] [ 2 ]"
        "extra = (\\f -> f 1 2) (\\a b -> a - b) + (identity identity) 3"
        "moved p = { p | y = p.x, x = p.y }"
        "readIt = List.map .x [ point, moved point ]"
        "taken ( a, ( b, c ) as inner ) { x, y } (Box d _) = ( a + b + c + x + y, inner, d )"
        "nested value = case value of"
        "    C (C (B 1) _) { a } -> a"
        "    C (B n) _ -> n"
        "    B 1 -> 1"
        "    C A { a } -> a + 1"
        "    B n -> n"
        "    _ -> 0"
        "lists items = case items of"
        "    [] -> 0"
        "    [ 1 ] -> 1"
        "    [ a, 2 ] -> a"
        "    a :: (b :: _) as rest -> a + b + List.length rest"
        "    a :: _ -> a"
        "texts word letter = case ( word, letter ) of"
        "    ( \"a\", 'b' ) -> 1"
        "    ( \"a\", _ ) -> 2"
        "    ( _, 'b' ) -> 3"
        "    ( \"c\", 'd' ) -> 4"
        "    _ -> 5"
        "flags a b = case ( a, b ) of"
        "    ( True, False ) -> 1"
        "    ( False, _ ) -> 2"
        "    ( True, True ) -> 3"
        "sizes n = case n of"
        "    16 -> 1"
        "    0x11 -> 2"
        "    _ -> 3"
        "mutual ="
        "    let"
        "        even n = if n == 0 then True else odd (n - 1)"
        "        odd n = if n == 0 then False else even (n - 1)"
        "        twice f = \\x -> f (f x)"
        "        value = \\x -> x"
        "    in"
        "    ( even 4, twice (\\x -> x + 1) 1, ( value 1, value \"a\" ) )"
        "divided : Int -> Int -> Int"
        "divided a b ="
        "    requires b > 0"
        "    ensures result <= a"
        "    requires a >= 0"
        "    ensures result >= 0"
        "    a // b"
        ""
    ]

let private word = Regex(@"[A-Za-z_][A-Za-z_0-9.]*|[-+*/<>=|:&^]+|[0-9]+", RegexOptions.CultureInvariant)

/// Puts words of the text, or a few that mean something, in the places of others.
let private changed (random: Random) (text: string) =
    let words = word.Matches text |> Seq.map _.Value |> Array.ofSeq
    let special = [| "result"; "requires"; "Just"; "map"; "List.map"; "String"; "x"; "::"; "=="; "|>"; "A.b"; "Maybe" |]
    let pick () = if random.Next 4 = 0 then special[random.Next special.Length] else words[random.Next words.Length]
    let places = Set.ofList [ for _ in 0 .. random.Next 4 -> random.Next words.Length ]
    let mutable index = -1
    word.Replace(
        text,
        MatchEvaluator(fun found ->
            index <- index + 1
            if places.Contains index then pick () else found.Value)
    )

/// The same surroundings with other permissions, and with some imports that failed.
let private otherwise (random: Random) (context: ModuleContext) =
    let sometimes () = random.Next 2 = 0
    let fail id (contract: Interface) =
        let surface = {
            Surface.Module = id
            Values = contract.Values |> Map.keys |> Seq.filter (fun _ -> random.Next 5 > 0) |> Set.ofSeq
            Types = contract.Types |> Map.map (fun _ info -> info.Parameters.Length)
            Operators = contract.Operators |> Map.keys |> Set.ofSeq
        }
        Dependency.Blocked(id, (if sometimes () then Some surface else None), [ "earlier"; "error" ])
    {
        context with
            // Only the core library's own modules know these without an import.
            PrimitiveScope =
                if sometimes () then
                    Map.ofList [ for KeyValue(_, name) in context.Primitives -> name.Name, name ]
                else
                    Map.empty
            AllowOperators = sometimes ()
            AllowKernel = sometimes ()
            AllowPorts = sometimes ()
            AllowForeign = sometimes ()
            RepeatedImports = if sometimes () then RepeatedImports.LastCounts else RepeatedImports.Refused
            Hidden = context.Dependencies |> Map.keys |> Seq.filter (fun _ -> random.Next 6 = 0) |> Set.ofSeq
            Dependencies =
                context.Dependencies
                |> Map.map (fun id dependency ->
                    match dependency with
                    | Dependency.Ready contract when random.Next 8 = 0 -> fail id contract
                    | other -> other)
    }

[<Fact>]
let ``rare expressions without errors become the same core`` () =
    let source = { Id = { Package = "app"; Name = [ "M" ] }; Path = "src/M.elm"; Text = sound }
    let context, report = (contextOf source).Value
    let _, result = Checker.examine context report.Tree.Value
    Assert.Empty result.Diagnostics
    same context report

[<Theory>]
[<InlineData("a = missing", "a name is broken", "a name is broken")>]
[<InlineData("a x = case x of\n    Missing -> 1", "a pattern is broken", "a pattern is broken")>]
[<InlineData("a (Just x) = x",
             "a parameter's pattern does not always fit; a name is used where it means nothing",
             "a parameter's pattern does not always fit; a name is used where it means nothing")>]
[<InlineData("type T = A | B\na x = case x of\n    A -> 1\n    B -> 2", "nothing", "no branch applies")>]
[<InlineData("type T = A | B\na x = case x of\n    A -> 1", "no branch applies", "no branch applies")>]
let ``a module that should not have been lowered says why instead of becoming a program`` text whole withoutTypes =
    let text = $"module M exposing (..)\n{text}\n"
    let source = { Id = { Package = "app"; Name = [ "M" ] }; Path = "src/M.elm"; Text = text }
    let context, _ = (contextOf source).Value
    let surrounding = ElmValues.toElm (fst resolving.Value).Head (surroundings context)
    let names = InElm.call "Resolve" "resolve" [ surrounding; InElm.call "Parsing" "parse" [ text ] ]
    let result = InElm.call "Checking" "check" [ surrounding; names.GetType().GetField("Item0").GetValue names ]
    let said =
        InElm.call "Lowered" "damaged" [ meanings.Value; libraryOffersInElm.Value; surrounding; text; result ]
        :?> DotElm.ElmList<string>
    Assert.Equal<string list>([ whole; withoutTypes ], List.ofArray (said.ToArray()))

[<Fact>]
let ``broken texts check the same, and so do their mistakes`` () =
    let small =
        sources.Value
        |> List.filter (fun source -> source.Id.Package = "app" && source.Text.Length < 6000)
        |> List.map _.Text
    let texts = Array.ofList (List.concat [ for _ in 1..15 -> sound :: rare @ typed @ typed ] @ small)
    for seed in 1..1500 do
        let random = Random seed
        let own = sound :: rare @ typed
        let text = if seed <= own.Length then own[seed - 1] else changed random texts[random.Next texts.Length]
        let source = { Id = { Package = "app"; Name = [ "M" ] }; Path = "src/M.elm"; Text = text }
        contextOf source |> Option.iter (fun (context, report) -> same (otherwise random context) report)
