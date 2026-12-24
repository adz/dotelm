/// Every name means the same to the Elm version: definitions, their order, what is exposed, and every error.
module DotElm.Tests.ElmNamesTests

open System
open System.IO
open System.Text.RegularExpressions
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

/// What Context.elm calls the surroundings of a module.
type Surroundings = {
    Home: ModuleId
    Path: string
    Problems: Diagnostic list
    Damage: (ParseDamage * DiagnosticId list) list
    Visible: Map<string list, ModuleId>
    Dependencies: Map<ModuleId, Dependency>
    Defaults: Import list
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
    Defaults = context.Defaults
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

let private ours context tree =
    let result = Resolve.run context tree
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

let private types = lazy (InElm.typesOf "Resolve" "resolve")

let private same (context: ModuleContext) (report: ParseReport) =
    let text = context.Source.Text
    match report.Tree with
    | None -> ()
    | Some tree ->
        let expected = ours context tree
        let given, result = types.Value
        let actual =
            InElm.call "Resolve" "resolve" [
                ElmValues.toElm given[0] (surroundings context)
                InElm.call "Parsing" "parse" [ text ]
            ]
        match ElmValues.difference result "" (Some expected) actual with
        | Some difference -> failwith $"{difference}\nin {context.Source.Path}\n{text}"
        | None -> ()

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
let ``the names of every Elm file here mean the same`` () =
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
            Dependencies =
                context.Dependencies
                |> Map.map (fun id dependency ->
                    match dependency with
                    | Dependency.Ready contract when random.Next 8 = 0 -> fail id contract
                    | other -> other)
    }

[<Fact>]
let ``names in broken texts mean the same, and so do their mistakes`` () =
    let small =
        sources.Value
        |> List.filter (fun source -> source.Id.Package = "app" && source.Text.Length < 6000)
        |> List.map _.Text
    let texts = Array.ofList (List.concat [ for _ in 1..15 -> rare ] @ small)
    for seed in 1..1500 do
        let random = Random seed
        let text = if seed <= rare.Length then rare[seed - 1] else changed random texts[random.Next texts.Length]
        let source = { Id = { Package = "app"; Name = [ "M" ] }; Path = "src/M.elm"; Text = text }
        contextOf source |> Option.iter (fun (context, report) -> same (otherwise random context) report)
