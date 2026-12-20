module Termacy.Elm.Tests.SolveTests

open System.Collections.Generic
open System
open System.Threading.Tasks
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Checking.Solve
open Xunit

let private core = "elm/core@1.0.5"

let private named package home name arguments =
    Type.Named(
        { Module = { Package = package; Name = [ home ] }
          Name = name },
        arguments
    )

let private int = named core "Basics" "Int" []
let private float = named core "Basics" "Float" []
let private bool = named core "Basics" "Bool" []
let private char = named core "Char" "Char" []
let private string = named core "String" "String" []
let private list item = named core "List" "List" [ item ]
let private box item = named "app" "M" "Box" [ item ]
let private pair left right = Type.Tuple [ left; right ]
let private (-->) argument result = Type.Function(argument, result)

let private record tail fields =
    let tail =
        tail
        |> Option.map (function
            | Type.Variable id -> id
            | other -> failwith $"{other} is not a variable")

    Type.Record(Map.ofList fields, tail)

let private closed fields = record None fields

/// Tests start from different variable numbers, so none can pass by two scopes happening to count alike.
let private arenaFrom shift =
    let arena = create ()

    for _ in 1..shift do
        fresh 0 Constraint.Any false Rigidity.Flexible arena |> ignore

    arena

let private shifts = [ 0; 1; 7 ]

let private limited constraint' level =
    fresh level constraint' false Rigidity.Flexible

let private any level = limited Constraint.Any level

let private row level =
    fresh level Constraint.Any true Rigidity.Flexible

let private rigid constraint' level =
    fresh level constraint' false Rigidity.Rigid

let private equal (expected: string) (actual: string) = Assert.Equal(expected, actual)

let private ok result =
    match result with
    | Ok() -> ()
    | Error failure -> failwith $"expected the types to agree; found {failure.Kind}"

let private explain result =
    match result with
    | Ok() -> "agreed"
    | Error { Kind = FailureKind.Mismatch(expected, actual)
              Variables = variables } -> TypeText.monoAll variables [ expected; actual ] |> String.concat " / "
    | Error { Kind = FailureKind.Infinite(id, kind)
              Variables = variables } -> TypeText.monoAll variables [ Type.Variable id; kind ] |> String.concat " = "

let private shown kind arena =
    TypeText.mono (variables arena) (freeze kind arena)

let private schemeOf kind arena =
    TypeText.scheme (generalise 0 kind arena).Scheme

/// Both orders must give one verdict, and a mismatch must keep expected and found apart.
let private fails expected build =
    for shift in shifts do
        let arena = arenaFrom shift
        let left, right = build arena
        equal expected (explain (unify left right arena))
        Assert.True((unify right left arena).IsError)

let private agrees build =
    for shift in shifts do
        for swap in [ false; true ] do
            let arena = arenaFrom shift
            let left, right = build arena

            ok (
                if swap then
                    unify right left arena
                else
                    unify left right arena
            )

            Assert.Equal(freeze left arena, freeze right arena)

[<Fact>]
let ``principal types of small functions`` () =
    for shift in shifts do
        let arena = arenaFrom shift
        let x = any 1 arena
        equal "a -> a" (schemeOf (x --> x) arena)

        // inc x = x + 1
        let number, x, result = limited Constraint.Number 1 arena, any 1 arena, any 1 arena
        ok (unify (number --> (number --> number)) (x --> (limited Constraint.Number 1 arena --> result)) arena)
        equal "number -> number" (schemeOf (x --> result) arena)

        // get r = r.x
        let r, rest, field = any 1 arena, row 1 arena, any 1 arena
        ok (unify r (record (Some rest) [ "x", field ]) arena)
        equal "{ r | x : a } -> a" (schemeOf (r --> field) arena)

        // both x y = (x ++ y) < y
        let x, y = any 1 arena, any 1 arena

        let joined, compared =
            limited Constraint.Appendable 1 arena, limited Constraint.Comparable 1 arena

        ok (unify joined x arena)
        ok (unify joined y arena)
        ok (unify compared joined arena)
        ok (unify compared y arena)
        equal "compappend -> compappend -> Bool" (schemeOf (x --> (y --> bool)) arena)

        // compose f g x = f (g x)
        let f, g, x, a, b = any 1 arena, any 1 arena, any 1 arena, any 1 arena, any 1 arena
        ok (unify g (x --> a) arena)
        ok (unify f (a --> b) arena)
        equal "(a -> b) -> (c -> a) -> c -> b" (schemeOf (f --> (g --> (x --> b))) arena)

[<Fact>]
let ``each use of a scheme is separate, but a captured variable is one type`` () =
    let arena = arenaFrom 3
    let identity = (let a = any 1 arena in generalise 0 (a --> a) arena).Scheme
    let first, _ = instantiate 1 identity arena
    let second, _ = instantiate 1 identity arena
    ok (unify first (bool --> bool) arena)
    ok (unify second (string --> string) arena)

    // capture x = let k y = x in (k True, k "s")
    let x, y = any 1 arena, any 2 arena
    let k = generalise 1 (y --> x) arena
    Assert.Equal(1, k.Scheme.Variables.Length)
    Assert.Equal<Type list>([ y ], k.Parameters)
    let one, two = any 1 arena, any 1 arena
    ok (unify (fst (instantiate 1 k.Scheme arena)) (bool --> one) arena)
    ok (unify (fst (instantiate 1 k.Scheme arena)) (string --> two) arena)
    equal "a -> (a, a)" (schemeOf (x --> pair one two) arena)

    // bad x = let y = x in (y True, y "s")
    let x = any 1 arena
    let y = generalise 1 x arena
    Assert.Empty y.Scheme.Variables
    ok (unify (fst (instantiate 1 y.Scheme arena)) (bool --> any 1 arena) arena)
    let result = any 1 arena
    equal "Bool -> a / String -> b" (explain (unify (fst (instantiate 1 y.Scheme arena)) (string --> result) arena))

[<Fact>]
let ``instantiation returns its arguments in the scheme's order and keeps restrictions`` () =
    let variable id constraint' recordOnly =
        { Id = id
          Constraint = constraint'
          RecordOnly = recordOnly }

    let scheme =
        { Variables =
            [ variable 0 Constraint.Number false
              variable 1 Constraint.Any true
              variable 2 Constraint.Any false ]
          Body =
            Type.Record(Map.ofList [ "n", Type.Variable 0; "v", Type.Variable 2 ], Some 1)
            --> Type.Variable 1 }

    for shift in shifts do
        let arena = arenaFrom shift
        let body, arguments = instantiate 1 scheme arena
        ok (unify body (closed [ "n", int; "v", bool; "z", char ] --> any 1 arena) arena)

        Assert.Equal<string list>(
            [ "Int"; "{ z : Char }"; "Bool" ],
            arguments |> List.map (fun item -> shown item arena)
        )

        equal "{ n : Int, v : Bool, z : Char } -> { z : Char }" (shown body arena)

[<Fact>]
let ``types that cannot be equal say what was expected and found`` () =
    fails "Int / Bool" (fun _ -> int, bool)
    fails "Int / Float" (fun _ -> int, float)
    fails "M.Box Int / List Int" (fun _ -> box int, list int)
    fails "(Int, Bool) / (Int, Bool, Char)" (fun _ -> pair int bool, Type.Tuple [ int; bool; char ])
    fails "() / Int" (fun _ -> Type.Unit, int)
    fails "Int -> Int / Int" (fun _ -> int --> int, int)
    fails "{ x : Bool } / { x : Bool, y : String }" (fun _ -> closed [ "x", bool ], closed [ "x", bool; "y", string ])
    // What the attempt had learned about `a` before it failed is not part of what was found.
    fails "(a, a) / (Int, Bool)" (fun arena -> (let a = any 1 arena in pair a a), pair int bool)

[<Fact>]
let ``a type cannot contain itself`` () =
    // self x = x x
    fails "a = a -> b" (fun arena -> let x = any 1 arena in x, x --> any 1 arena)
    fails "a = List a" (fun arena -> let x = any 1 arena in x, list x)
    fails "a = { r | x : a }" (fun arena -> let x = any 1 arena in x, record (Some(row 1 arena)) [ "x", x ])
    // The loop appears only once the first part has been agreed.
    fails "a = a -> Int" (fun arena ->
        let a, b = any 1 arena, any 1 arena
        pair a b, pair b (a --> int))
    // Being too constrained does not hide the real reason.
    fails "number = List number" (fun arena -> let x = limited Constraint.Number 1 arena in x, list x)

[<Fact>]
let ``a record's remainder cannot contain the record`` () =
    fails "r = { r | x : Int }" (fun arena -> let r = row 1 arena in r, record (Some r) [ "x", int ])

    fails "r = { r | x : Int }" (fun arena ->
        let r = row 1 arena
        record (Some r) [ "x", int; "y", int ], record (Some r) [ "y", int ])

    agrees (fun arena -> let r = row 1 arena in record (Some r) [ "x", any 1 arena ], record (Some r) [ "x", int ])

[<Fact>]
let ``open records exchange the fields they lack`` () =
    for swap in [ false; true ] do
        let arena = arenaFrom 2
        let a, r, s = any 1 arena, row 1 arena, row 1 arena

        let left, right =
            record (Some r) [ "x", int; "z", a ], record (Some s) [ "y", bool; "z", char ]

        ok (
            if swap then
                unify right left arena
            else
                unify left right arena
        )

        equal "{ r | x : Int, y : Bool, z : Char }" (shown left arena)
        equal "{ r | x : Int, y : Bool, z : Char }" (shown right arena)
        equal "({ r | y : Bool }, { r | x : Int })" (shown (pair r s) arena)
        // Closing one closes both.
        ok (unify r (closed [ "y", bool ]) arena)
        equal "{ x : Int, y : Bool, z : Char }" (shown right arena)
        equal "{ x : Int }" (shown s arena)

[<Fact>]
let ``a remainder used alone is still a record`` () =
    fails "r / Int" (fun arena -> row 1 arena, int)
    fails "r / number" (fun arena -> row 1 arena, limited Constraint.Number 1 arena)

    for shift in shifts do
        let arena = arenaFrom shift
        let a, r = any 1 arena, row 1 arena
        ok (unify a r arena)
        Assert.True((unify a int arena).IsError)
        ok (unify a (closed []) arena)
        equal "{ x : Int }" (shown (record (Some r) [ "x", int ]) arena)

[<Fact>]
let ``fields learned while agreeing on another field still count`` () =
    // { r | f : r } against { f : { x : Int }, x : Int }
    agrees (fun arena ->
        let r = row 1 arena
        record (Some r) [ "f", r ], closed [ "f", closed [ "x", int ]; "x", int ])

    agrees (fun arena ->
        let r = row 1 arena
        closed [ "f", closed [ "x", int ]; "x", int ], record (Some r) [ "f", r ])

    fails "{ r | f : r } / { f : { x : Int }, x : Bool }" (fun arena ->
        let r = row 1 arena
        record (Some r) [ "f", r ], closed [ "f", closed [ "x", int ]; "x", bool ])

let private constraints =
    [ Constraint.Any
      Constraint.Number
      Constraint.Comparable
      Constraint.Appendable
      Constraint.CompAppend ]

/// The rules of Elm, written out for closed types and kept apart from the solver's own.
let rec private satisfies constraint' kind =
    let number = kind = int || kind = float

    let rec comparable kind =
        kind = int
        || kind = float
        || kind = char
        || kind = string
        || (match kind with
            | Type.Named({ Module = { Package = "elm/core@1.0.5" }
                           Name = "List" },
                         [ item ]) -> comparable item
            | Type.Tuple items -> List.forall comparable items
            | _ -> false)

    let appendable =
        kind = string
        || (match kind with
            | Type.Named({ Module = { Package = "elm/core@1.0.5" }
                           Name = "List" },
                         _) -> true
            | _ -> false)

    match constraint' with
    | Constraint.Any -> true
    | Constraint.Number -> number
    | Constraint.Comparable -> comparable kind
    | Constraint.Appendable -> appendable
    | Constraint.CompAppend -> appendable && comparable kind

let private samples =
    [ int
      float
      bool
      char
      string
      Type.Unit
      list int
      list bool
      list (list string)
      list (list bool)
      pair int string
      pair int bool
      list (pair int char)
      list (int --> int)
      int --> int
      closed []
      box int ]

[<Fact>]
let ``a constrained variable takes exactly the types Elm allows`` () =
    for constraint' in constraints do
        for sample in samples do
            for swap in [ false; true ] do
                let arena = arenaFrom 1
                let variable = limited constraint' 1 arena

                let result =
                    if swap then
                        unify sample variable arena
                    else
                        unify variable sample arena

                Assert.True((satisfies constraint' sample = result.IsOk), $"{constraint'} with {sample}")

[<Fact>]
let ``two constraints together allow exactly what both allow`` () =
    for left in constraints do
        for right in constraints do
            let arena = arenaFrom 1
            let a, b = limited left 1 arena, limited right 1 arena

            let possible =
                samples
                |> List.filter (fun sample -> satisfies left sample && satisfies right sample)

            let met = unify a b arena
            Assert.True((met.IsOk = not possible.IsEmpty), $"{left} with {right}")

            if met.IsOk then
                for sample in samples do
                    let mark = checkpoint arena
                    let taken = (unify b sample arena).IsOk
                    Assert.True((taken = List.contains sample possible), $"{left} and {right} with {sample}")
                    rollback mark arena

[<Fact>]
let ``a constraint reaches the parts of a type that are not known yet`` () =
    for constraint', build, good, bad in
        [ Constraint.Comparable, (fun item -> list (pair item int)), string, bool
          Constraint.CompAppend, list, char, (int --> int) ] do
        let arena = arenaFrom 4
        let item = any 1 arena
        ok (unify (limited constraint' 1 arena) (build item) arena)
        equal "comparable" (shown item arena)
        Assert.True((unify item bad arena).IsError)
        ok (unify item good arena)

    let arena = arenaFrom 0
    let item = any 1 arena
    ok (unify (limited Constraint.Appendable 1 arena) (list item) arena)
    ok (unify item (int --> int) arena)
    fails "comparable / Bool" (fun arena -> limited Constraint.Comparable 1 arena, bool)

[<Fact>]
let ``a type name counts as built in only when it is elm/core's`` () =
    fails "number / Basics.Int" (fun arena -> limited Constraint.Number 1 arena, named "app" "Basics" "Int" [])

[<Fact>]
let ``an annotation's variables stand only for themselves`` () =
    fails "a / Bool" (fun arena -> rigid Constraint.Any 1 arena, bool)
    fails "a / b" (fun arena -> rigid Constraint.Any 1 arena, rigid Constraint.Any 1 arena)
    fails "a / number" (fun arena -> rigid Constraint.Any 1 arena, limited Constraint.Number 1 arena)
    agrees (fun arena -> rigid Constraint.Any 1 arena, any 1 arena)

    for promised in constraints do
        for needed in constraints do
            let arena = arenaFrom 1

            let everyPromised =
                samples |> List.filter (satisfies promised) |> List.forall (satisfies needed)

            let result = unify (rigid promised 1 arena) (limited needed 1 arena) arena
            Assert.True((result.IsOk = everyPromised), $"{promised} used as {needed}")

    let arena = arenaFrom 1
    Assert.True((unify (rigid Constraint.Any 1 arena) (row 1 arena) arena).IsError)
    let tail = fresh 1 Constraint.Any true Rigidity.Rigid arena
    Assert.True((unify (record (Some tail) [ "x", int ]) (closed [ "x", int; "y", int ]) arena).IsError)
    ok (unify (record (Some tail) [ "x", int ]) (record (Some(row 1 arena)) [ "x", int ]) arena)

[<Fact>]
let ``an annotation's variable cannot leave its scope`` () =
    for wrap in [ id; list; (fun item -> int --> item) ] do
        let arena = arenaFrom 2
        let outer, inner = any 1 arena, rigid Constraint.Any 2 arena
        Assert.True((unify outer (wrap inner) arena).IsError)
        Assert.True((unify (wrap inner) outer arena).IsError)
        // It may be used as far out as it belongs, and reaching it through another variable is no way round.
        let middle = any 2 arena
        ok (unify middle (wrap inner) arena)
        Assert.True((unify outer middle arena).IsError)

    let arena = arenaFrom 2
    let outer, later, inner = any 1 arena, any 2 arena, rigid Constraint.Any 2 arena
    ok (unify outer (list later) arena)
    Assert.True((unify later inner arena).IsError)

[<Fact>]
let ``only what belongs to the inner scope is generalised`` () =
    let arena = arenaFrom 2
    let outer, inner, joined = any 1 arena, any 2 arena, any 2 arena
    ok (unify outer (list joined) arena)
    let result = generalise 1 (Type.Tuple [ outer; inner; joined ]) arena
    Assert.Equal<Type list>([ inner ], result.Parameters)
    Assert.Equal(1, result.Scheme.Variables.Length)
    let _, annotated = skolemise 2 (generalise 0 (inner --> inner) arena).Scheme arena
    Assert.Equal(1, (generalise 1 annotated.Head arena).Parameters.Length)

[<Fact>]
let ``a variable joined to an outer one belongs to the outer scope`` () =
    for swap in [ false; true ] do
        for make in [ any; row; limited Constraint.Comparable ] do
            let arena = arenaFrom 2
            let outer, inner = make 1 arena, make 2 arena

            ok (
                if swap then
                    unify outer inner arena
                else
                    unify inner outer arena
            )

            Assert.Empty (generalise 1 (inner --> outer) arena).Parameters

[<Fact>]
let ``a failure undoes everything the attempt did`` () =
    let arena = arenaFrom 3

    let a, b, r, c =
        any 2 arena, limited Constraint.Comparable 2 arena, row 2 arena, any 1 arena

    let kept = freeze (Type.Tuple [ a; b; r ]) arena
    let before = variables arena
    let left = record (Some r) [ "a", a; "b", list b; "c", c; "z", bool ]

    let right =
        record (Some(row 2 arena)) [ "a", int; "b", list string; "c", list a; "d", char; "z", int ]

    let before' = variables arena
    Assert.True((unify left right arena).IsError)
    Assert.Equal<KeyValuePair<int, TypeVariable> seq>(before', variables arena)
    Assert.Equal(kept, freeze (Type.Tuple [ a; b; r ]) arena)
    ok (unify a (pair bool bool) arena)
    ok (unify b char arena)
    ok (unify r (closed [ "q", int ]) arena)
    Assert.True(before.Count < before'.Count)
    // `a` was briefly part of `c`, one scope further out. It is not any more.
    let arena = arenaFrom 0
    let a, c = any 2 arena, any 1 arena
    Assert.True((unify (pair c int) (pair (list a) bool) arena).IsError)
    Assert.Equal<Type list>([ a ], (generalise 1 a arena).Parameters)

[<Fact>]
let ``a caller can undo a success, and copies already taken stay as they were`` () =
    let arena = arenaFrom 1
    let a = any 1 arena
    let early = freeze (list a) arena
    let mark = checkpoint arena
    let extra = any 1 arena
    ok (unify a (list extra) arena)
    ok (unify extra int arena)
    let middle = freeze a arena
    rollback mark arena
    ok (unify a bool arena)
    Assert.Equal(list a, early)
    Assert.Equal(list int, middle)
    Assert.Equal(bool, freeze a arena)

[<Fact>]
let ``what an earlier error spoiled causes no further error`` () =
    let arena = arenaFrom 1
    let broken = Type.Poison [ "M.elm:9:R001:0" ]

    for kind in
        [ int
          int --> int
          closed [ "x", int ]
          rigid Constraint.Any 1 arena
          limited Constraint.Number 1 arena ] do
        ok (unify broken kind arena)
        ok (unify kind broken arena)

    let a = limited Constraint.Comparable 1 arena
    ok (unify a broken arena)
    Assert.Equal(broken, freeze a arena)
    ok (unify a (int --> int) arena)
    // Healthy parts beside it are still checked.
    Assert.True((unify (pair broken int) (pair bool char) arena).IsError)

/// Closed types whose answer is known: both sides are made from one type by hiding parts of it behind variables.
let private generated seed =
    let random = Random(seed: int)

    let pick items =
        List.item (random.Next(List.length items)) items

    let rec kind depth =
        match random.Next(if depth = 0 then 6 else 12) with
        | 0 -> int
        | 1 -> float
        | 2 -> bool
        | 3 -> char
        | 4 -> string
        | 5 -> Type.Unit
        | 6
        | 7 -> list (kind (depth - 1))
        | 8 -> pair (kind (depth - 1)) (kind (depth - 1))
        | 9 -> kind (depth - 1) --> kind (depth - 1)
        | 10 -> box (kind (depth - 1))
        | _ ->
            closed
                [ for name in [ "x"; "y"; "z" ] do
                      if random.Next 2 = 0 then
                          name, kind (depth - 1) ]

    let target = kind 4
    let arena = arenaFrom (random.Next 5)
    let known = Collections.Generic.Dictionary<Type, Type list>()

    let hide target make =
        let existing =
            match known.TryGetValue target with
            | true, found -> found
            | _ -> []

        if not existing.IsEmpty && random.Next 2 = 0 then
            pick existing
        else
            let variable = make ()
            known[target] <- variable :: existing
            variable

    let rec disguise target =
        if random.Next 4 = 0 then
            let allowed =
                constraints |> List.filter (fun constraint' -> satisfies constraint' target)

            hide target (fun () -> limited (pick allowed) (random.Next 3) arena)
        else
            match target with
            | Type.Named(name, items) -> Type.Named(name, List.map disguise items)
            | Type.Tuple items -> Type.Tuple(List.map disguise items)
            | Type.Function(argument, result) -> disguise argument --> disguise result
            | Type.Record(fields, _) ->
                let seen, hidden =
                    fields |> Map.toList |> List.partition (fun _ -> random.Next 3 > 0)

                let seen = seen |> List.map (fun (name, item) -> name, disguise item)

                if hidden.IsEmpty && random.Next 2 = 0 then
                    closed seen
                else
                    record (Some(hide (closed hidden) (fun () -> row (random.Next 3) arena))) seen
            | other -> other

    target, disguise target, disguise target, known, arena

[<Fact>]
let ``types made from one type always agree, with every variable able to be its part`` () =
    for seed in 1..20000 do
        let target, left, right, known, arena = generated seed

        match unify left right arena with
        | Error failure -> failwith $"seed {seed}: {failure.Kind}"
        | Ok() ->
            Assert.Equal(freeze left arena, freeze right arena)
            // The answer must not be narrower than needed: the type both came from still fits.
            ok (unify left target arena)
            Assert.Equal(target, freeze right arena)

            for KeyValue(part, variables) in known do
                for variable in variables do
                    match unify variable part arena with
                    | Ok() -> ()
                    | Error failure -> failwith $"seed {seed}, at {part}: {failure.Kind}"

[<Fact>]
let ``unrelated types agree only when they become equal and keep every constraint`` () =
    let mutable agreed, refused = 0, 0

    for seed in 1..20000 do
        let _, left, _, known, arena = generated seed
        let _, other, _, _, _ = generated (seed + 50000)
        let before = variables arena
        // Numbers from the other arena now name variables here, so the two sides share some by accident.
        let rec belongs kind =
            match kind with
            | Type.Variable id -> before.ContainsKey id && not before[id].RecordOnly
            | Type.Named(_, items)
            | Type.Tuple items -> List.forall belongs items
            | Type.Function(argument, result) -> belongs argument && belongs result
            | Type.Record(fields, tail) ->
                Map.forall (fun _ item -> belongs item) fields
                && (match tail with
                    | Some id -> before.ContainsKey id && before[id].RecordOnly
                    | None -> true)
            | _ -> true

        if belongs other then
            match unify left other arena with
            | Ok() ->
                agreed <- agreed + 1
                Assert.Equal(freeze left arena, freeze other arena)

                for KeyValue(id, variable) in before do
                    match freeze (Type.Variable id) arena with
                    | Type.Variable _ -> ()
                    | Type.Record _ -> Assert.Equal(Constraint.Any, variable.Constraint)
                    | settled ->
                        Assert.False variable.RecordOnly
                        ok (unify (limited variable.Constraint 1 arena) settled arena)
            | Error _ ->
                refused <- refused + 1
                Assert.Equal<KeyValuePair<int, TypeVariable> seq>(before, variables arena)

    Assert.True(agreed > 100 && refused > 100, $"{agreed} agreed and {refused} were refused, which tests too little")

[<Fact>]
let ``arenas do not affect one another`` () =
    let answer seed =
        let _, left, right, _, arena = generated seed
        ok (unify left right arena)
        shown left arena

    let alone = [| for seed in 1..400 -> answer seed |]
    let together = Array.zeroCreate 400

    Parallel.For(0, 400, fun index -> together[index] <- answer (index + 1))
    |> ignore

    Assert.Equal<string array>(alone, together)
    let first, second = arenaFrom 0, arenaFrom 0
    let a, b = any 1 first, any 1 second
    ok (unify a int first)
    ok (unify b bool second)
    Assert.Equal(int, freeze a first)
    Assert.Equal(bool, freeze b second)

[<Fact>]
let ``long chains of variables and large records stay quick`` () =
    let arena = arenaFrom 0
    let all = [| for _ in 1..100_000 -> any 1 arena |]

    for index in 1 .. all.Length - 1 do
        ok (unify all[index - 1] all[index] arena)

    ok (unify all[0] int arena)

    for variable in all do
        Assert.Equal(int, freeze variable arena)

    let fields = [ for index in 1..2_000 -> $"f{index}", int ]
    ok (unify (record (Some(row 1 arena)) fields[..999]) (record (Some(row 1 arena)) fields[1000..]) arena)
