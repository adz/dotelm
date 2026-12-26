// These replace the log of the whole process, so they take turns.
[<Xunit.Collection("log")>]
module DotElm.Tests.CoreTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.Libraries
open DotElm.Tests.Evaluator
open Xunit

let private app = { Package = "app"; Name = [ "M" ] }

/// Every module of a project as core, which must hold together.
let private lower (application: SourceFile list) =
    let modules, interfaces = coreOf application
    // The libraries' own core is looked at once, by the test without an application.
    for KeyValue(id, item) in modules do
        match (if application.IsEmpty || id.Package = app.Package then CoreCheck.run interfaces item else []) with
        | [] -> ()
        | problems ->
            let line (problem: CoreCheck.Problem) =
                $"{problem.Path}:{problem.Range |> Option.map _.Start.Line}: {problem.Message}"
            failwith
                $"""{problems.Length} problems: {String.Join("\n", problems |> List.truncate 8 |> List.map (line >> fun text -> text.Substring(0, min 400 text.Length)))}"""
    modules
let private inM body = moduleOf ("module M exposing (..)\n" + body)
let private textOf body = CoreText.write (Map.find app (lower [ inM body ]))

/// The value of `it` must be the same from the core itself and from generated code. Each has its own order for what is
/// logged on the way.
let private givesInOrders (expected: Value, log: string, compiledLog: string) body =
    let heard = ResizeArray<string>()
    let modules = lower [ inM body ]
    let it = { Module = app; Name = "it" }
    Assert.Equal((expected, log), (Evaluator(modules.Values, heard.Add).Value it, String.Join("", heard)))
    let image = Generated.image (Bootstrap.contents catalog.Value) modules [ it ]
    Assert.Equal("", String.Join("\n", Generated.verify image))
    heard.Clear()
    DotElm.Core.Debugging.Log <- fun line -> heard.Add(line.Substring(0, line.IndexOf ':'))
    let program = Generated.Running image
    program.Start()
    Assert.Equal((show expected, compiledLog), (program.Show("M", "it"), String.Join("", heard)))

/// The order is the same too.
let private gives (expected, log) body = givesInOrders (expected, log, log) body

let private logged = "t name x = Debug.log name x\n"

[<Fact>]
let ``every library module becomes core that holds together`` () = Assert.True((lower []).Count >= 43)

[<Fact>]
let ``a large application becomes core that holds together`` () =
    let workload = DotElm.Speed.Workload.application |> List.truncate 12
    let sources =
        workload
        |> List.map (fun (name, text) -> {
            Id = { Package = "app"; Name = [ name ] }
            Path = $"src/{name}.elm"
            Text = text
        })
    Assert.Equal((lower []).Count + 12, (lower sources).Count)

/// elm/core's `List` functions that compiled code replaces with loops: the core still has Elm's own.
[<Fact>]
let ``the loops for lists call their function in the order of elm/core's own code`` () =
    let list items = String.Join("", List.map string items)
    let cases = [ for number in [ 1..9 ] @ [ 2100 ] -> $"    {number} -> \"{number}\"\n" ]
    let logged = logged + "named x = case x of\n" + String.Join("", cases) + "    _ -> \"?\"\n"
    for size in [ 0; 1; 2; 3; 4; 5; 9 ] do
        let up, down = list [ 1..size ], list (List.rev [ 1..size ])
        let sum = int64 (List.sum [ 1..size ])
        let body = logged + $"s x = t (named x) x\nxs = List.range 1 {size}\n"
        gives (Int(sum + int64 size), down) (body + "it = List.map (\\x -> s x + 1) xs |> List.reverse |> List.sum")
        gives
            (Int(sum - (if size > 1 then 2L else 0L)), down)
            (body + "it = List.filter (\\x -> s x /= 2) xs |> List.reverse |> List.sum")
        gives (Int sum, down) (body + "it = List.foldr (\\x y -> s x + y) 0 xs")
        gives (Int sum, up) (body + "it = List.foldl (\\x y -> s x + y) 0 xs")
        // A function that takes one argument and gives another function.
        gives (Int sum, up) (body + "it = List.foldl (\\x -> let f y = s x + y in f) 0 xs")
        gives (Int sum, down) (body + "it = List.foldr (\\x -> let f y = s x + y in f) 0 xs")
        gives (Int(int64 size), "") (body + "it = List.length (List.reverse xs)")
        gives (Int sum, up) (body + "it = List.foldr (\\x y -> s x + y) 0 (List.reverse xs)")
    // Beyond 2,000 items elm/core goes another way.
    let long = logged + "xs = List.range 1 2500\ns x = if x == 1 || x == 2100 then t (named x) x else x\n"
    gives (Int 3126250L, "21001") (long + "it = List.map s xs |> List.reverse |> List.sum")
    gives (Int 3126250L, "21001") (long + "it = List.filter (\\x -> s x > 0) xs |> List.reverse |> List.sum")

[<Fact>]
let ``functions in one loop take each item through all of them`` () =
    let body = logged + "named x = if x == 1 then \"1\" else if x == 2 then \"2\" else \"3\"\n"
    let row =
        "it = List.range 1 3 |> List.map (\\x -> t (named x) x) |> List.filter (\\x -> t \"f\" x /= 2) |> List.sum"
    givesInOrders (Int 4L, "321fff", "1f2f3f") (body + row)

[<Fact>]
let ``what runs, runs once and in order`` () =
    // Arguments, operands, fields and updates go in the order they are written, whatever the fields are called.
    gives (Int 6L, "abc") (logged + "f a b c = a + b + c\nit = f (t \"a\" 1) (t \"b\" 2) (t \"c\" 3)")
    // Also when the function takes fewer, and gives another function.
    gives (Int 6L, "abcf") (logged + "f a b = t \"f\" (\\c -> a + b + c)\nit = f (t \"a\" 1) (t \"b\" 2) (t \"c\" 3)")
    gives (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za") (logged + "it = { z = t \"z\" 1, a = t \"a\" 2 }")
    gives
        (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za")
        (logged + "type alias R = { z : Int, a : Int }\nit = R (t \"z\" 1) (t \"a\" 2)")
    gives
        (Value.Record(Map [ "a", Int 2L; "z", Int 1L ]), "za")
        (logged + "type alias R = { z : Int, a : Int }\nit = (t \"z\" 1 |> R) (t \"a\" 2)")
    gives
        (Value.Record(Map [ "a", Int 4L; "b", Int 0L; "z", Int 3L ]), "za")
        (logged + "r = { a = 1, b = 0, z = 2 }\nit = { r | z = t \"z\" 3, a = t \"a\" 4 }")
    // A subject is looked at once, and only the branch that applies runs.
    gives
        (Int 2L, "sb")
        (logged
         + "it = case t \"s\" (Just 2) of\n        Nothing -> t \"a\" 1\n        Just 1 -> t \"c\" 1\n        Just n -> t \"b\" n")
    gives (Int 1L, "ca") (logged + "it = if t \"c\" True then t \"a\" 1 else t \"b\" 2")

[<Fact>]
let ``only an operator between its sides can skip the right one`` () =
    gives (Bool false, "a") (logged + "it = t \"a\" False && t \"b\" True")
    gives (Bool true, "a") (logged + "it = t \"a\" True || t \"b\" False")
    gives (Bool true, "ab") (logged + "it = t \"a\" True && t \"b\" True")
    gives (Bool false, "ab") (logged + "it = (&&) (t \"a\" False) (t \"b\" True)")
    gives (Bool true, "ab") (logged + "both f a b = f a b\nit = both (||) (t \"a\" True) (t \"b\" False)")

[<Fact>]
let ``patterns choose the first branch that fits`` () =
    let rows =
        "f a b = case (a, b) of\n        (Just 1, _) -> 1\n        (_, [ x, 2 ]) -> x\n        (Nothing, x :: _) -> x + 100\n        (Just n, _) -> n\n        _ -> 0\n"
    gives
        (List [ Int 1L; Int 7L; Int 107L; Int 5L; Int 0L; Int 9L ], "")
        (rows
         + "it = [ f (Just 1) [ 7, 2 ], f (Just 3) [ 7, 2 ], f Nothing [ 7, 3 ], f (Just 5) [], f Nothing [], f (Just 9) [ 1, 2, 3 ] ]")
    gives
        (List [ String "ab"; String "b"; String "?"; String "?" ], "")
        "f x = case x of\n        ('a', \"x\") -> \"ab\"\n        ('b', _) -> \"b\"\n        _ -> \"?\"\nit = [ f ('a', \"x\"), f ('b', \"x\"), f ('a', \"y\"), f ('c', \"x\") ]"
    gives
        (Tuple [ Tuple [ Int 1L; String "x" ]; String "x"; Int 4L ], "")
        "type Box a = Box a { n : Int }\nopen (Box ((_, x) as all) { n }) = (all, x, n)\nit = open (Box (1, \"x\") { n = 4 })"
    gives
        (Tuple [ Tuple [ Int 1L; String "x" ]; String "x"; Int 4L ], "")
        "type Box a = Box a { n : Int }\nit =\n    let\n        (Box ((_, x) as all) { n }) = Box (1, \"x\") { n = 4 }\n    in\n    (all, x, n)"

[<Fact>]
let ``one definition works at several types`` () =
    gives (Tuple [ Bool true; String "s" ], "") "it =\n    let\n        same x = x\n    in\n    (same True, same \"s\")"
    gives (Tuple [ Int 3L; Float 2.5 ], "") "it =\n    let\n        one = 1\n    in\n    (one + 2, one + 1.5)"
    gives
        (Tuple [ Int 1L; Float 1.5; Bool true ], "")
        "it =\n    let\n        (f, n) = (\\x -> x, 1)\n    in\n    (f n, n + 0.5, f True)"
    gives
        (List [ Tuple [ Int 5L; String "a" ]; Tuple [ Int 5L; String "b" ] ], "")
        "pair x =\n    let\n        with y = (x, y)\n    in\n    [ with \"a\", with \"b\" ]\nit = pair 5"
    gives
        (Tuple [ Int 1L; Float 1. ], "")
        "f x =\n    let\n        n = 1\n        g y = y + n\n    in\n    (g 0, g 0.0)\nit = f ()"
    gives
        (Tuple [ Value.Record(Map [ "a", Int 1L; "x", Int 2L ]); Value.Record(Map [ "x", Int 2L; "z", Bool true ]) ], "")
        "up r = { r | x = r.x + 1 }\nit = (up { a = 1, x = 1 }, up { x = 1, z = True })"

[<Fact>]
let ``a value with type variables is worked out once for each type`` () =
    gives
        (Tuple [ Int 3L; Int 3L; Float 3. ], "nn")
        (logged + "it : ( Int, Int, Float )\nit =\n    let\n        n = t \"n\" 3\n    in\n    (n, n, n + 0.0)")
    gives (Int 0L, "n") (logged + "it =\n    let\n        n = t \"n\" 3\n    in\n    0")
    gives (Int 0L, "n") (logged + "it =\n    let\n        _ = t \"n\" []\n    in\n    0")

[<Fact>]
let ``functions can refer to one another`` () =
    gives
        (Tuple [ Bool true; Bool false ], "")
        "it =\n    let\n        even n = if n == 0 then True else odd (n - 1)\n        odd n = if n == 0 then False else even (n - 1)\n    in\n    (even 10, odd 10)"
    gives
        (Int 3L, "")
        "type Stream = Stream Int (() -> Stream)\nthrees = Stream 3 (\\_ -> threes)\nnext (Stream _ f) = f ()\nhead (Stream n _) = n\nit = head (next (next threes))"
    // Each refers to the other at its own types, which need not be all of the other's.
    gives
        (Int 4L, "")
        "f n x = if n == 0 then 4 else g (n - 1) x []\ng n x y = if n == 0 then f 0 x else f (n - 1) x\nit = f 5 'a' + 0"

[<Fact>]
let ``the text does not depend on where the source is`` () =
    let body = "type T a = A a | B\nf x = case x of\n        A y -> { v = y }\n        B -> { v = 1 }\nit = (f (A 2)).v"
    Assert.Equal(textOf body, textOf ("-- Elsewhere.\n\n" + body.Replace("A y -> ", "A y ->\n                ")))
    Assert.NotEqual<string>(textOf body, textOf (body.Replace("A 2", "A 3")))

[<Fact>]
let ``core can be read`` () =
    let body =
        "type Shape = Circle Float | Dot\nsize scale shape = case ( scale, shape ) of\n        ( 0, _ ) -> 0.0\n        ( _, Dot ) -> 0\n        ( n, Circle r ) -> toFloat n * r\nnamed : { r | name : String } -> String\nnamed item = if item.name == \"\" || False then \"?\" else item.name"
    let written = textOf body
    let at = written.IndexOf "export size"
    Assert.Equal(
        "export size : (Basics.Int -> (M.Shape -> Basics.Float))
  function (scale_0: Basics.Int) (shape_1: M.Shape)
    match
      tuple
        scale_0
        shape_1
      switch subject.0
        0
          branch 0
        otherwise
          switch subject.1
            Dot
              branch 1
            Circle
              branch 2 subject.0 subject.1.Circle.0
      0: 0e-1 : Basics.Float
      1: 0 : Basics.Float
      2 (n_2: Basics.Int) (r_3: Basics.Float): apply
        Basics.mul<Basics.Float>
        apply
          Basics.toFloat
          n_2
        r_3
export named<'0 record> : ({'0 | name: String.String} -> String.String)
  function (item_4: {'0 | name: String.String})
    if
      if
        apply
          Basics.eq<String.String>
          item_4.name
          \"\"
        then True
        else False
      then \"?\"
      else item_4.name
",
        written.Substring at
    )

[<Fact>]
let ``core that does not hold together is refused`` () =
    let catalog = build (files ())
    let snapshot, reply =
        Session.empty catalog
        |> Session.update 1L [
            Session.Replace(
                inM
                    "type Shape = Circle Int | Square Int\nf shape = case shape of\n        Circle n -> n\n        Square n -> n + 1\nsame x = x\nuse = same 'a'"
            )
        ]
    let good = Lower.run (Bootstrap.meanings catalog) reply.Interfaces (Map.find app (Session.modules snapshot))
    let problems item = CoreCheck.run reply.Interfaces item |> List.map _.Message
    Assert.Empty(problems good)
    let change name edit = {
        good with
            Definitions =
                good.Definitions
                |> List.map (fun (recursive, members) ->
                    recursive,
                    members
                    |> List.map (fun item ->
                        if item.Name.Name = name then { item with Body = edit item.Body } else item))
    }
    let refused (message: string) item =
        let found = problems item
        Assert.True(found |> List.exists _.Contains(message), $"""expected "{message}"; found {found}""")
    let inMatch edit =
        change "f" (fun body ->
            match body.Form with
            | Form.Lambda(parameters, ({ Form = Form.Match(subject, tree, branches) } as inner)) -> {
                body with
                    Form = Form.Lambda(parameters, { inner with Form = Form.Match(edit (subject, tree, branches)) })
              }
            | other -> failwith $"{other}")
    let cases tree =
        match tree with
        | Tree.Switch(_, cases, _) -> cases
        | Tree.Leaf _ -> failwith "no tests"
    // The payload of a Circle, read before it is known to be one, or once it is known to be a Square.
    inMatch (fun (subject, tree, branches) -> subject, snd (cases tree).Head, branches)
    |> refused "is read before a test"
    inMatch (fun (subject, tree, branches) ->
        match cases tree with
        | [ circle, first; square, second ] ->
            subject, Tree.Switch(Place.Subject, [ circle, second; square, first ], None), branches
        | _ -> failwith "two cases")
    |> refused "is read before a test"
    inMatch (fun (subject, tree, branches) -> subject, Tree.Switch(Place.Subject, (cases tree).Tail, None), branches)
    |> refused "branch 0 is never reached"
    let inUse edit =
        change "use" (fun body ->
            match body.Form with
            | Form.Apply(head, items) -> { body with Form = Form.Apply(edit head, items) }
            | other -> failwith $"{other}")
    let sameAt types = inUse (fun head -> { head with Form = Form.Global({ Module = app; Name = "same" }, types) })
    sameAt [] |> refused "has 1 type variables and is given 0 types"
    sameAt [ Type.Unit ] |> refused "a use: expected"
    inUse (fun head -> { head with Form = Form.Local(0, []) }) |> refused "local 0 is not in scope"
    inUse (fun head -> { head with Form = Form.Global({ Module = app; Name = "gone" }, []) })
    |> refused "gone is not visible here"

[<Fact>]
let ``nesting can be deeper than a stack`` () =
    let count = 10_000
    let chain = String.Join(" + ", Array.create count "1")
    gives (Int(int64 count), "") ("it = " + chain)
    // Written out, each level is indented further, so the text of a deep program is far larger than the program.
    let list = String.Join(" :: ", Array.create 1000 "1") + " :: []"
    let choices = String.Join("", [ for index in 1..1000 -> $"if x == {index} then {index} else " ]) + "0"
    gives (Int 1000L, "") ("f x = " + choices + "\nit = f 1000")
    Assert.Contains("apply", textOf ("it = " + list))

[<Fact>]
let ``signs and undecided types are settled`` () =
    gives (List [ Int -5L; Int 5L; Int Int64.MinValue ], "") "n = 5\nit = [ -5, -(-n), -9223372036854775808 ]"
    gives (Float Double.NegativeInfinity, "") "it = 1 / -0.0"
    // Nothing says which records this accessor is for.
    gives (Int 1L, "") "it = List.length [ .name ]"
