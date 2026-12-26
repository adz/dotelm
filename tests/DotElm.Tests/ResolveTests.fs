module DotElm.Tests.ResolveTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.MarkedSource
open DotElm.Tests.CheckingFixtures
open Xunit

let private equal (expected: string) (actual: string) = Assert.Equal(expected, actual)
let private run dependencies source = Resolve.run (application dependencies source) (parse source)
let private accepts dependencies body =
    let result = run dependencies (inModule body).Text
    equal "" (Diagnostics.text result.Diagnostics)
    result.Value
let private rejects dependencies body expected =
    let fixture = inModule body
    sameErrors fixture expected (run dependencies fixture.Text).Diagnostics

/// Nobody can change a library, so the advice is what it does offer.
[<Fact>]
let ``a name that a library does not have is answered with the names it has`` () =
    for body in [ "bad = List.mapp"; "import List exposing (mapp)\nbad = 1" ] do
        let problem = Assert.Single (run [] (inModule body).Text).Diagnostics
        Assert.Equal("R002", problem.Code)
        Assert.Contains("Use what List exposes: ", problem.Hint)
        Assert.Contains(" map,", problem.Hint)

let private bindings (resolved: ResolvedModule) =
    Map.ofList [
        for group in resolved.Groups do
            for binding in group.Bindings do
                match binding.Head with
                | BindingHead.Function(binder, _) -> binder.Name, binding
                | BindingHead.Destructure _ -> ()
    ]

let private definition name resolved = Map.find name (bindings resolved)

/// Writes a resolved expression with every grouping shown and every name in full.
let private shown (resolved: ResolvedModule) name =
    let names = System.Collections.Generic.Dictionary<int, string>()
    for KeyValue(name, binding) in bindings resolved do
        names[binding.Id] <- name
    let reference value =
        match value with
        | Reference.Local id ->
            match names.TryGetValue id with
            | true, name -> name
            | _ -> "local"
        | Reference.Global info -> String.Join(".", info.Name.Module.Name) + "." + info.Name.Name
        | Reference.Broken _ -> "broken"
    let rec go (expr: Expr<unit>) =
        match expr.Form with
        | ExprForm.Value value -> reference value
        | ExprForm.Literal(Literal.Number(Integer number)) -> string number
        | ExprForm.Literal _ -> "literal"
        | ExprForm.List items -> "[" + String.Join(", ", List.map go items) + "]"
        | ExprForm.Infix(operator, left, right) -> $"({go left} {operator.Name.Name} {go right})"
        | ExprForm.Apply(head, arguments) -> "(" + String.Join(" ", go head :: List.map go arguments) + ")"
        | ExprForm.Lambda(_, body) -> $"(\\ {go body})"
        | other -> other.ToString()
    go (definition name resolved).Body

[<Fact>]
let ``one thing imported in several ways is one thing`` () =
    let resolved =
        accepts
            []
            "import List as L exposing (map)\nimport List as L\nimport List as Other exposing (map, sort)\nf = L.map identity\ng = map identity\nh = Other.map identity\ni = List.map identity"
    for name in [ "f"; "g"; "h"; "i" ] do
        equal "(List.map Basics.identity)" (shown resolved name)

[<Fact>]
let ``two things with one name are ambiguous only where the name is used`` () =
    let a, b = app "A" "x : Int\nx =\n    ()\n", app "B" "x : Bool\nx =\n    ()\n"
    let resolved = accepts [ a; b ] "import A exposing (..)\nimport B exposing (..)\nf = A.x\ng = B.x"
    equal "A.x" (shown resolved "f")
    equal "B.x" (shown resolved "g")
    equal "x" (shown (accepts [ a; b ] "import A exposing (..)\nimport B exposing (x)\nx = 1\nf = x") "f")
    for imports in [ "import A exposing (x)\nimport B exposing (x)"; "import B exposing (..)\nimport A exposing (x)" ] do
        rejects [ a; b ] $"{imports}\nbad = «x»" [ error 1 "R003" "one value in scope" "ambiguous value 'x': A.x, B.x" ]
    let shared = app "C" "max : Int\nmax =\n    ()\n"
    rejects [ shared ] "import C exposing (max)\nbad = «max»" [
        error 1 "R003" "one value in scope" "ambiguous value 'max': Basics.max, C.max"
    ]
    rejects [ a; b ] "import A as Q\nimport B as Q\nbad = «Q.x»" [
        error 1 "R003" "one value in scope" "ambiguous value 'Q.x': A.x, B.x"
    ]
    // A type and a module alias may share a spelling, as elm/http does.
    let body = app "Body" "type Body = Body Int\n"
    accepts [ body ] "import Body as Body exposing (Body)\nf : Body -> Body\nf x = x\ng = Body.Body 1" |> ignore

/// As in Elm: a type that an import names takes the place of what came with (..) or with every module.
[<Fact>]
let ``a type that an import names is meant, not one that came along`` () =
    let own, other = app "Own" "type Order = First\ntype Sub = Second\n", app "Other" "type Sub = Third\n"
    for imports in
        [ "import Own exposing (Order, Sub)"; "import Other exposing (..)\nimport Own exposing (Order, Sub)" ] do
        let resolved = accepts [ own; other ] $"{imports}\nf : Order -> Sub\nf x = Own.Second"
        match (definition "f" resolved).Annotation with
        | Some { Body = Type.Function(Type.Named(first, []), Type.Named(second, [])) } ->
            for name in [ first; second ] do
                equal "Own" (String.Join(".", name.Module.Name))
        | found -> failwith $"{found}"

[<Fact>]
let ``a type is imported by name once, or the last import counts`` () =
    let a, b = app "A" "type T = T Int\n", app "B" "type T = T Bool\n"
    let twice = "import A exposing (T)\nimport B exposing («T»)\nf : T -> T\nf x = x\ng : T\ng = B.T True"
    let refused = error 1 "R022" "one import of each type name" "'T' from A and from B"
    rejects [ a; b ] twice [ refused ]
    // Also when nothing uses it: the import itself is the mistake.
    rejects [ a; b ] "import A exposing (T)\nimport B exposing («T»)\nf = 1" [ refused ]
    // One type named twice is no doubt, and neither is taking everything from one of the modules.
    accepts [ a ] "import A exposing (T)\nimport A as Q exposing (T)\nf : T -> T\nf x = x" |> ignore
    // Like the official compiler.
    let lenient body =
        let fixture = inModule body
        let context = { application [ a; b ] fixture.Text with RepeatedImports = RepeatedImports.LastCounts }
        let result = Resolve.run context (parse fixture.Text)
        equal "" (Diagnostics.text result.Diagnostics)
        result.Value
    let meansB body =
        match (definition "f" (lenient body)).Annotation with
        | Some { Body = Type.Function(Type.Named(name, []), _) } -> equal "B" (String.Join(".", name.Module.Name))
        | other -> failwith $"{other}"
    meansB (twice.Replace("«", "").Replace("»", ""))
    meansB "import A exposing (..)\nimport B exposing (T)\nf : T -> T\nf x = x"
    // What a later import brings in with (..) is one more meaning, there as well.
    let both = inModule "import B exposing (T)\nimport A exposing (..)\nf : «T»\nf = B.T True"
    let context = { application [ a; b ] both.Text with RepeatedImports = RepeatedImports.LastCounts }
    sameErrors
        both
        [ error 1 "R003" "one type in scope" "ambiguous type 'T': A.T, B.T" ]
        (Resolve.run context (parse both.Text)).Diagnostics

[<Fact>]
let ``a name must exist and be offered by the module it is taken from`` () =
    let a =
        signatures
            "app"
            "A"
            coreModules
            "module A exposing (Token, make)\nimport Basics exposing (..)\ntype Token = Token Int\nmake : Int -> Token\nmake =\n    ()\n"
    rejects [] "bad = «missing»" [ error 1 "R001" "value in scope" "unknown value 'missing'" ]
    rejects [] "import Maybe as M2\nbad = «Missing.map» identity" [
        error 1 "R001" "module qualifier in scope" "unknown qualifier 'Missing'"
    ]
    rejects [ a ] "import A as B\nbad = «A.make» 1" [
        error 1 "R001" "module qualifier in scope" "unknown qualifier 'A'"
    ]
    rejects [ a ] "import A\nbad = «A.Token»" [ error 1 "R002" "exposed value" "unexposed value 'A.Token'" ]
    // As in Elm, this asks for the constructors there are, also when there are none.
    accepts [ a ] "import A exposing (Token(..), make)\nf : Token\nf = make 1" |> ignore
    rejects [ a ] "import A exposing (Token(..), make)\nf = «Token» 1" [
        error 1 "R001" "value in scope" "unknown value 'Token'"
    ]
    rejects [ a ] "import A exposing («hidden», «2:Hidden»)\nf = hidden" [
        error 1 "R002" "exposed value" "unexposed value 'A.hidden'"
        error 2 "R002" "exposed type" "unexposed type 'A.Hidden'"
    ]
    rejects [ a ] "import A exposing (..)\nbad = «Token»" [ error 1 "R001" "value in scope" "unknown value 'Token'" ]
    rejects [] "bad : «Missing» -> Int\nbad x = x" [ error 1 "R001" "type in scope" "unknown type 'Missing'" ]
    rejects [] "import «Nowhere»\nf = Nowhere.x" [ error 1 "R001" "visible module" "unknown module 'Nowhere'" ]
    rejects [] "bad = «1:one»\nalso = «2:two»\nlast = Just «3:three»" [
        for mark, name in [ 1, "one"; 2, "two"; 3, "three" ] ->
            error mark "R001" "value in scope" $"unknown value '{name}'"
    ]

[<Fact>]
let ``what a module offers is checked`` () =
    let check header body expected =
        let fixture = read $"module M exposing ({header})\n{body}\n"
        sameErrors fixture expected (run [] fixture.Text).Diagnostics
    check "«f», «2:T», («3:<+>»)" "g = 1" [
        error 1 "R001" "value declared in this module" "unknown value 'f'"
        error 2 "R001" "type declared in this module" "unknown type 'T'"
        error 3 "R001" "operator declared in this module" "unknown operator '<+>'"
    ]
    check "«User(..)»" "type alias User = { name : String }" [
        error 1 "R013" "custom union type" "record alias 'User'"
    ]
    check "«Number(..)»" "type alias Number = Int" [ error 1 "R013" "custom union type" "type alias 'Number'" ]
    check "«f», «2:f»" "f = 1" [ error 2 "R004" "name exposed once" "duplicate 'f'" |> near 1 "First binding of 'f'." ]
    let chosen header body = (run [] $"module M exposing ({header})\n{body}\n").Value.Exports
    Assert.Equal(
        {
            Values = Set.ofList [ "User"; "B"; "C" ]
            Types = Map.ofList [ "User", false; "Open", true; "Closed", false ]
            Operators = Set.empty
        },
        chosen
            "User, Open(..), Closed"
            "type alias User = { name : String }\ntype Open = B | C\ntype Closed = D\nhidden = 1"
    )
    Assert.Equal<Set<string>>(Set.ofList [ "f"; "D" ], (chosen ".." "type Closed = D\nf = 1").Values)

[<Fact>]
let ``nothing inside a module hides a name it already binds`` () =
    let again name = error 2 "R004" "fresh local name" $"duplicate '{name}'" |> near 1 $"First binding of '{name}'."
    rejects [] "f «1:x» = let «2:x» = True in x" [ again "x" ]
    rejects [] "f («1:x», «2:x») = x" [ again "x" ]
    rejects [] "f «1:x» «2:x» = x" [ again "x" ]
    rejects [] "«1:x» = 1\nf «2:x» = x" [ again "x" ]
    rejects [] "f «1:x» = \\«2:x» -> x" [ again "x" ]
    rejects [] "f «1:x» =\n    case 1 of\n        «2:x» -> x" [ again "x" ]
    rejects [] "f r =\n    let\n        { «1:x» } = r\n        «2:x» = 1\n    in\n    x" [ again "x" ]
    rejects [] "«1:x» = 1\n«2:x» = 2" [
        error 2 "R004" "unique top-level name" "duplicate 'x'" |> near 1 "First binding of 'x'."
    ]
    // Separate scopes may use one name, and an imported name is free to take.
    accepts
        []
        "f x = (\\y -> y) x\ng x = case x of\n        Just y -> y\n        Nothing -> (\\y -> y) x\nidentity x = x"
    |> ignore

[<Fact>]
let ``the first of two definitions keeps the name`` () =
    let resolved = (run [] "module M exposing (..)\nx = 1\nx = 2\ny = x\n").Value
    let first = resolved.Groups |> List.collect _.Bindings |> List.minBy _.Range.Start.Offset
    match (definition "y" resolved).Body.Form with
    | ExprForm.Value(Reference.Local id) -> Assert.Equal(first.Id, id)
    | other -> failwith $"{other}"

[<Fact>]
let ``constructors hidden behind a failed import are not called missing`` () =
    let fixture = inModule "import Broken exposing (Shape(..))\na = Circle\nb = Shape"
    let id = moduleId "app" "Broken"
    let context = application [] fixture.Text
    let context = {
        context with
            VisibleModules = Map.add [ "Broken" ] id context.VisibleModules
            Dependencies = Map.add id (Dependency.Blocked(id, None, [ "Broken.elm:1:R001:0" ])) context.Dependencies
    }
    sameErrors fixture [] (Resolve.run context (parse fixture.Text)).Diagnostics

[<Fact>]
let ``every declaration can be pointed to`` () =
    let fixture = inModule "«1:f» : Int\nf = 1\n«2:g» = 2\ntype «3:T» = «4:A»\ntype alias «5:User» = { name : String }"
    let origins = (run [] fixture.Text).Value.Origins
    let own name = global' "app" "M" name
    for mark, key, message in
        [
            1, OriginKey.Value(own "f"), "Value declared here."
            2, OriginKey.Value(own "g"), "Value declared here."
            3, OriginKey.Type(own "T"), "Type declared here."
            4, OriginKey.Value(own "A"), "Value declared here."
            5, OriginKey.Type(own "User"), "Type declared here."
            5, OriginKey.Value(own "User"), "Value declared here."
        ] do
        Assert.Equal(
            { Path = "M.elm"; Range = fixture.Marks[mark]; Message = message; Origin = Some key },
            origins[key]
        )
    Assert.Equal(6, origins.Count)

[<Fact>]
let ``record labels are not bindings but must not repeat`` () =
    rejects [] "bad = { «1:x» = True, «2:x» = False }" [
        error 2 "R004" "unique field label" "duplicate 'x'" |> near 1 "First binding of 'x'."
    ]
    rejects [] "bad r = { r | «1:x» = True, «2:x» = «3:missing» }" [
        error 2 "R004" "unique field label" "duplicate 'x'" |> near 1 "First binding of 'x'."
        error 3 "R001" "value in scope" "unknown value 'missing'"
    ]
    accepts [] "y = 1\nf x = .x { y = \"ok\", x = x }" |> ignore
    rejects [] "bad = { «r» | x = 1 }" [ error 1 "R001" "value in scope" "unknown value 'r'" ]

[<Fact>]
let ``operators group by precedence, then by side`` () =
    let resolved =
        accepts
            []
            "a = 2 ^ 3 ^ 4\nb = 8 // 2 // 2\nc = 1 :: [] ++ []\nd = 1 + 2 * 3 - 4\ne x = x |> identity |> (+) 1\nf = 1 == 2 || 3 < 4 && 5 > 6\ng = (1 + 2) * 3\nh = 1 * 2 + 3 * 4 ^ 5 - 6"
    for name, expected in
        [
            "a", "(2 ^ (3 ^ 4))"
            "b", "((8 // 2) // 2)"
            "c", "(1 :: ([] ++ []))"
            "d", "((1 + (2 * 3)) - 4)"
            "e", "((local |> Basics.identity) |> (Basics.add 1))"
            "f", "((1 == 2) || ((3 < 4) && (5 > 6)))"
            "g", "((1 + 2) * 3)"
            "h", "(((1 * 2) + (3 * (4 ^ 5))) - 6)"
        ] do
        equal expected (shown resolved name)

[<Fact>]
let ``operators that do not group must be parenthesised`` () =
    rejects [] "bad = True == False «==» True" [
        error 1 "R009" "parenthesised operator chain" "non-associative operators '==' and '=='"
    ]
    rejects [] "bad = identity << identity «>>» identity" [
        error 1 "R009" "parenthesised operator chain" "conflicting associativity for '<<' and '>>'"
    ]
    // The operands still have their own errors.
    rejects [] "bad = 1 < «1:missing» «2:>» 3 + «3:also»" [
        error 1 "R001" "value in scope" "unknown value 'missing'"
        error 2 "R009" "parenthesised operator chain" "non-associative operators '<' and '>'"
        error 3 "R001" "value in scope" "unknown value 'also'"
    ]

[<Fact>]
let ``only an authorised library declares operators`` () =
    let fixture = inModule "«infix left 6 (<+>) = add»\nadd a b = a"
    sameErrors
        fixture
        [ error 1 "R010" "ordinary application declaration" "operator declaration" ]
        (run [] fixture.Text).Diagnostics
    let source = "module M exposing (..)\ninfix left 6 (<+>) = plus\nplus a b = a\nf = 1 <+> 2 <+> 3\ng = (<+>)\n"
    let resolved = Resolve.run { application [] source with AllowOperators = true } (parse source)
    equal "" (Diagnostics.text resolved.Diagnostics)
    equal "((1 <+> 2) <+> 3)" (shown resolved.Value "f")
    equal "plus" (shown resolved.Value "g")
    let names = resolved.Value.Groups |> List.map (fun group -> group.Bindings |> List.map (fun binding -> binding.Id))
    Assert.Equal<int list>([ 0 ], names.Head)
    // The imported one is meant inside, as in elm/parser.
    let again = "module M exposing (..)\ninfix left 6 (+) = plus\nplus = (+)\n"
    let resolved = Resolve.run { application [] again with AllowOperators = true } (parse again)
    equal "" (Diagnostics.text resolved.Diagnostics)
    equal "Basics.add" (shown resolved.Value "plus")

[<Fact>]
let ``signatures belong to the definition right after them`` () =
    rejects [] "f : Int\n«g» = 1" [ error 1 "R007" "definition of 'f'" "definition of 'g'" ]
    rejects [] "«f» : Int\ntype T = T" [ error 1 "R007" "definition of 'f'" "no definition" ]
    rejects [] "x =\n    let\n        f : Int\n        «g» = 1\n    in\n    g" [
        error 1 "R007" "definition of 'f'" "definition of 'g'"
    ]
    let resolved = accepts [] "f : a -> b -> a\nf x _ = x\ng : number -> { r | x : number } -> r\ng _ rest = g 1 rest"
    equal "a -> b -> a" (TypeText.scheme (definition "f" resolved).Annotation.Value)
    equal "number -> { r | x : number } -> r" (TypeText.scheme (definition "g" resolved).Annotation.Value)

[<Fact>]
let ``patterns take constructors with all their arguments`` () =
    rejects [] "f (Just x «y») = x" [ error 1 "R008" "1 constructor argument" "2 constructor arguments" ]
    rejects [] "f «(Just)» = 1" [ error 1 "R008" "1 constructor argument" "0 constructor arguments" ]
    rejects [] "type alias User = { name : String }\nf («User» name) = name" [
        error 1 "R012" "union constructor pattern" "record alias constructor 'User'"
    ]
    rejects [] "f («Missing» «2:x») «3:x» = x" [
        error 1 "R001" "value in scope" "unknown value 'Missing'"
        error 3 "R004" "fresh local name" "duplicate 'x'" |> near 2 "First binding of 'x'."
    ]
    accepts [] "type Run = Run (Int -> Int)\nf (Run g) = g 1" |> ignore
    rejects [] "f «(a, b, c, d)» = a\ng = «2:(1, 2, 3, 4)»" [
        error 1 "R014" "2 or 3 tuple items" "4 tuple items"
        error 2 "R014" "2 or 3 tuple items" "4 tuple items"
    ]

[<Fact>]
let ``a value must not need itself before it exists`` () =
    let eager name path = error 1 "G002" "acyclic eager bindings" path
    rejects [] "«ones» = 1 :: ones" [ eager "ones" "ones -> ones" ]
    rejects [] "ones : List Int\n«ones» = 1 :: ones" [ eager "ones" "ones -> ones" ]
    rejects [] "«a» = b\nb = c\nc = a" [ eager "a" "a -> b -> c -> a" ]
    rejects [] "f x =\n    let\n        «ones» = x :: ones\n    in\n    ones" [ eager "ones" "ones -> ones" ]
    rejects [] "f x =\n    let\n        («a», b) = (b, x)\n    in\n    a" [ eager "a" "a -> a" ]
    // Elm refuses a local value that refers to itself, however late it would do so.
    rejects [] "f x =\n    let\n        «s» = \\_ -> g\n        g = \\_ -> s\n    in\n    x" [ eager "s" "s -> g -> s" ]
    rejects [] "f x =\n    let\n        g y = h\n        «h» = \\_ -> g\n    in\n    x" [ eager "h" "h -> g -> h" ]
    accepts [] "f x =\n    let\n        g y = h y\n        h y = g y\n    in\n    g x" |> ignore
    let resolved =
        accepts
            []
            "type Stream = Stream (() -> Stream)\nstream = Stream (\\_ -> stream)\neven n = if n == 0 then True else odd (n - 1)\nodd n = if n == 0 then False else even (n - 1)\nuse = even 2"
    Assert.Equal<(bool * int) list>(
        [ true, 1; true, 2; false, 1 ],
        resolved.Groups |> List.map (fun group -> group.Recursive, group.Bindings.Length)
    )

[<Fact>]
let ``definitions come after what they use, wherever they are written`` () =
    let order body =
        (accepts [] body).Groups
        |> List.map (fun group ->
            group.Bindings
            |> List.map (fun binding ->
                match binding.Head with
                | BindingHead.Function(binder, _) -> binder.Name
                | _ -> "_"))
    Assert.Equal<string list list>([ [ "c" ]; [ "b" ]; [ "a" ]; [ "d" ] ], order "a = b\nb = c\nc = 1\nd = 2")
    // A use inside a nested definition counts for the one around it.
    Assert.Equal<string list list>(
        [ [ "b" ]; [ "a" ] ],
        order "a x =\n    let\n        inner y = b\n    in\n    inner x\nb = 1"
    )

[<Fact>]
let ``nodes are numbered from the top, left to right`` () =
    let resolved = accepts [] "f x = x + 1 * 2\ng = [ 1, 2 ]"
    let rec ids (expr: Expr<unit>) =
        expr.Id
        :: (match expr.Form with
            | ExprForm.Infix(_, left, right) -> ids left @ ids right
            | ExprForm.List items -> List.collect ids items
            | _ -> [])
    Assert.Equal<int list>([ 1; 2; 3; 4; 5 ], ids (definition "f" resolved).Body)
    Assert.Equal<int list>([ 6; 7; 8 ], ids (definition "g" resolved).Body)
    match (definition "f" resolved).Head with
    | BindingHead.Function(_, [ argument ]) -> Assert.Equal(0, argument.Id)
    | other -> failwith $"{other}"

[<Fact>]
let ``long flat code needs no deep stack`` () =
    let sum = String.Join(" + ", Seq.replicate 20_000 "1")
    let cons = String.Join(" :: ", Seq.replicate 20_000 "1") + " :: []"
    let elses = String.concat "" [ for index in 1..20_000 -> $"if n == {index} then {index} else " ] + "0"
    let source = $"module M exposing (..)\na = {sum}\nb = {cons}\nc n = {elses}\n"
    let work () =
        let result = run [] source
        equal "" (Diagnostics.text result.Diagnostics)
    let mutable failure: exn = null
    let thread =
        Threading.Thread(
            (fun () ->
                try
                    work ()
                with error ->
                    failure <- error),
            1024 * 1024
        )
    thread.Start()
    thread.Join()
    if not (isNull failure) then raise failure

[<Fact>]
let ``a name lost to damage or a failed import is not reported again`` () =
    let body =
        "import Broken exposing (thing)\nimport Partly exposing (..)\na = lost 1\nb = Broken.any\nc = thing\nd = known\ne = Partly.known\nf : Shape\nf = 1\ng = «missing»\nh = «2:Partly.other»"
    let fixture = inModule body
    let id name = moduleId "app" name
    let nowhere = fixture.Marks[1]
    let context = application [] fixture.Text
    let context = {
        context with
            VisibleModules =
                context.VisibleModules |> Map.add [ "Broken" ] (id "Broken") |> Map.add [ "Partly" ] (id "Partly")
            Dependencies =
                context.Dependencies
                |> Map.add (id "Broken") (Dependency.Blocked(id "Broken", None, [ "Broken.elm:1:R001:0" ]))
                |> Map.add
                    (id "Partly")
                    (Dependency.Blocked(
                        id "Partly",
                        Some {
                            Module = id "Partly"
                            Values = Set.ofList [ "known" ]
                            Types = Map.ofList [ "Shape", 0 ]
                            Operators = Set.empty
                        },
                        [ "Partly.elm:1:T001:0" ]
                    ))
            Damage = [
                {
                    Range = nowhere
                    ErrorIndex = 0
                    Values = Set.ofList [ "lost" ]
                    Types = Set.empty
                    Operators = Set.empty
                    UnknownBindings = false
                    Imports = false
                },
                [ "M.elm:0:P001:0" ]
            ]
    }
    let result = Resolve.run context (parse fixture.Text)
    sameErrors
        fixture
        [
            error 1 "R001" "value in scope" "unknown value 'missing'"
            error 2 "R002" "exposed value" "unexposed value 'Partly.other'"
        ]
        result.Diagnostics
    let causes name =
        match (definition name result.Value).Body.Form with
        | ExprForm.Value(Reference.Broken ids)
        | ExprForm.Apply({ Form = ExprForm.Value(Reference.Broken ids) }, _) -> ids
        | other -> failwith $"{other}"
    Assert.Equal<string list>([ "M.elm:0:P001:0" ], causes "a")
    for name in [ "b"; "c" ] do
        Assert.Equal<string list>([ "Broken.elm:1:R001:0" ], causes name)
    for name in [ "d"; "e" ] do
        Assert.Equal<string list>([ "Partly.elm:1:T001:0" ], causes name)
    Assert.Equal<string list>([ "Partly.elm:1:T001:0" ], (definition "f" result.Value).AnnotationProblems)
    // With a declaration lost altogether, any unknown name might be the one that was lost.
    let unsure = {
        context with
            Damage = [ { fst context.Damage.Head with UnknownBindings = true }, [ "M.elm:0:P001:0" ] ]
    }
    let result = Resolve.run unsure (parse fixture.Text)
    sameErrors fixture [ error 2 "R002" "exposed value" "unexposed value 'Partly.other'" ] result.Diagnostics

[<Fact>]
let ``ports and library-only code need permission`` () =
    let commands = signatures core "Platform.Cmd" [] "module Platform.Cmd exposing (..)\ntype Cmd msg = Cmd\n"
    let rule =
        let shape = Type.Function(Type.Variable 0, Type.Named(global' core "Platform.Cmd" "Cmd", [ Type.Variable 1 ]))
        { Shape = { Variables = []; Body = shape }; PayloadVariable = 0; MessageVariable = 1 }
    let check (text: string) expected =
        let fixture = read text
        let context = application [ commands ] fixture.Text
        let atoms =
            Set.ofList [
                for home, name in [ "Basics", "Int"; "String", "String"; "Basics", "Bool" ] -> global' core home name
            ]
        let payload = {
            Atoms = atoms
            Containers = Set.ofList [ global' core "List" "List" ]
            Unit = true
            Tuples = true
            Records = true
        }
        let result =
            Resolve.run
                { context with AllowPorts = true; PortRules = [ rule ]; PortPayload = payload }
                (parse fixture.Text)
        sameErrors fixture expected result.Diagnostics
        result.Value
    let resolved =
        check
            "port module M exposing (..)\nimport Platform.Cmd exposing (Cmd)\nport send : List { a : Int } -> Cmd msg\nf = send []\n"
            []
    equal "List { a : Int } -> Platform.Cmd.Cmd a" (TypeText.scheme resolved.StaticValues["send"].Scheme)
    let check text expected = check text expected |> ignore
    check
        "port module M exposing (..)\nimport Platform.Cmd exposing (Cmd)\ntype Choice = Choice\nport send : «Choice -> Cmd msg»\n"
        [ error 1 "R011" "closed serialisable port payload" "M.Choice" ]
    check "port module M exposing (..)\nimport Platform.Cmd exposing (Cmd)\nport send : «Int -> Cmd Int»\n" [
        error 1 "R011" "supported port shape" "Int -> Platform.Cmd.Cmd Int"
    ]
    check "module M exposing (..)\nimport Platform.Cmd exposing (Cmd)\n«port send : Int -> Cmd msg»\n" [
        error 1 "R011" "port module" "ordinary module"
    ]
    rejects [] "bad = «Elm.Kernel.Basics.add»" [ error 1 "R010" "public Elm value" "kernel value" ]
    let fixture =
        read
            "module M exposing (..)\nimport Elm.Kernel.Basics\nf = Elm.Kernel.Basics.add\ng = «Elm.Kernel.Basics.add»\n"
    let view = {
        ValueInfo.Name = global' core "Elm.Kernel.Basics" "add"
        Scheme = { Variables = []; Body = Type.Unit }
        Kind = ValueKind.External "add"
    }
    let context = {
        application [] fixture.Text with
            AllowKernel = true
            KernelViews = Map.ofList [ "f", Map.ofList [ [ "Elm"; "Kernel"; "Basics"; "add" ], view ] ]
    }
    sameErrors
        fixture
        [ error 1 "K001" "catalog signature" "Elm.Kernel.Basics.add" ]
        (Resolve.run context (parse fixture.Text)).Diagnostics

[<Fact>]
let ``requires after the body has begun says to move it first`` () =
    rejects [] "f : Int -> Int\nf n =\n    if n > 0 then\n        «requires» n > 0\n        n\n    else\n        n" [
        error 1 "R018" "requires and ensures before the body" "'requires' inside the body"
    ]

[<Fact>]
let ``result in requires says it belongs in ensures`` () =
    rejects [] "f : Int -> Int\nf n =\n    requires «result» > 0\n    n" [
        error 1 "R019" "result only in ensures" "result in a requires condition"
    ]

[<Fact>]
let ``the same module resolves the same way every time`` () =
    let source =
        "module M exposing (..)\ntype T a = A a | B\nf x = case x of\n        A y -> y\n        B -> 1 + 2 * 3\ng = f (A 1)\n"
    Assert.Equal(run [] source, run [] source)
