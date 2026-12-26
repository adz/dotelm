module DotElm.Tests.InferTests

open System
open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.MarkedSource
open DotElm.Tests.CheckingFixtures
open Xunit

let private runIn (context: ModuleContext) =
    let resolved = Resolve.run context (parse context.Source.Text)
    let inferred = Infer.run resolved.Value
    inferred.Value, Diagnostics.arrange (resolved.Diagnostics @ inferred.Diagnostics)
let private run body = runIn (application [] (inModule body).Text)

let private schemeOf name (candidate: Candidate) =
    candidate.Groups
    |> List.collect _.Bindings
    |> List.pick (fun binding ->
        match binding.Head with
        | BindingHead.Function(binder, _) when binder.Name = name -> Some(TypeText.scheme candidate.Schemes[binder.Id])
        | _ -> None)

let private expressions (candidate: Candidate) =
    let found = ResizeArray<Expr<Type>>()
    let patterns = ResizeArray<Pattern<Type>>()
    let binders = ResizeArray<Binder>()
    let rec shape (item: Pattern<Type>) =
        patterns.Add item
        match item.Form with
        | PatternForm.Bind binder -> binders.Add binder
        | PatternForm.Alias(inner, binder) ->
            binders.Add binder
            shape inner
        | PatternForm.Tuple items
        | PatternForm.Constructor(_, items) -> List.iter shape items
        | PatternForm.Cons(head, tail) ->
            shape head
            shape tail
        | PatternForm.Record fields ->
            for _, binder in fields do
                binders.Add binder
        | _ -> ()
    let pending = Stack<Expr<Type>>()
    let group (item: BindingGroup<Type>) =
        for binding in item.Bindings do
            pending.Push binding.Body
            match binding.Head with
            | BindingHead.Function(binder, arguments) ->
                binders.Add binder
                List.iter shape arguments
            | BindingHead.Destructure item -> shape item
    List.iter group candidate.Groups
    while pending.Count > 0 do
        let expr = pending.Pop()
        found.Add expr
        match expr.Form with
        | ExprForm.Tuple items
        | ExprForm.List items ->
            for item in items do
                pending.Push item
        | ExprForm.Record fields
        | ExprForm.Update(_, fields) ->
            for _, item in fields do
                pending.Push item
        | ExprForm.Access(inner, _)
        | ExprForm.Negate inner -> pending.Push inner
        | ExprForm.Apply(head, items) ->
            for item in head :: items do
                pending.Push item
        | ExprForm.Infix(_, left, right) ->
            pending.Push left
            pending.Push right
        | ExprForm.If(condition, yes, no) ->
            for item in [ condition; yes; no ] do
                pending.Push item
        | ExprForm.Lambda(arguments, body) ->
            List.iter shape arguments
            pending.Push body
        | ExprForm.Let(groups, body) ->
            List.iter group groups
            pending.Push body
        | ExprForm.Case(subject, branches) ->
            pending.Push subject
            for item, body in branches do
                shape item
                pending.Push body
        | ExprForm.Value _
        | ExprForm.Literal _
        | ExprForm.Unit
        | ExprForm.Accessor _ -> ()
    found, patterns, binders

/// What every later stage relies on once a module has no errors.
let private complete (candidate: Candidate) =
    let found, patterns, binders = expressions candidate
    let bound = HashSet<int>(candidate.Variables.Keys)
    let rec closed extra kind =
        match kind with
        | Type.Variable id -> Assert.True(bound.Contains id || Set.contains id extra, $"variable {id} has no scope")
        | Type.Named(_, items)
        | Type.Tuple items -> List.iter (closed extra) items
        | Type.Function(argument, result) ->
            closed extra argument
            closed extra result
        | Type.Record(fields, tail) ->
            tail |> Option.iter (Type.Variable >> closed extra)
            for KeyValue(_, item) in fields do
                closed extra item
        | Type.Unit -> ()
        | Type.Poison _ -> failwith "a checked module has an unknown type in it"
    for expr in found do
        closed Set.empty expr.Type
    for item in patterns do
        closed Set.empty item.Type
    for binder in binders do
        let scheme = candidate.Schemes[binder.Id]
        closed (scheme.Variables |> List.map _.Id |> Set.ofList) scheme.Body
        match candidate.Quantifiers.TryGetValue binder.Id with
        | true, ids ->
            Assert.Equal(scheme.Variables.Length, ids.Length)
            for id, variable in List.zip ids scheme.Variables do
                Assert.Equal(variable.Constraint, candidate.Variables[id].Constraint)
        | _ -> Assert.Empty scheme.Variables
    for expr in found do
        match expr.Form with
        | ExprForm.Value(Reference.Global info) when not info.Scheme.Variables.IsEmpty ->
            Assert.Equal(info.Scheme.Variables.Length, candidate.Instantiations[expr.Id].Length)
        | ExprForm.Infix(operator, _, _) ->
            match operator.Function with
            | Reference.Global info when not info.Scheme.Variables.IsEmpty ->
                Assert.Equal(info.Scheme.Variables.Length, candidate.Instantiations[expr.Id].Length)
            | _ -> ()
        | _ -> ()

let private infers body expected =
    let candidate, diagnostics = run body
    Assert.Equal("", Diagnostics.text diagnostics)
    complete candidate
    let text = (inModule body).Text
    Assert.DoesNotContain(
        (Checker.checkModule (application [] text) (parse text)).Diagnostics,
        fun item -> not (item.Code.StartsWith 'C')
    )
    for name, scheme in expected do
        Assert.Equal($"{name} : {scheme}", $"{name} : {schemeOf name candidate}")

[<Fact>]
let ``conditions share argument and return types but not body locals`` () =
    infers "withdraw : Int -> Int\nwithdraw amount =\n    requires amount > 0\n    ensures result == amount\n    amount" [
        "withdraw", "Int -> Int"
    ]
    let _, wrongType = run "withdraw : Int -> Int\nwithdraw amount =\n    requires amount\n    amount"
    Assert.Contains(wrongType, fun diagnostic -> diagnostic.Code = "T001")
    let _, hiddenLocal =
        run "withdraw amount =\n    ensures result == hidden\n    let\n        hidden = amount\n    in\n    hidden"
    Assert.Contains(hiddenLocal, fun diagnostic -> diagnostic.Found.Contains "hidden")
    let _, shadowed = run "withdraw result =\n    ensures result == result\n    result"
    Assert.Contains(shadowed, fun diagnostic -> diagnostic.Hint.Contains "Rename")

[<Fact>]
let ``conditions use the annotated definition's own rigid type variables`` () =
    infers "same : a -> a\nsame value =\n    ensures result == value\n    value" [ "same", "a -> a" ]
    infers "first : List a -> Maybe a\nfirst items =\n    ensures result == Nothing\n    Nothing" [
        "first", "List a -> Maybe.Maybe a"
    ]

[<Fact>]
let ``invariants guard only their own opaque custom type and return Bool`` () =
    let valid =
        "module Example exposing (Account, zero)\ntype Account = Account Int\ninvariant (Account balance) -> balance > 0\nzero = Account 0\n"
    let _, diagnostics = runIn (application [] valid)
    Assert.Empty diagnostics
    let _, invalid = runIn (application [] (valid.Replace("balance > 0", "balance")))
    Assert.Contains(invalid, fun diagnostic -> diagnostic.Code = "T001")
    let _, transparent = runIn (application [] (valid.Replace("(Account, zero)", "(Account(..), zero)")))
    Assert.Contains(transparent, fun diagnostic -> diagnostic.Expected.Contains "opaque")

let private rejects body expected =
    let fixture = inModule body
    sameErrors fixture expected (snd (runIn (application [] fixture.Text)))
    let result = Checker.checkModule (application [] fixture.Text) (parse fixture.Text)
    sameErrors fixture expected (result.Diagnostics |> List.filter (fun item -> not (item.Code.StartsWith 'C')))
    Assert.True result.Checked.IsNone
let private mismatch mark wanted found = error mark "T001" wanted found

[<Fact>]
let ``nested aliases of extended records keep every field and what the inner one extends`` () =
    let aliases =
        "type alias Named r = { r | name : String }\ntype alias Aged r = { r | age : Int }\n"
        + "type alias Both r = Named (Aged r)\nage : Both {} -> Int\nage p = p.age\n"
    let both extra = "{ age : Int, " + extra + " }"
    for body, expected in
        [
            "no : Both { city : String } -> Both { town : String }\nno p = «p»",
            mismatch 1 (both "name : String, town : String") (both "city : String, name : String")
            "no : Both r -> String\nno p = p.«city»", error 1 "T003" "field 'city'" "fields 'age', 'name'"
            "no = age «{ name = \"x\", age = 3, city = \"y\" }»",
            mismatch 1 (both "name : String") "{ age : number, city : String, name : String }"
            "no : Both r -> Both s -> Both r\nno a b = «b»",
            mismatch 1 "{ r | age : Int, name : String }" "{ s | age : Int, name : String }"
        ] do
        rejects (aliases + body) [ expected ]

[<Fact>]
let ``the types of small definitions`` () =
    for body, name, scheme in
        [
            "compose f g x = f (g x)", "compose", "(a -> b) -> (c -> a) -> c -> b"
            "ident x = x", "ident", "a -> a"
            "one = 1", "one", "number"
            "decimal = 1e0", "decimal", "Float"
            "inc x = x + 1", "inc", "number -> number"
            "fields r = (r.x, r.y)", "fields", "{ r | x : a, y : b } -> (a, b)"
            "set r x = { r | x = x }", "set", "{ r | x : a } -> a -> { r | x : a }"
            "both x y = (x ++ y) < y", "both", "compappend -> compappend -> Bool"
            "ordered xs = List.sort xs", "ordered", "List comparable -> List comparable"
            "appendFunctions = [identity] ++ [identity]", "appendFunctions", "List (a -> a)"
            "eqFunctions = identity == identity", "eqFunctions", "Bool"
            "choose p x = if p then Just x else Nothing", "choose", "Bool -> a -> Maybe.Maybe a"
            "n : Float\nn = 1", "n", "Float"
            "restrict : Int -> Int\nrestrict x = x", "restrict", "Int -> Int"
            "recur : a -> Bool\nrecur x = recur [x]", "recur", "a -> Bool"
            "negative x = -x", "negative", "number -> number"
            "half x = x / 2", "half", "Float -> Float"
            "get = .name", "get", "{ r | name : a } -> a"
            "swap (a, b) = (b, a)", "swap", "(a, b) -> (b, a)"
            "name { first, last } = first ++ last",
            "name",
            "{ r | first : appendable, last : appendable } -> appendable"
            "pairUp ((a, _) as all) = (a, all)", "pairUp", "(a, b) -> (a, (a, b))"
            "total xs = List.foldl (+) 0 xs", "total", "List number -> number"
            "head xs = case xs of\n        [] -> Nothing\n        x :: _ -> Just x", "head", "List a -> Maybe.Maybe a"
            "size x = case x of\n        0 -> \"none\"\n        _ -> \"some\"", "size", "Int -> String"
            "unit () = ()", "unit", "() -> ()"
            "letters = ['a', 'b']", "letters", "List Char"
            "type alias User = { name : String, age : Int }\nmake = User \"Ann\"",
            "make",
            "Int -> { age : Int, name : String }"
            "type Box a = Box a\nunbox (Box x) = x", "unbox", "M.Box a -> a"
            "bump r = { r | n = r.n + 1 }", "bump", "{ r | n : number } -> { r | n : number }"
            "use r = (r.x + 1, { r | y = True })",
            "use",
            "{ r | x : number, y : Bool } -> (number, { r | x : number, y : Bool })"
        ] do
        infers body [ name, scheme ]

[<Fact>]
let ``definitions are general after their own group, and parameters never are`` () =
    infers "poly =\n    let\n        ident = identity identity\n    in\n    (ident True, ident \"s\")" [
        "poly", "(Bool, String)"
    ]
    infers "capture x =\n    let\n        k y = x\n    in\n    (k True, k \"s\")" [ "capture", "a -> (a, a)" ]
    infers "pair =\n    let\n        (i, j) = (identity, identity)\n    in\n    (i True, j \"s\")" [
        "pair", "(Bool, String)"
    ]
    infers "project =\n    let\n        get = .x\n    in\n    (get {x=True}, get {x=\"s\", y=False})" [
        "project", "(Bool, String)"
    ]
    infers
        "odd n = if n == 0 then False else even (n - 1)\neven n = if n == 0 then True else odd (n - 1)\na = odd 1\nb = odd 1.5"
        [ "odd", "number -> Bool"; "even", "number -> Bool"; "a", "Bool"; "b", "Bool" ]
    infers "both f x =\n    let\n        g y = (f y, x)\n    in\n    (g 1, g 2)" [
        "both", "(number -> a) -> b -> ((a, b), (a, b))"
    ]
    rejects "bad x =\n    let\n        y = x\n    in\n    (y True, y «\"s\"»)" [ mismatch 1 "Bool" "String" ]
    rejects "bad f = (f True, f «\"s\"»)" [ mismatch 1 "Bool" "String" ]
    // Within its own group a definition without a signature has one type.
    rejects "recur x = recur «[x]»" [ error 1 "T002" "finite type" "a = List a" ]

[<Fact>]
let ``the wrong part is what gets reported`` () =
    for body, wanted, found in
        [
            "bad : Int\nbad = «True»", "Int", "Bool"
            "bad = String.length «True»", "String", "Bool"
            "bad : a -> a\nbad x = «True»", "a", "Bool"
            "bad : a -> b\nbad x = «x»", "a", "b"
            "bad = 1 + «\"s\"»", "number", "String"
            "bad = compare «True» False", "comparable", "Bool"
            "bad = List.sort [«{x=True}»]", "comparable", "{ x : Bool }"
            "bad = [identity] ++ «\"s\"»", "List (a -> a)", "String"
            "r = { x = True }\nbad = { r | x = «\"s\"» }", "Bool", "String"
            "need : { x : Bool } -> Bool\nneed r = r.x\nbad = need «{x=True, y=\"s\"}»",
            "{ x : Bool }",
            "{ x : Bool, y : String }"
            "type Left = Left\ntype Right = Right\nbad : Left\nbad = «Right»", "M.Left", "M.Right"
            "bad = if «1» then 2 else 3", "Bool", "number"
            "bad = if True then 1 else «\"s\"»", "number", "String"
            "bad = [1, 2, «\"s\"»]", "number", "String"
            "bad : List (Int, String)\nbad = [(1, \"a\"), (2, «'b'»)]", "String", "Char"
            "bad : { a : Int, b : Bool }\nbad = { b = «1», a = 2 }", "Bool", "number"
            "f : Float -> Bool\nf x = case x of\n        «0» -> True\n        _ -> False", "Float", "Int"
            "f x = case x of\n        Just _ -> 1\n        «[]» -> 2", "Maybe.Maybe a", "List b"
            "f x = case x of\n        True -> 1\n        False -> «\"s\"»", "number", "String"
            "bad : Int -> Int\nbad = \\x -> «True»", "Int", "Bool"
            "bad : Int\nbad «x» = 1", "Int", "a -> b"
            "bad = -«\"s\"»", "number", "String"
        ] do
        rejects body [ mismatch 1 wanted found ]
    rejects "bad = «1» 2" [ mismatch 1 "function taking 1 argument" "number" ]
    rejects "bad = «not» True False" [ mismatch 1 "function taking 2 arguments" "Bool -> Bool" ]
    rejects "bad = «1.5» // 2" [ mismatch 1 "Int" "Float" ]
    rejects "self x = x «x»" [ error 1 "T002" "finite type" "a = a -> b" ]

[<Fact>]
let ``records say which field is missing`` () =
    let missing name fields = error 1 "T003" $"field '{name}'" fields
    rejects "r = { x = True }\nbad = { r | «y» = False }" [ missing "y" "fields 'x'" ]
    rejects "r = { x = True, z = 1 }\nbad = r.«y»" [ missing "y" "fields 'x', 'z'" ]
    rejects "bad = {}.«y»" [ missing "y" "no fields" ]
    rejects "bad : { r | x : Int } -> Int\nbad r = r.«y»" [ missing "y" "fields 'x'" ]
    rejects "f : { x : Int } -> Int\nf { x, «y» } = x" [ missing "y" "fields 'x'" ]
    rejects "bad = «1».x" [ mismatch 1 "{ r | x : a }" "number" ]
    rejects "bad = «{ identity | x = 1 }»" [ mismatch 1 "{ r | x : a }" "b -> b" ]

[<Fact>]
let ``separate mistakes are all reported, each once`` () =
    rejects "f : String -> Bool -> Int\nf s b = 1\nbad = f «1:True» «2:\"s\"»\nother : Int\nother = «3:False»" [
        mismatch 1 "String" "Bool"
        mismatch 2 "Bool" "String"
        mismatch 3 "Int" "Bool"
    ]
    rejects "other : Int\nother = «3:False»\nbad = f «1:True» «2:\"s\"»\nf : String -> Bool -> Int\nf s b = 1" [
        mismatch 3 "Int" "Bool"
        mismatch 1 "String" "Bool"
        mismatch 2 "Bool" "String"
    ]
    rejects "broken = «missing»\nuse = broken True\nother = String.length «2:False»" [
        error 1 "R001" "value in scope" "unknown value 'missing'"
        mismatch 2 "String" "Bool"
    ]
    rejects "a = 1 + «True»\nb = a + \"s\"\nc = b && b\nd = String.length «2:'c'»" [
        mismatch 1 "number" "Bool"
        mismatch 2 "String" "Char"
    ]
    // What was meant by `a` is not known, so its uses are not judged. `outer` does not use what is wrong inside it.
    rejects "a = String.length «2.5»\nb = a ++ \"x\"" [ mismatch 1 "String" "Float" ]
    rejects "outer =\n    let\n        inner = String.length «2.5»\n    in\n    1\nb = «2:outer» ++ \"x\"" [
        mismatch 1 "String" "Float"
        mismatch 2 "appendable" "number"
    ]
    // A signature is trusted even when its definition is wrong.
    rejects "f : Int -> Int\nf x = «\"s\"»\ng = f «2:True»" [ mismatch 1 "Int" "String"; mismatch 2 "Int" "Bool" ]
    rejects
        "f x =\n    let\n        y = «missing»\n        z : Int\n        z = «2:True»\n    in\n    (y, String.length «3:z»)"
        [
            error 1 "R001" "value in scope" "unknown value 'missing'"
            mismatch 2 "Int" "Bool"
            mismatch 3 "String" "Int"
        ]
    rejects "f (Just x «y») = x + 1\ng = f True\nh = not «2:1»" [
        error 1 "R008" "1 constructor argument" "2 constructor arguments"
        mismatch 2 "Bool" "number"
    ]
    rejects "f : «Missing» -> Int\nf x = x\ng = f True" [ error 1 "R001" "type in scope" "unknown type 'Missing'" ]
    rejects "pair : (Int, Int)\npair = («True», «2:\"s\"»)" [ mismatch 1 "Int" "Bool"; mismatch 2 "Int" "String" ]

[<Fact>]
let ``a signature must hold for every type it claims`` () =
    rejects "f : number -> number\nf x = «2:«1:x» / 2»" [ mismatch 1 "Float" "number"; mismatch 2 "number" "Float" ]
    rejects "f : a -> a -> Bool\nf x y = «1:x» < y" [ mismatch 1 "comparable" "a" ]
    rejects "f : { r | x : Int } -> { x : Int }\nf r = «r»" [ mismatch 1 "{ x : Int }" "{ r | x : Int }" ]
    infers "f : comparable -> comparable -> Bool\nf x y = x < y\ng : Int -> a -> Int\ng x _ = x" [
        "f", "comparable -> comparable -> Bool"
        "g", "Int -> a -> Int"
    ]
    infers "f : a -> a\nf x =\n    let\n        g : a -> a\n        g y = x\n    in\n    g x" [ "f", "a -> a" ]
    rejects "f : a -> (a, Int)\nf x =\n    let\n        g : a -> a\n        g y = y\n    in\n    (g x, «1:g «2:1»»)" [
        mismatch 1 "Int" "a"
        mismatch 2 "a" "number"
    ]

[<Fact>]
let ``annotation names survive three nested definitions`` () =
    infers ("""
f : a -> a
f value =
    let
        middle : a -> a
        middle item =
            let
                inner : a -> a
                inner other = value
            in
            inner item
    in
    middle value
    """) [ "f", "a -> a" ]

[<Fact>]
let ``siblings and unannotated enclosing functions add no annotation names`` () =
    infers ("""
first : a -> a
first value = value
second value =
    let
        keep : a -> a
        keep item = item
    in
    (keep value, keep True)
    """) [ "first", "a -> a"; "second", "a -> (a, Bool)" ]
    infers ("""
f : a -> (a, Bool)
f value =
    let
        first : b -> b
        first item = item
        second : b -> b
        second item = item
    in
    (first value, second True)
    """) [ "f", "a -> (a, Bool)" ]

[<Fact>]
let ``a nested annotation quantifies only its new names`` () =
    infers ("""
f : a -> (a, a)
f value =
    let
        keep : b -> a
        keep ignored = value
    in
    (keep True, keep "text")
    """) [ "f", "a -> (a, a)" ]

[<Fact>]
let ``number and comparable names keep their enclosing constraints`` () =
    infers ("""
f : number -> number
f value =
    let
        add : number -> number
        add item = value + item
    in
    add value
ordered : comparable -> Bool
ordered value =
    let
        less : comparable -> Bool
        less item = item < value
    in
    less value
    """) [ "f", "number -> number"; "ordered", "comparable -> Bool" ]

[<Fact>]
let ``a shared record tail survives nested annotations`` () =
    infers ("""
f : { r | value : a } -> { r | value : a }
f record =
    let
        keep : { r | value : a } -> { r | value : a }
        keep item = record
    in
    keep record
    """) [ "f", "{ r | value : a } -> { r | value : a }" ]

[<Fact>]
let ``a nested record annotation keeps each name's own meaning`` () =
    infers ("""
f : a -> { r | value : a } -> a
f first record =
    let
        read : { r | value : a } -> a
        read item = if True then item.value else first
        same : { r | value : a } -> { r | value : a }
        same item = record
    in
    read (same record)
    """) [ "f", "a -> { r | value : a } -> a" ]
    infers ("""
type alias Tagged tag item = { item : item, tag : tag }
f : item -> tag -> Tagged tag item -> ( item, tag )
f item tag tagged =
    let
        both : Tagged tag item -> tag -> ( item, tag )
        both other ignored = ( if True then other.item else item, tag )
    in
    both tagged tag
    """) [ "f", "a -> b -> { item : a, tag : b } -> (a, b)" ]

[<Fact>]
let ``destructuring lets retain annotation scope without generalising captures`` () =
    infers ("""
f : a -> (a, a)
f value =
    let
        (first, second) = (value, value)
        keep : a -> a
        keep ignored = first
    in
    (keep second, first)
    """) [ "f", "a -> (a, a)" ]

[<Fact>]
let ``mutually recursive annotated lets share only enclosing names`` () =
    infers ("""
f : a -> a
f value =
    let
        first : Bool -> a
        first done = if done then value else second True
        second : Bool -> a
        second done = if done then value else first True
    in
    first False
    """) [ "f", "a -> a" ]

[<Fact>]
let ``an annotated let may recurse at another type for its new name`` () =
    infers ("""
f : a -> a
f value =
    let
        repeat : b -> a
        repeat ignored = if True then value else repeat [ignored]
    in
    repeat ()
    """) [ "f", "a -> a" ]

[<Fact>]
let ``functions without a signature are general for the signed ones that they call`` () =
    let one = "one : (a -> a) -> List a -> List a\none change items = help change items\n"
    let help = "help change items = if True then one change items else List.map change items\n"
    for text in [ one + help; help + one ] do
        infers text [ "one", "(a -> a) -> List a -> List a"; "help", "(a -> a) -> List a -> List a" ]
    infers
        ("f : a -> ( List a, List Int )\nf value =\n    let\n"
         + "        signed : b -> List b\n        signed item = free item\n"
         + "        free item = if True then [ item ] else signed item\n"
         + "    in\n    ( signed value, free 1 )")
        [ "f", "a -> (List a, List Int)" ]

[<Fact>]
let ``a signature stays as written, whatever else the module works out`` () =
    infers
        "one = identity (identity 1)\ntwo = identity (identity True)\nf : (a -> b) -> a -> b\nf g x = g x\nthree = identity (identity 's')"
        [ "f", "(a -> b) -> a -> b" ]

[<Fact>]
let ``order and repetition change nothing`` () =
    let lines = [ "a = identity"; "b = a 1"; "c = (a True, b)"; "d x = List.map a x"; "e r = r.f (d [ 1 ])" ]
    let names = [ "a"; "b"; "c"; "d"; "e" ]
    let schemes order =
        let candidate, diagnostics = run (String.Join("\n", List.permute order lines))
        Assert.Equal("", Diagnostics.text diagnostics)
        names |> List.map (fun name -> schemeOf name candidate)
    let expected = schemes id
    Assert.Equal<string list>(
        [ "a -> a"; "number"; "(Bool, number)"; "List a -> List a"; "{ r | f : List number -> a } -> a" ],
        expected
    )
    Assert.Equal<string list>(expected, schemes (fun index -> 4 - index))
    Assert.Equal<string list>(expected, schemes (fun index -> (index + 2) % 5))
    let source = (inModule (String.Join("\n", lines))).Text
    let everything (candidate: Candidate, diagnostics: Diagnostic list) =
        (candidate.Resolved, candidate.Groups, candidate.Unknowns, diagnostics),
        (List.ofSeq candidate.Variables,
         List.ofSeq candidate.Schemes,
         List.ofSeq candidate.Quantifiers,
         List.ofSeq candidate.Instantiations)
    let first = everything (runIn (application [] source))
    for again in Array.Parallel.init 8 (fun _ -> runIn (application [] source)) do
        Assert.Equal(first, everything again)

[<Fact>]
let ``an error from an imported value's type points to its declaration`` () =
    let place = {
        Path = "Other.elm"
        Range = { Start = { Offset = 9; Line = 2; Column = 1 }; End = { Offset = 12; Line = 2; Column = 4 } }
        Message = "Value declared here."
        Origin = Some(OriginKey.Value(global' core "String" "length"))
    }
    let fixture = inModule "bad = String.length True\nother = String.length (1 + \"s\")"
    let context = {
        application [] fixture.Text with
            Origins = Map.ofList [ moduleId core "String", Map.ofList [ place.Origin.Value, place ] ]
    }
    match snd (runIn context) with
    | [ first; second; _ ]
    | [ first; second ] ->
        Assert.Equal<Related list>([ place ], first.Related)
        Assert.Empty second.Related
    | other -> failwith (Diagnostics.text other)

[<Fact>]
let ``an operator must stand for a function of two arguments`` () =
    let fixture = read "module M exposing (..)\ninfix left 6 («<+>») = not2\nnot2 : Bool -> Bool\nnot2 x = x\n"
    let context = { application [] fixture.Text with AllowOperators = true }
    sameErrors fixture [ mismatch 1 "function taking 2 arguments" "Bool -> Bool" ] (snd (runIn context))

[<Fact>]
let ``long flat code infers on a small stack`` () =
    let sum = String.Join(" + ", Seq.replicate 20_000 "1")
    let cons = String.Join(" :: ", Seq.replicate 20_000 "1") + " :: []"
    let elses = String.concat "" [ for index in 1..20_000 -> $"if n == {index} then {index} else " ] + "0"
    let mutable failure: exn = null
    let work () =
        try
            infers $"a = {sum}\nb = {cons}\nc n = {elses}" [
                "a", "number"
                "b", "List number"
                "c", "number -> number1"
            ]
        with error ->
            failure <- error
    let thread = Threading.Thread(work, 1024 * 1024)
    thread.Start()
    thread.Join()
    if not (isNull failure) then raise failure
