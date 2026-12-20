/// Builds each shared tree once. The matches have no catch-all, so a case added to a union stops this file compiling
/// until someone has decided what the stages do with it.
module Termacy.Elm.Tests.CheckingContractTests

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Xunit

let private place = { Offset = 0; Line = 1; Column = 1 }
let private range = { Start = place; End = place }
let private name text = { Value = text; Range = range }
let private equalText (expected: string) (actual: string) = Assert.Equal(expected, actual)

let rec private expressions (expr: Expr<'t>) : Expr<'t> list =
    let below =
        match expr.Form with
        | ExprForm.Value reference ->
            match reference with
            | Reference.Local _
            | Reference.Global _
            | Reference.Broken _ -> []
        | ExprForm.Literal literal ->
            match literal with
            | Literal.Number _
            | Literal.String _
            | Literal.Character _ -> []
        | ExprForm.Unit
        | ExprForm.Accessor _ -> []
        | ExprForm.Tuple items
        | ExprForm.List items -> items
        | ExprForm.Record fields
        | ExprForm.Update(_, fields) -> List.map snd fields
        | ExprForm.Access(inner, _)
        | ExprForm.Negate inner
        | ExprForm.Lambda(_, inner) -> [ inner ]
        | ExprForm.Apply(head, arguments) -> head :: arguments
        | ExprForm.Infix(_, left, right) -> [ left; right ]
        | ExprForm.If(condition, yes, no) -> [ condition; yes; no ]
        | ExprForm.Let(groups, body) ->
            [ for group in groups do
                  for binding in group.Bindings -> binding.Body ]
            @ [ body ]
        | ExprForm.Case(subject, branches) -> subject :: List.map snd branches

    expr :: List.collect expressions below

let rec private binders (pattern: Pattern<'t>) =
    match pattern.Form with
    | PatternForm.Bind binder -> [ binder.Id ]
    | PatternForm.Wildcard
    | PatternForm.Literal _
    | PatternForm.Unit
    | PatternForm.Nil
    | PatternForm.Broken _ -> []
    | PatternForm.Constructor(_, items)
    | PatternForm.Tuple items -> List.collect binders items
    | PatternForm.Cons(head, tail) -> binders head @ binders tail
    | PatternForm.Record fields -> [ for _, binder in fields -> binder.Id ]
    | PatternForm.Alias(inner, binder) -> binders inner @ [ binder.Id ]

let private tree value =
    let expr id form =
        { Expr.Id = id
          Range = range
          Type = value
          Form = form }

    let pattern id form =
        { Pattern.Id = id
          Range = range
          Type = value
          Form = form }

    let binder id text =
        { Binder.Id = id
          Name = text
          Range = range
          Global = None }

    let tuple =
        PatternForm.Tuple [ pattern 2 (PatternForm.Bind(binder 0 "x")); pattern 3 PatternForm.Wildcard ]

    let body = expr 4 (ExprForm.Value(Reference.Local 0))

    let lambda =
        expr 0 (ExprForm.Lambda([ pattern 1 (PatternForm.Alias(pattern 5 tuple, binder 1 "both")) ], body))

    let binding =
        { Binding.Id = 2
          Range = range
          Head = BindingHead.Function(binder 2 "f", [])
          Body = lambda
          Annotation = None
          AnnotationProblems = []
          SourceAnnotation = None
          Conditions = [] }

    expr
        6
        (ExprForm.Let(
            [ { Recursive = false
                Bindings = [ binding ] } ],
            expr 7 (ExprForm.Access(body, name "x"))
        ))

[<Fact>]
let ``one tree holds a module before and after inference`` () =
    let before = tree ()
    let after = tree (Type.Variable 3)
    Assert.Equal<int list>([ 6; 0; 4; 7; 4 ], expressions before |> List.map _.Id)
    Assert.Equal<int list>(expressions before |> List.map _.Id, expressions after |> List.map _.Id)

    match (List.item 1 (expressions after)).Form with
    | ExprForm.Lambda([ argument ], _) -> Assert.Equal<int list>([ 0; 1 ], binders argument)
    | other -> failwith $"expected the lambda second; found {other}"

[<Fact>]
let ``a candidate ties a general binding to the variables its uses fill in`` () =
    let id = { Package = "app"; Name = [ "M" ] }

    let own =
        { Id = 3
          Constraint = Constraint.Number
          RecordOnly = false }

    let scheme =
        { Variables = [ { own with Id = 0 } ]
          Body = Type.Variable 0 }

    let information =
        { ValueInfo.Name = { Module = id; Name = "f" }
          Scheme = scheme
          Kind = ValueKind.Definition }

    let contract =
        { Interface.Module = id
          Values = Map.ofList [ "f", information ]
          Types = Map.empty
          Operators = Map.empty
          ReferencedTypes = Map.empty }

    let quantifiers, instantiations, variables =
        Map.ofList [ 2, [ 3 ] ], Map.ofList [ 4, [ Type.Variable 3 ] ], Map.ofList [ 3, own ]

    for KeyValue(_, scoped) in quantifiers do
        Assert.Equal(contract.Values["f"].Scheme.Variables.Length, scoped.Length)

        for variable in scoped do
            Assert.True(Map.containsKey variable variables)

    equalText "number" (TypeText.scheme contract.Values["f"].Scheme)
    equalText "number" (TypeText.mono variables instantiations[4].Head)

[<Fact>]
let ``every kind of type, value and dependency is accounted for`` () =
    let typeKind =
        function
        | Type.Variable _
        | Type.Named _
        | Type.Function _
        | Type.Unit
        | Type.Tuple _
        | Type.Record _
        | Type.Poison _ -> true

    let valueKind =
        function
        | ValueKind.Definition
        | ValueKind.Constructor _
        | ValueKind.RecordConstructor _
        | ValueKind.External _ -> true

    let shape =
        function
        | TypeShape.Union _
        | TypeShape.Alias _
        | TypeShape.Opaque
        | TypeShape.Intrinsic -> true

    let dependency =
        function
        | Dependency.Ready _
        | Dependency.Blocked _ -> true

    Assert.True(
        typeKind (Type.Poison [ "M.elm:0:R001:0" ])
        && valueKind (ValueKind.RecordConstructor [ "name"; "age" ])
    )

    Assert.True(
        shape (TypeShape.Alias Type.Unit)
        && dependency (Dependency.Blocked({ Package = "app"; Name = [ "M" ] }, None, []))
    )

    let report =
        { Tree = None
          Errors = []
          Damage =
            [ { Range = range
                ErrorIndex = 0
                Values = Set.ofList [ "f" ]
                Types = Set.empty
                Operators = Set.empty
                UnknownBindings = false
                Imports = false } ] }

    Assert.Equal<Set<string>>(Set.ofList [ "f" ], report.Damage.Head.Values)
