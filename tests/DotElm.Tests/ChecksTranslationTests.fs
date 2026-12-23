module DotElm.Tests.ChecksTranslationTests

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.GenerateTests
open Xunit

let private model text =
    let sources = [
        { source "Translation" ("module Translation exposing (p)\n" + text) with Path = "checks/Translation.elm" }
    ]
    let modules = lower sources
    let definitions =
        modules
        |> Map.values
        |> Seq.collect (fun m -> m.Definitions |> List.collect snd)
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun d -> d.Name, d) |> Map.ofSeq
    let root = definitions[{ Module = appModule "Translation"; Name = "p" }]
    let rec arguments =
        function
        | Type.Function(a, b) -> a :: arguments b
        | _ -> []
    let plan = ChecksInput.make types (arguments root.Body.Type) |> Result.defaultWith failwith
    modules, definitions, root, plan

let private results definitions root plan =
    let context = ChecksTranslate.context definitions
    let diagram = ChecksSymbolic.solve context 30000 root plan (fun () -> false)
    let z3 =
        ChecksZ3.solve context { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 } root plan
    diagram, z3

[<Theory>]
[<InlineData(12)>]
[<InlineData(24)>]
let ``diagram exhaustion reports the limits used by this question`` maximum =
    let _, definitions, root, plan = model "p : Int -> Bool\np number = number + 1 > number"
    match ChecksSymbolic.solve (ChecksTranslate.context definitions) maximum root plan (fun () -> false) with
    | ChecksOutcome.Incomplete(_, _, reason) ->
        Assert.Equal(ChecksOutcome.Reason.DiagramBudget(maximum, maximum * 4), reason)
        Assert.Equal(
            $"Boolean diagram work or quick-time budget exhausted ({maximum} nodes / {maximum * 4} cached decisions)",
            ChecksOutcome.Reason.text reason
        )
    | outcome -> failwithf "Expected an exhausted diagram, got %A" outcome

[<Fact>]
let ``function inputs request the extensional backend without inspecting a message`` () =
    let _, definitions, root, plan =
        model "p : (Int -> Int) -> Int -> Bool\np function number = function number > number"
    let outcome = ChecksSymbolic.solve (ChecksTranslate.context definitions) 30000 root plan (fun () -> false)
    match outcome with
    | ChecksOutcome.Incomplete(_, _, reason) -> Assert.Equal(ChecksOutcome.Reason.NeedsExtensionalModel, reason)
    | _ -> failwithf "Expected a request for the extensional model, got %A" outcome

[<Theory>]
[<InlineData("\"float:first\" /= \"float:second\"")>]
[<InlineData("\"string:full\" == \"string:full\"")>]
[<InlineData("'😀' == '😀'")>]
[<InlineData("0.5 == 0.5")>]
let ``literal categories preserve equality without textual tags`` predicate =
    let _, definitions, root, plan = model ("p : Bool\np = " + predicate)
    let diagram, z3 = results definitions root plan
    Assert.True((diagram = ChecksOutcome.Valid), $"diagram: {diagram}")
    Assert.True((z3 = ChecksOutcome.Valid), $"z3: {z3}")

[<Fact>]
let ``distinct floating literals still need a floating point model`` () =
    let _, definitions, root, plan = model "p : Bool\np = 0.5 == 0.6"
    let diagram, z3 = results definitions root plan
    match diagram, z3 with
    | ChecksOutcome.Incomplete(_, _, reason), ChecksOutcome.Incomplete(_, _, solverReason) ->
        Assert.Equal(ChecksOutcome.Reason.Unsupported "equality of different Float literals is not modelled", reason)
        Assert.Equal(reason, solverReason)
    | _ -> failwithf "Distinct Float literals must remain unknown: %A / %A" diagram z3

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``branch paths narrow nested choices before matching and projecting`` nested =
    let choice =
        if nested then "if a then (if b then Just 1 else Nothing) else Just 1" else "if b then Just 1 else Nothing"
    let modules, definitions, root, plan =
        model (
            $"""p : Bool -> Bool -> Bool
p a b =
    let
        choice = {choice}
    in
    if b then
        case choice of
            Just n -> n == 1
            Nothing -> 1 // 0 == 0
    else
        True
    """
        )
    let diagram, z3 = results definitions root plan
    Assert.True((diagram = ChecksOutcome.Valid), $"diagram: {diagram}")
    Assert.True((z3 = ChecksOutcome.Valid), $"z3: {z3}")
    let report =
        Checks.Checker(Generated.library, Bootstrap.contents catalog.Value, TestSurroundings.current ()).Run modules
    Assert.All(report.Answers, fun answer -> Assert.True(answer.Verdict = Checks.Verdict.Proved, Checks.text report))

[<Fact>]
let ``identical structured branches share one value rather than doubling the translation`` () =
    let flags = [ for index in 1..16 -> $"flag{index}" ]
    let bindings =
        [ for index in 1..16 -> $"        value{index} = if flag{index} then value{index - 1} else value{index - 1}" ]
        |> String.concat "\n"
    let signature = String.concat " -> " ((flags |> List.map (fun _ -> "Bool")) @ [ "Int"; "Bool" ])
    let arguments = String.concat " " flags
    let source =
        $"p : {signature}\np {arguments} number =\n    let\n        value0 = Just (number, {{ value = number }})\n{bindings}\n    in\n    value16 == Just (number, {{ value = number }})"
    let _, definitions, root, plan = model source
    let diagram, z3 = results definitions root plan
    Assert.True((diagram = ChecksOutcome.Valid), $"diagram: {diagram}")
    Assert.True((z3 = ChecksOutcome.Valid), $"z3: {z3}")

[<Fact>]
let ``a reachable impossible projection is unknown rather than an unconstrained safe result`` () =
    let _, definitions, root, plan = model "p : Bool\np = True"
    let site = root.Body.Site
    let value: Expr = { Site = site; Type = ChecksInput.intType; Form = Form.Constant(Constant.Number(Integer 0I)) }
    let bad: Expr = {
        value with
            Form = Form.Part({ value with Type = Type.Tuple [ value.Type ]; Form = Form.Tuple [ value ] }, Step.Item 1)
    }
    let body = {
        root.Body with
            Form =
                Form.Let(
                    { Recursive = false; Bindings = [ { Local = 12; Name = "bad"; Quantified = []; Body = bad } ] },
                    root.Body
                )
    }
    let root = { root with Body = body }
    let diagram, z3 = results (definitions.Add(root.Name, root)) root plan
    match diagram, z3 with
    | ChecksOutcome.Incomplete(_, _, a), ChecksOutcome.Incomplete(_, _, b) ->
        Assert.Contains("projection", ChecksOutcome.Reason.text a)
        Assert.Contains("projection", ChecksOutcome.Reason.text b)
    | _ -> failwithf "impossible projection must not prove safety: %A / %A" diagram z3

[<Fact>]
let ``an exhaustive switch with no reachable case reports an invalid model not a program counterexample`` () =
    let _, definitions, root, plan = model "p : Bool\np = True"
    let site = root.Body.Site
    let subject: Expr = { Site = site; Type = ChecksInput.boolType; Form = Form.Constant(Constant.Bool false) }
    let unit: Expr = { Site = site; Type = Type.Unit; Form = Form.Constant Constant.Unit }
    let bad = {
        unit with
            Form =
                Form.Match(
                    subject,
                    Tree.Switch(Place.Subject, [ Test.Constant(Constant.Bool true), Tree.Leaf(0, []) ], None),
                    [ { Parameters = []; Body = unit } ]
                )
    }
    let root = {
        root with
            Body = {
                root.Body with
                    Form =
                        Form.Let(
                            {
                                Recursive = false
                                Bindings = [ { Local = 12; Name = "bad"; Quantified = []; Body = bad } ]
                            },
                            root.Body
                        )
            }
    }
    let diagram, z3 = results (definitions.Add(root.Name, root)) root plan
    match diagram, z3 with
    | ChecksOutcome.Incomplete(_, _, a), ChecksOutcome.Incomplete(_, _, b) ->
        Assert.Contains("reachable case", ChecksOutcome.Reason.text a)
        Assert.Contains("reachable case", ChecksOutcome.Reason.text b)
    | _ -> failwithf "invalid exhaustiveness is not a witness: %A / %A" diagram z3

[<Fact>]
let ``a projection in a branch the match made unreachable is a don't-care not an error`` () =
    let _, definitions, root, plan =
        model
            """p : Bool -> Bool
p flag =
    let
        result =
            if flag then Ok 1 else Err "no"
    in
    case result of
        Ok n -> n >= 0
        Err message -> True
    """
    let diagram, z3 = results definitions root plan
    Assert.True((diagram = ChecksOutcome.Valid), $"diagram: {diagram}")
    Assert.True((z3 = ChecksOutcome.Valid), $"z3: {z3}")

[<Fact>]
let ``a function result worked out on one path is not assumed equal on another`` () =
    let _, definitions, root, plan =
        model
            """type Colour = Red | Green
p : (Colour -> Int) -> Bool -> Int -> Bool
p f b x =
    let
        colour =
            if b then Red else Green

        first =
            f Red

        inner =
            if b then f colour else 0
    in
    inner == inner && (f colour == first || x /= 987655613)
    """
    let diagram, z3 = results definitions root plan
    Assert.True((diagram <> ChecksOutcome.Valid), $"diagram must not prove: {diagram}")
    Assert.True((z3 <> ChecksOutcome.Valid), $"z3 must not prove: {z3}")
