/// `returns` and `let` above the rules of a function: names for the result and for anything else.
module DotElm.Tests.RuleNamesTests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private tank rules =
    "module Tank exposing (scan)\n\n\n"
    + "scan : Int -> Bool -> ( Bool, { heater : Bool, inlet : Bool } )\n"
    + "scan level isFilling =\n"
    + rules
    + "    let\n        filling =\n            level < 60 || (isFilling && level < 80)\n    in\n"
    + "    ( filling, { heater = level >= 30, inlet = filling } )\n"

let private reportOf rules = Proofs.run [ source "Tank" (tank rules) ]

let private verdicts rules =
    (reportOf rules).Answers |> List.map (fun answer -> answer.Property.Name, answer.Verdict = Checks.Verdict.Proved)

[<Theory>]
[<InlineData("    returns ( _, outputs )\n    ensures not outputs.heater || level >= 30\n", true)>]
[<InlineData("    returns ( _, outputs )\n    ensures not outputs.heater || level >= 31\n", false)>]
[<InlineData("    let\n        low = level < 30\n    let\n        ( _, now ) = result\n    \
 ensures not (low && now.heater)\n",
             true)>]
[<InlineData("    returns pair\n    ensures (Tuple.second pair).inlet == Tuple.first pair\n", true)>]
[<InlineData("    let\n        ( _, { heater } ) =\n            result\n    ensures not heater || level > 29\n", true)>]
[<InlineData("    let\n        isLow =\n            level < 30\n\n        ( _, outputs ) =\n            result\n"
             + "    ensures not outputs.heater || not isLow\n",
             true)>]
[<InlineData("    returns ( next, outputs )\n    let\n        isLow : Int -> Bool\n        isLow at =\n"
             + "            at < 80\n    ensures not outputs.inlet || isLow level\n    ensures next == outputs.inlet\n",
             true)>]
[<InlineData("    returns ( next, outputs )\n    let\n        isLow at =\n            at < 80\n    requires isLow 10\n"
             + "    ensures not outputs.inlet || isLow level\n    ensures next /= outputs.inlet\n",
             false)>]
let ``a rule means the same with names as without`` (rules: string) (isProved: bool) =
    let found = verdicts rules
    Assert.NotEmpty found
    Assert.Equal(isProved, found |> List.forall snd)

let private isWrong (code: string) (part: string) text =
    let found = errorsOf [ moduleOf text ]
    Assert.True(List.length found = 1, $"%A{found}")
    Assert.Equal(code, found[0].Code)
    Assert.Contains(part, Diagnostics.text found)

[<Theory>]
[<InlineData("    returns ( _, outputs )\n    requires outputs.heater\n    ensures outputs.inlet\n",
             "R019",
             "result in a requires condition")>]
[<InlineData("    returns ( _, outputs )\n", "P001", "requires or ensures below these names")>]
[<InlineData("    returns ( _, outputs )\n    ensures outputs.heater\n    ensures outputs.other\n", "T003", "other")>]
// What is wrong in a name that three rules use is said once, and also when no rule uses it.
[<InlineData("    let\n        low =\n            level < \"\"\n    ensures low\n    ensures low\n    ensures low\n",
             "T001",
             "String")>]
[<InlineData("    let\n        low =\n            unheard\n    ensures level > 0\n", "R001", "unheard")>]
[<InlineData("    returns level\n    ensures level == level\n", "R004", "level")>]
let ``what is wrong with a name is said once`` (rules: string) (code: string) (part: string) =
    isWrong code part (tank rules)

[<Fact>]
let ``the names are not those of the body`` () =
    let text =
        (tank "    returns ( next, _ )\n    ensures next || level >= 60\n").Replace("inlet = filling", "inlet = next")
    isWrong "R001" "'next', which is only for the rules above the body" text

[<Fact>]
let ``returns and let stay ordinary where no rules follow`` () =
    let text =
        "module Main exposing (..)\n\n\nreturns : Int -> Int\nreturns one =\n    one\n\n\nuse : Int\nuse =\n"
        + "    returns 3\n\n\nbelow : Int\nbelow =\n    let\n        one =\n            1\n    in\n    returns one\n"
    Assert.Empty(errorsOf [ moduleOf text ])

/// The same function without a `let` in its body, so that a wrong word above it can be read as a function.
let private short rules =
    "module Tank exposing (scan)\n\n\nscan : Int -> Bool -> ( Bool, Bool )\nscan level isFilling =\n"
    + rules
    + "    ( level < 60, isFilling )\n"

// Each of these gave up to four messages, and none named the right word.
[<Theory>]
[<InlineData("    require level >= 0\n    ensures level >= 0\n", "Write requires.")>]
[<InlineData("    require level >= 0\n", "Write requires.")>]
[<InlineData("    requires level >= 0\n    ensure level >= 0\n", "Write ensures.")>]
[<InlineData("    return ( next, outputs )\n    ensures next\n", "write returns")>]
[<InlineData("    returns next, outputs\n    ensures next\n", "Write returns ( first, second ).")>]
[<InlineData("    need FileSystem\n", "Write needs.")>]
[<InlineData("    needs files\n", "names with a capital")>]
[<InlineData("    needs FileSystem Terminal\n", "commas between them")>]
let ``a rule word that is nearly right names the right one, once`` (rules: string) (hint: string) =
    for text in [ tank rules; short rules ] do
        let found = errorsOf [ moduleOf text ]
        Assert.True(List.length found = 1, $"%A{found}")
        Assert.Contains(hint, Diagnostics.text found)

[<Fact>]
let ``a function of the project can have the name of such a word`` () =
    let text =
        "module Main exposing (..)\n\n\nrequire : Int -> Int\nrequire one =\n    one\n\n\n"
        + "use : Int -> Int\nuse return =\n"
        + "    require return\n\n\nsame : Int -> Int\nsame return =\n    return\n"

    Assert.Empty(errorsOf [ moduleOf text ])
