/// Rules that hold everywhere in a tree, for functions that go through one themselves.
module DotElm.Tests.TreeProofTests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private start =
    """module Trees exposing (..)
type alias Money =
    invariant money -> money.balance >= 0 && money.balance <= 1000000
    { owner : String, balance : Int }
type Tree
    = Leaf
    | Node Tree Money Tree
type Branch
    = Closed
    | Open { left : Branch, money : Money, right : Branch }
"""

type private Here = class end
let private programs = Together.Programs typeof<Here>

/// Whether everything that the function named `changed` promises, and all that it calls requires, is proved.
let private isProved text =
    let report = programs.Run(start + text)
    let found = report.Answers |> List.filter _.Property.Name.StartsWith("changed/")
    Assert.NotEmpty found
    found |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved), Checks.text report

/// The false ones are only wrong for one owner that no example has, so that the proof itself has to notice.
[<Theory>]
[<InlineData("changed left ++ (money :: changed right)", true)>]
[<InlineData("changed left |> List.filter (\\one -> one.balance > 3)", true)>]
[<InlineData("let smaller = left in { money | owner = \"Ann\" } :: changed smaller", true)>]
[<InlineData("case left of\n                Leaf -> []\n                Node deeper inner _ -> inner :: changed deeper",
             true)>]
[<InlineData("changed left ++ [ { money | balance = if money.owner == \"quite unusual\" then -1 else 1 } ]", false)>]
[<InlineData("if money.owner == \"quite unusual\" then changed tree else changed left", false)>]
[<InlineData("if money.owner == \"quite unusual\" then changed (Node left money Leaf) else []", false)>]
[<InlineData("let same = tree in if money.owner == \"quite unusual\" then changed same else []", false)>]
[<InlineData("case tree of\n                same -> if money.owner == \"quite unusual\" then changed same else []",
             false)>]
let ``a list made from a tree`` (body: string) isKept =
    let found, shown =
        isProved
            $"""changed : Tree -> List Money
changed tree =
    case tree of
        Leaf ->
            []

        Node left money right ->
            {body}
"""
    Assert.True((found = isKept), shown)

[<Theory>]
[<InlineData("Node (changed right) { money | owner = \"Ann\" } (changed left)", true)>]
[<InlineData("if money.balance > 5 then changed left else Node Leaf money right", true)>]
[<InlineData("Node left { money | balance = if money.owner == \"quite unusual\" then -1 else 1 } right", false)>]
let ``a tree made from a tree`` (body: string) isKept =
    let found, shown =
        isProved
            $"""changed : Tree -> Tree
changed tree =
    case tree of
        Leaf ->
            Leaf

        Node left money right ->
            {body}
"""
    Assert.True((found = isKept), shown)

/// A part can be behind the name of a field, in a pattern or not.
[<Theory>]
[<InlineData("Open { left, money, right } ->\n            changed left ++ (money :: changed right)", true)>]
[<InlineData("Open node ->\n            changed node.left ++ (node.money :: changed node.right)", true)>]
[<InlineData("Open node ->\n            changed (if node.money.owner == \"quite unusual\" then branch else node.left)",
             false)>]
let ``a tree with records`` (branch: string) isKept =
    let found, shown =
        isProved
            $"""changed : Branch -> List Money
changed branch =
    case branch of
        Closed ->
            []

        {branch}
"""
    Assert.True((found = isKept), shown)

/// Each call makes another argument smaller, and the two together never end. So neither may be trusted.
[<Fact>]
let ``the same tree has to get smaller in every call`` () =
    let found, shown =
        isProved
            """changed : Tree -> Tree -> List Money
changed one other =
    case ( one, other ) of
        ( Node left money _, Node right _ _ ) ->
            if money.owner == "quite unusual" then
                changed left (Node other money other)

            else if money.balance > 1000 then
                changed (Node one money one) right

            else
                []

        _ ->
            []
"""
    Assert.False(found, shown)
