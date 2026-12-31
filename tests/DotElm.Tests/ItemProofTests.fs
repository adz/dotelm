/// Rules about whole lists, proved by looking at one item.
module DotElm.Tests.ItemProofTests

open DotElm.Cli
open DotElm.Tests
open Xunit

let private start =
    """module Accounts exposing (..)
type alias Account = { owner : String, balance : Int }
type alias Bank = { name : String, accounts : List Account }
right : Account -> Bool
right account =
    account.balance >= 0 && account.balance <= 1000000
rename : String -> Account -> Account
rename owner account =
    requires right account
    ensures right result
    { account | owner = owner }
paid : Int -> Account -> Account
paid amount account =
    { account | balance = account.balance - amount }
holding : Int -> Account
holding balance =
    { owner = "Bo", balance = balance }
burst : Int -> Int
burst number =
    number - 9223372036854775807 - 9
type alias Sums = { sums : List Int }
sumsOf : Account -> Sums
sumsOf account =
    { sums = List.map burst [ account.balance ] }
longer : Account -> List Account -> ( Int, Bank )
longer extra accounts =
    if List.length accounts > 50 then
        ( 1, { name = "", accounts = extra :: accounts } )
    else
        ( 0, { name = "", accounts = accounts } )
firstIsRight : List Account -> Bool
firstIsRight accounts =
    accounts |> List.head |> Maybe.map right |> Maybe.withDefault False
"""

let private onLists = "List Account -> List Account"

type private Here = class end
let private programs = Together.Programs typeof<Here>

let private verdictsOf name text =
    let report = programs.Run(start + text)
    let found =
        report.Answers
        |> List.filter (fun answer ->
            answer.Property.Name.StartsWith(name + "/") && not (answer.Property.Name.Contains "$"))
    Assert.NotEmpty found
    found |> List.map (fun answer -> answer.Property.Name, answer.Verdict), Checks.text report

let private function_ kind requires ensures body =
    $"changed : {kind}\nchanged accounts =\n    requires {requires}\n    ensures {ensures}\n    {body}\n"

[<Theory>]
[<InlineData "accounts">]
[<InlineData "List.map (rename \"Ann\") accounts">]
[<InlineData "accounts |> List.map (\\account -> rename account.owner account)">]
[<InlineData "accounts |> List.map (\\account -> { account | balance = account.balance // 2 })">]
[<InlineData "accounts |> List.filter (\\account -> account.balance > 10)">]
[<InlineData "accounts |> List.filter (\\account -> account.balance > 10) |> List.map (\\account -> paid 10 account)">]
[<InlineData "accounts ++ List.reverse accounts">]
[<InlineData "holding 0 :: List.take 3 accounts">]
[<InlineData "accounts |> List.concatMap (\\account -> [ account, holding 0 ])">]
[<InlineData "accounts |> List.sortBy .balance">]
[<InlineData "accounts |> List.map (\\account -> if account.owner == \"Ann\" then holding 0 else account)">]
[<InlineData "accounts |> List.filterMap (\\account -> if account.balance > 3 then Just (holding 3) else Nothing)">]
[<InlineData "if List.isEmpty accounts then [ holding 1 ] else accounts">]
[<InlineData "if List.length accounts > 50 then List.reverse accounts else []">]
let ``every item of the new list keeps the rule`` (body: string) =
    let verdicts, shown =
        function_ onLists "List.all right accounts" "List.all right result" body |> verdictsOf "changed"
    for _, verdict in verdicts do
        Assert.True((verdict = Checks.Verdict.Proved), shown)

[<Theory>]
[<InlineData "accounts |> List.map (\\account -> paid 1 account)">]
[<InlineData "holding (-1) :: accounts">]
[<InlineData "accounts ++ [ holding (-1) ]">]
[<InlineData "accounts |> List.filter (\\account -> account.balance > 10) |> List.map (\\account -> paid 12 account)">]
[<InlineData "accounts |> List.concatMap (\\account -> [ account, holding (-1) ])">]
[<InlineData "accounts |> List.map (\\account -> rename \"\" (paid 1 account))">]
[<InlineData "accounts |> List.filterMap (\\account -> if account.balance > 3 then Just (holding (-3)) else Nothing)">]
[<InlineData "accounts |> List.map (\\account -> if account.owner == \"Ann\" then holding (-1) else account)">]
let ``one wrong item is never proved`` (body: string) =
    let verdicts, shown =
        function_ onLists "List.all right accounts" "List.all right result" body |> verdictsOf "changed"
    Assert.False(verdicts |> List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved), shown)

/// Each says what is only true when something is left out: a list with no items, or a fault that nothing looks at.
[<Theory>]
[<InlineData("not (List.all right accounts)", "False", "accounts")>]
[<InlineData("List.all (\\_ -> False) accounts", "List.all right result && not (List.isEmpty accounts)", "accounts")>]
[<InlineData("List.all right accounts",
             "List.all right result",
             "accounts |> List.concatMap (\\account -> if burst account.balance > 0 then [] else [])")>]
[<InlineData("List.all right accounts",
             "List.all (\\_ -> True) (List.map (\\account -> burst account.balance) accounts)",
             "accounts")>]
[<InlineData("List.all right accounts",
             "List.all right result",
             "if List.length accounts + 9223372036854775807 > 0 then [] else []")>]
[<InlineData("List.all right accounts",
             "List.all right result",
             "accounts |> List.concatMap (\\one -> List.map burst [ one.balance ]) |> List.concatMap (\\_ -> [])")>]
[<InlineData("List.all right accounts",
             "List.all right result",
             "accounts |> List.map sumsOf |> List.map (\\_ -> holding 1)")>]
[<InlineData("List.any right accounts", "List.all right result", "accounts")>]
let ``nothing is proved that only holds for some lists`` (requires: string) (ensures: string) (body: string) =
    let verdicts, shown = function_ onLists requires ensures body |> verdictsOf "changed"
    Assert.False(
        verdicts |> List.exists (fun (name, verdict) -> name = "changed/ensures1" && verdict = Checks.Verdict.Proved),
        shown
    )

[<Theory>]
[<InlineData("accounts |> List.head", true)>]
[<InlineData("accounts |> List.filter (\\account -> account.owner == \"Ann\") |> List.head", true)>]
[<InlineData("accounts |> List.map (\\account -> paid 1 account) |> List.head", false)>]
[<InlineData("accounts |> List.head |> Maybe.map (rename \"Ann\")", true)>]
[<InlineData("List.head accounts |> Maybe.andThen (\\one -> if one.balance > 5 then Just (paid 5 one) else Nothing)",
             true)>]
[<InlineData("List.head accounts |> Maybe.andThen (\\one -> if one.balance > 5 then Just (paid 7 one) else Nothing)",
             false)>]
let ``what is found in a list keeps the rule`` (body: string) isKept =
    let verdicts, shown =
        function_
            "List Account -> Maybe Account"
            "List.all right accounts"
            "result |> Maybe.map right |> Maybe.withDefault True"
            body
        |> verdictsOf "changed"
    Assert.True((verdicts |> List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved)) = isKept, shown)

/// No example has a list this long, so only the proof itself can keep these from being called proved.
[<Theory>]
[<InlineData("List.all right result", "if List.length accounts > 50 then accounts else []", true)>]
[<InlineData("List.all right result", "if List.length accounts > 50 then holding (-1) :: accounts else []", false)>]
[<InlineData("List.all right result", "if List.length accounts > 50 then List.map (paid 1) accounts else []", false)>]
[<InlineData("List.all right (List.drop 50 others)", "accounts", false)>]
[<InlineData("List.all right accounts",
             "accounts |> List.drop 50 |> List.map sumsOf |> List.map (\\_ -> holding 1)",
             false)>]
[<InlineData("List.all right accounts",
             "accounts |> List.drop 50 |> List.concatMap (\\one -> if burst one.balance > 0 then [] else [])",
             false)>]
[<InlineData("List.length accounts < 50 || firstIsRight (List.drop 9999 result)", "accounts", false)>]
[<InlineData("List.length accounts < 50 || List.any right result", "accounts", false)>]
[<InlineData("List.all right (Tuple.second (longer (holding 1) result)).accounts", "accounts", true)>]
[<InlineData("List.all right (Tuple.second (longer (holding (-1)) result)).accounts", "accounts", false)>]
let ``what only a long list breaks is never proved`` (ensures: string) (body: string) isKept =
    let verdicts, shown =
        "changed : List Account -> List Account -> List Account\nchanged others accounts =\n"
        + $"    requires List.all right accounts\n    ensures {ensures}\n    {body}\n"
        |> verdictsOf "changed"
    Assert.True(List.contains ("changed/ensures1", Checks.Verdict.Proved) verdicts = isKept, shown)
    if not isKept then Assert.True((shown.Contains "tested, not proved" || not (shown.Contains "Q002")), shown)

[<Fact>]
let ``a list in a record is known by its place`` () =
    let verdicts, shown =
        function_
            "Bank -> Bank"
            "List.all right accounts.accounts"
            "List.all right result.accounts"
            "{ accounts | accounts = accounts.accounts |> List.map (rename accounts.name), name = \"\" }"
        |> verdictsOf "changed"
    Assert.True(verdicts |> List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved), shown)

/// What one list is known to keep says nothing of another one.
[<Fact>]
let ``another list has to keep the rule itself`` () =
    let verdicts, shown =
        """changed : List Account -> List Account -> List Account
changed first second =
    requires List.all right first
    ensures List.all right result
    first ++ second
"""
        |> verdictsOf "changed"
    Assert.Contains(("changed/ensures1", Checks.Verdict.Refuted), verdicts)
    Assert.NotEmpty shown

/// A function that calls itself on the rest of a list. `count` and `extra` can be anything.
let private walk (atEnd: string) (onItem: string) =
    $"""changed : Int -> Account -> List Account -> List Account
changed count extra accounts =
    requires List.all right accounts && right extra
    ensures List.all right result
    case accounts of
        [] -> {atEnd}
        first :: rest -> {onItem}
"""

let private isWalkProved text =
    let verdicts, shown = verdictsOf "changed" text
    List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved) verdicts, shown

[<Theory>]
[<InlineData("[]", "rename \"Ann\" first :: changed count extra rest")>]
[<InlineData("[ extra ]", "if first.owner == extra.owner then rest else changed (count // 2) first rest")>]
[<InlineData("[]", "let others = changed count extra rest in if count > 3 then first :: others else others")>]
[<InlineData("[]", "changed count (holding 3) rest ++ [ first, extra ]")>]
let ``a function that goes through a list itself keeps the rule`` (atEnd: string) (onItem: string) =
    let isProved, shown = isWalkProved (walk atEnd onItem)
    Assert.True(isProved, shown)

[<Theory>]
[<InlineData("[]", "(if List.length rest > 50 then paid 2000000 first else first) :: changed count extra rest")>]
[<InlineData("if count > 60 then [ holding -1 ] else []", "first :: changed (count + 1) extra rest")>]
// What is asked of the shorter list doesn't hold.
[<InlineData("[]", "if List.length rest > 50 then changed count (holding -1) rest else accounts")>]
[<InlineData("[]", "if List.length rest > 50 then changed count extra (holding -1 :: rest) else accounts")>]
// These never end.
[<InlineData("[]", "if List.length rest > 50 then changed count extra accounts else accounts")>]
[<InlineData("[]", "if List.length rest > 50 then changed count extra (first :: rest) else accounts")>]
let ``a function that goes through a list itself and breaks the rule`` (atEnd: string) (onItem: string) =
    let isProved, shown = isWalkProved (walk atEnd onItem)
    Assert.False(isProved, shown)

/// Two items at once in one pattern, and then a name for the whole list.
[<Theory>]
[<InlineData("others", true)>]
[<InlineData("if List.length others > 50 then changed others else others", false)>]
let ``a function that takes two items at a time`` (otherwise: string) isKept =
    let isProved, shown =
        isWalkProved
            $"""changed : List Account -> List Account
changed accounts =
    requires List.all right accounts
    ensures List.all right result
    case accounts of
        first :: second :: rest -> second :: first :: changed rest
        others -> {otherwise}
"""
    Assert.True((isProved = isKept), shown)

/// Each call makes one of the lists shorter and the other one longer, so this never ends.
[<Fact>]
let ``the same list has to get shorter in every call`` () =
    let isProved, shown =
        isWalkProved
            """changed : List Account -> List Account -> List Account
changed some others =
    requires List.all right some && List.all right others
    ensures List.all right result
    case ( some, others ) of
        ( first :: rest, _ ) -> if List.length some > 50 then changed rest (first :: others) else some
        ( [], first :: rest ) -> if List.length others > 50 then changed (first :: some) rest else others
        ( [], [] ) -> []
"""
    Assert.False(isProved, shown)

[<Theory>]
[<InlineData("if right first then Just first else found rest", true)>]
[<InlineData("if List.length rest > 50 then Just first else found rest", false)>]
let ``a function that looks for an item`` (body: string) isKept =
    let verdicts, shown =
        $"""found : List Account -> Maybe Account
found accounts =
    ensures result |> Maybe.map right |> Maybe.withDefault True
    case accounts of
        [] -> Nothing
        first :: rest -> {body}
"""
        |> verdictsOf "found"
    Assert.True((List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved) verdicts = isKept), shown)

/// In the last branch `count` is 0. A call with less than that would promise something that can't be, and from that
/// anything follows. So what the call in the first branch promises may not be used in the last one.
[<Theory>]
[<InlineData("[ holding 1 ]", true)>]
[<InlineData("(if List.length rest > 50 then [ holding -1 ] else [])", false)>]
let ``a promise is used only where its call is made`` (otherwise: string) isKept =
    let isProved, shown =
        isWalkProved
            $"""changed : Int -> List Account -> List Account
changed count accounts =
    requires count >= 0 && List.all right accounts
    ensures count >= 0 && List.all right result
    case accounts of
        [] -> []
        first :: rest -> if count > 0 then first :: changed (count - 1) rest else {otherwise}
"""
    Assert.True((isProved = isKept), shown)

/// The start of a fold keeps the promise, and each step does when what it goes on from did.
[<Theory>]
[<InlineData("List.foldl (\\one best -> if one.balance > best.balance then one else best) extra accounts", true)>]
[<InlineData("List.foldr (\\one best -> if one.balance > best.balance then one else best) extra accounts", true)>]
[<InlineData("accounts |> List.foldl (\\one last -> { one | owner = last.owner }) (holding 0)", true)>]
[<InlineData("if count > 3 then extra else List.foldl (\\one _ -> one) extra accounts", true)>]
[<InlineData("let best = List.foldl (\\one _ -> one) extra accounts in { best | owner = \"\" }", true)>]
[<InlineData("let best = List.foldl (\\one _ -> one) extra accounts in paid 1 best", false)>]
[<InlineData("List.foldl (\\one _ -> one) (if List.length accounts > 50 then holding -1 else extra) accounts", false)>]
[<InlineData("List.foldl (\\one last -> if one.owner == \"quite unusual\" then paid 1 last else one) extra accounts",
             false)>]
[<InlineData("List.foldl (\\one _ -> one) extra (if List.length accounts > 50 then [ holding -1 ] else [])", false)>]
// The balance is right in the end, but the sum on the way there may be too large for an Int.
[<InlineData("List.foldl (\\one _ -> if one.balance + count > 0 then one else one) extra accounts", false)>]
let ``what a fold makes keeps the rule`` (body: string) isKept =
    let isProved, shown =
        isWalkProved
            $"""changed : Int -> Account -> List Account -> Account
changed count extra accounts =
    requires List.all right accounts && right extra
    ensures right result
    {body}
"""
    Assert.True((isProved = isKept), shown)

/// For one owner nothing keeps this promise, and no example has that owner. So a proof that takes the promise for
/// granted anywhere proves it.
[<Theory>]
[<InlineData "List.foldl (\\one _ -> one) extra accounts">]
[<InlineData "if count > 3 then List.foldl (\\one _ -> one) extra accounts else extra">]
let ``a promise that nothing can keep doesn't show itself`` (body: string) =
    let isProved, shown =
        isWalkProved
            $"""changed : Int -> Account -> List Account -> Account
changed count extra accounts =
    requires List.all right accounts && right extra
    ensures extra.owner /= "quite unusual" || (result.balance > 5 && result.balance < 5)
    {body}
"""
    Assert.False(isProved, shown)

[<Theory>]
[<InlineData("List.foldl (\\one done -> rename \"Ann\" one :: done) [] accounts", true)>]
[<InlineData("List.foldr (\\one done -> if one.balance > 9 then paid 9 one :: done else done) [] accounts", true)>]
[<InlineData("List.foldr (\\one done -> if List.length done > 50 then [ paid 9 one ] else done) [] accounts", false)>]
let ``a list that a fold makes keeps the rule`` (body: string) isKept =
    let verdicts, shown =
        function_ onLists "List.all right accounts" "List.all right result" body |> verdictsOf "changed"
    Assert.True((List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved) verdicts = isKept), shown)

/// Names for the first items and the rest of a list that was made just before.
[<Theory>]
[<InlineData("List.map (rename \"Ann\") accounts", "[ first ]", "rest", true)>]
[<InlineData("List.filter (\\one -> one.balance > 10) accounts", "[ paid 11 first ]", "rest", true)>]
[<InlineData("List.filter (\\one -> one.balance > 10) accounts", "paid 11 first :: rest", "List.drop 1 rest", true)>]
[<InlineData("List.filter (\\one -> one.balance > 10) accounts", "[ paid 12 first ]", "rest", false)>]
[<InlineData("List.map (\\one -> { one | balance = one.balance - 1 }) accounts", "[]", "rest", false)>]
[<InlineData("if List.length accounts > 50 then holding -1 :: accounts else []", "[ first ]", "[]", false)>]
[<InlineData("if List.length accounts > 50 then holding 1 :: holding -1 :: accounts else []", "[]", "rest", false)>]
let ``the first item of a list that was made`` (made: string) (before: string) (after: string) isKept =
    let verdicts, shown =
        function_
            onLists
            "List.all right accounts"
            "List.all right result"
            $"case {made} of\n        first :: rest -> {before} ++ {after}\n        others -> others"
        |> verdictsOf "changed"
    Assert.True((List.forall (fun (_, verdict) -> verdict = Checks.Verdict.Proved) verdicts = isKept), shown)
