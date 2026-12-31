/// `invariant` below a `type alias`: a rule for every place where a signature says that name.
module DotElm.Tests.RecordRuleTests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private accounts =
    """module Accounts exposing (..)
type alias Account =
    invariant account -> account.balance >= 0
    invariant { balance } -> balance <= 1000000
    { owner : String, balance : Int }
"""

type private Here = class end
let private programs = Together.Programs typeof<Here>

let private reportOf others text =
    if List.isEmpty others then
        programs.Run(accounts + text)
    else
        Proofs.run (source "Accounts" (accounts + text) :: others)

let private isProved name (report: Checks.Report) =
    let found = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith(name + "/"))
    Assert.True(not (List.isEmpty found), "no rule for " + name + "\n" + Checks.text report)
    found |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved)

[<Theory>]
[<InlineData("changed : String -> Account", "changed owner = { owner = owner, balance = 0 }", true)>]
[<InlineData("changed : String -> Account", "changed owner = { owner = owner, balance = -1 }", false)>]
[<InlineData("changed : String -> Account", "changed owner = Account owner 5", true)>]
[<InlineData("changed : String -> Account", "changed owner = Account owner 5000000", false)>]
[<InlineData("changed : Account", "changed = { owner = \"Ann\", balance = -1 }", false)>]
[<InlineData("changed : Account -> Account", "changed account = { account | owner = \"Ann\" }", true)>]
[<InlineData("changed : Account -> Account", "changed account = { account | balance = account.balance - 1 }", false)>]
[<InlineData("changed : Account -> Account",
             "changed account = if account.balance > 0 then { account | balance = account.balance - 1 } else account",
             true)>]
[<InlineData("changed : Account -> Maybe Account", "changed account = Just account", true)>]
[<InlineData("changed : Account -> Maybe Account", "changed account = Just { account | balance = -1 }", false)>]
[<InlineData("changed : Account -> Result Account Int", "changed account = Err { account | balance = -1 }", false)>]
[<InlineData("changed : Account -> ( Int, Account )", "changed account = ( 1, { account | balance = -1 } )", false)>]
[<InlineData("changed : Account -> { one : Account }", "changed account = { one = account }", true)>]
[<InlineData("changed : Account -> { one : Account }", "changed account = { one = Account \"\" (-1) }", false)>]
[<InlineData("changed : List Account -> List Account", "changed = List.map (\\one -> { one | owner = \"\" })", true)>]
[<InlineData("changed : List Account -> List Account", "changed = List.map (\\one -> { one | balance = -1 })", false)>]
let ``a rule holds where a signature says the name`` (signature: string) (body: string) isKept =
    let report = reportOf [] (signature + "\n" + body + "\n")
    Assert.True((isProved "changed" report = isKept), Checks.text report)

/// The same fields without the name have no rule.
[<Fact>]
let ``a plain record has no rule`` () =
    let report = reportOf [] "plain : { owner : String, balance : Int }\nplain = { owner = \"\", balance = -1 }\n"
    Assert.DoesNotContain(report.Answers, fun answer -> answer.Property.Name.StartsWith "plain/")

/// A caller has to give what the signature says.
[<Theory>]
[<InlineData("{ owner = \"Ann\", balance = 1 }", true)>]
[<InlineData("{ owner = \"Ann\", balance = -1 }", false)>]
let ``a call gives a right record`` (given: string) isKept =
    let report =
        reportOf [] $"named : Account -> String\nnamed account = account.owner\nasked : String\nasked = named {given}\n"
    Assert.True((isProved "asked" report = isKept), Checks.text report)

/// The rule goes with the name into another module, also through a name that has it inside.
[<Theory>]
[<InlineData("Account", "{ owner = \"Ann\", balance = 1 }", true)>]
[<InlineData("Account", "{ owner = \"Ann\", balance = -1 }", false)>]
[<InlineData("Bank", "{ accounts = [ { owner = \"Ann\", balance = 1 } ] }", true)>]
[<InlineData("Bank", "{ accounts = [ { owner = \"Ann\", balance = -1 } ] }", false)>]
[<InlineData("Page Account", "{ items = [ { owner = \"Ann\", balance = 1 } ] }", true)>]
[<InlineData("Page Account", "{ items = [ { owner = \"Ann\", balance = -1 } ] }", false)>]
let ``another module keeps the rule`` (name: string) (body: string) isKept =
    let other =
        source "Other" $"module Other exposing (..)\nimport Accounts exposing (..)\nmade : {name}\nmade = {body}\n"
    let report =
        reportOf
            [ other ]
            "type alias Bank = { accounts : List Account }\ntype alias Page item = { items : List item }\n"
    let found = report.Answers |> List.filter (fun answer -> answer.Property.Name.Contains "made/")
    Assert.NotEmpty found
    Assert.True(
        (found |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved)) = isKept,
        Checks.text report
    )

/// A custom type that has such a record inside keeps the rule too, also one that has itself inside.
[<Theory>]
[<InlineData("changed : Tree -> Tree", "changed tree = Node { owner = \"\", balance = 1 } [ tree ]", true)>]
[<InlineData("changed : Tree -> Tree", "changed tree = Node { owner = \"\", balance = -1 } [ tree ]", false)>]
[<InlineData("changed : Msg -> List Account",
             "changed msg = case msg of\n    Added account -> [ account ]\n    _ -> []",
             true)>]
[<InlineData("changed : Msg -> List Account",
             "changed msg = case msg of\n    Paid amount -> [ { owner = \"\", balance = amount } ]\n    _ -> []",
             false)>]
[<InlineData("changed : Account -> Msg", "changed account = Added account", true)>]
[<InlineData("changed : Account -> Msg", "changed account = Added { account | balance = -1 }", false)>]
let ``a custom type keeps the rules of what it holds`` (signature: string) (body: string) isKept =
    let report =
        reportOf
            []
            ("type Msg = Added Account | Paid Int\ntype Tree = Node Account (List Tree) | Leaf\n"
             + signature
             + "\n"
             + body
             + "\n")
    let broken = report.Answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Refuted)
    Assert.True((not broken = isKept), Checks.text report)

let private app =
    """type Msg = Added Account | Paid Int
type alias Model = { accounts : List Account, chosen : Maybe Account }
init : () -> ( Model, Cmd Msg )
init _ =
    ( { accounts = [], chosen = Nothing }, Cmd.none )
paid : Int -> Account -> Maybe Account
paid amount account =
    if amount > 0 && amount <= account.balance then Just { account | balance = account.balance - amount } else Nothing
subscriptions : Model -> Sub Msg
subscriptions _ = Sub.none
main : Program () Model Msg
main =
    Platform.worker { init = init, update = update, subscriptions = \model -> subscriptions model }
update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Added account -> ( { model | accounts = account :: model.accounts }, Cmd.none )
"""

/// What the program gives `update` was made by `init` or by `update`, and both are asked.
[<Theory>]
[<InlineData("{ model | chosen = model.chosen |> Maybe.andThen (paid amount) }", true)>]
[<InlineData("{ model | chosen = Just { owner = \"\", balance = amount } }", false)>]
let ``an app keeps the rules of its model`` (paid: string) isKept =
    let report = reportOf [] (app + "        Paid amount -> ( " + paid + ", Cmd.none )\n")
    let proved = report.Answers |> List.forall (fun answer -> answer.Verdict = Checks.Verdict.Proved)
    Assert.True((proved = isKept), Checks.text report)

[<Theory>]
[<InlineData("Sub Msg", "Sub.none", true)>]
[<InlineData("Cmd Msg", "Cmd.none", true)>]
[<InlineData("Cmd Msg", "Cmd.map Added (Task.perform identity (Task.succeed (Account \"\" 1)))", true)>]
[<InlineData("Cmd Msg", "Task.perform Added (Task.succeed (Account \"\" 1))", true)>]
[<InlineData("Cmd Msg", "Task.perform Added (Task.succeed (Account \"\" (-1)))", false)>]
[<InlineData("Cmd Msg", "Cmd.map (\\_ -> Added (Account \"\" (-1))) (Task.perform identity (Task.succeed ()))", false)>]
let ``commands and subscriptions keep the rules inside messages`` kind body keeps =
    let program =
        """
type Msg = Added Account | Idle

made : KIND
made =
    BODY
"""
    let text = accounts.Replace("type alias Account", "import Task\n\ntype alias Account")
    let report = programs.Run(text + program.Replace("KIND", kind).Replace("BODY", body))
    if keeps then
        Assert.True(isProved "made" report, Checks.text report)
    else
        Assert.Contains(
            report.Answers,
            fun answer ->
                answer.Property.Name.StartsWith("made/")
                && answer.Verdict = Checks.Verdict.Refused
                && answer.Diagnostic.Code = "Q002"
        )

[<Theory>]
[<InlineData("start", "step", true)>]
[<InlineData("\\_ -> ( { balance = 1 }, Cmd.none )", "\\_ model -> ( model, Cmd.none )", true)>]
[<InlineData("\\_ -> ( { balance = -1 }, Cmd.none )", "step", false)>]
[<InlineData("start", "\\_ model -> ( { model | balance = -1 }, Cmd.none )", false)>]
[<InlineData("badStart", "step", false)>]
[<InlineData("start", "badStep", false)>]
let ``a program keeps the invariant of the model itself`` start step keeps =
    let program =
        """
type alias Model =
    invariant { balance } -> balance >= 0
    { balance : Int }

type Msg = Added Account

start : () -> ( Model, Cmd Msg )
start _ =
    ( { balance = 1 }, Cmd.none )

step : Msg -> Model -> ( Model, Cmd Msg )
step _ model =
    ( model, Cmd.none )

BAD_CALLBACK
main : Program () Model Msg
main =
    Platform.worker { init = START, update = STEP, subscriptions = \_ -> Sub.none }
"""
    let badCallback =
        match start, step with
        | "badStart", _ ->
            """badStart : () -> ( Model, Cmd Msg )
badStart _ =
    ( { balance = -1 }, Cmd.none )
"""
        | _, "badStep" ->
            """badStep : Msg -> Model -> ( Model, Cmd Msg )
badStep _ _ =
    ( { balance = -1 }, Cmd.none )
"""
        | _ -> ""
    let report =
        reportOf [] (program.Replace("BAD_CALLBACK", badCallback).Replace("START", start).Replace("STEP", step))
    if keeps then
        Assert.True(isProved "main" report, Checks.text report)
        Assert.All(report.Answers, fun answer -> Assert.Equal(Checks.Verdict.Proved, answer.Verdict))
    else
        let main = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith("main/"))
        Assert.True(not (List.isEmpty main), Checks.text report)
        Assert.All(main, fun answer -> Assert.Equal(Checks.Verdict.Refused, answer.Verdict))
        Assert.Contains(main, fun answer -> answer.Diagnostic.Code = "Q002")

[<Fact>]
let ``a proved model result does not make intermediate models right`` () =
    let program =
        """
type alias Model =
    invariant { balance } -> balance >= 0
    { balance : Int }

type Msg = Added Account

emit : (model -> msg) -> model -> model -> ( model, Cmd msg )
emit toMessage first intermediate =
    ( first, Task.perform toMessage (Task.succeed intermediate) )

start : () -> ( Model, Cmd Msg )
start _ =
    emit (\model -> Added (Account "" (min 1000000 model.balance))) { balance = 1 } { balance = -1 }

main : Program () Model Msg
main =
    Platform.worker
        { init = start
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
"""
    let text = accounts.Replace("type alias Account", "import Task\n\ntype alias Account")
    let report = programs.Run(text + program)
    Assert.Contains(
        report.Answers,
        fun answer -> answer.Property.Name = "start/ensures1" && answer.Verdict = Checks.Verdict.Proved
    )
    let main = report.Answers |> List.filter (fun answer -> answer.Property.Name.StartsWith("main/"))
    Assert.True(
        not (List.isEmpty main)
        && List.forall (fun (answer: Checks.Answer) -> answer.Verdict = Checks.Verdict.Refused) main,
        Checks.text report
    )

/// Nothing is known of what a text has in it, but it is one text or another, and the same each time.
[<Theory>]
[<InlineData("changed : Person -> Person", "changed person = { person | age = 3 }", true)>]
[<InlineData("changed : Person -> Person", "changed person = { person | name = \"\" }", false)>]
[<InlineData("changed : String -> Person -> Person",
             "changed name person = if name == \"\" then person else { person | name = name }",
             true)>]
[<InlineData("changed : String -> Person -> Person",
             "changed name person = if name == \"Ann\" then person else { person | name = name }",
             false)>]
[<InlineData("changed : String -> Maybe Person",
             "changed name = if String.isEmpty name then Nothing else Just { name = name, age = 0 }",
             true)>]
[<InlineData("changed : String -> Maybe Person",
             "changed name = if name == \"quite unusual\" then Just { name = \"\", age = 0 } else Nothing",
             false)>]
[<InlineData("changed : List Person -> List Person", "changed = List.filter (\\one -> one.name /= \"Ann\")", true)>]
[<InlineData("changed : String -> List Person -> List Person",
             "changed name = List.map (\\one -> if one.name == name then { one | age = one.age // 2 } else one)",
             true)>]
[<InlineData("changed : Person -> Person -> Person",
             "changed one other = if one.name == other.name then one else { other | name = \"\" }",
             false)>]
[<InlineData("changed : Person -> Person -> Bool -> Person",
             "changed one two _ = if one.name == two.name && two.name /= one.name then { one | name = \"\" } else two",
             true)>]
[<InlineData("changed : Person -> Person -> Person",
             "changed one other = if one.name /= other.name && one == other then { one | name = \"\" } else one",
             true)>]
let ``a rule about a text`` (signature: string) (body: string) isKept =
    let report =
        reportOf
            []
            ("type alias Person =\n    invariant person -> person.name /= \"\"\n    { name : String, age : Int }\n"
             + signature
             + "\n"
             + body
             + "\n")
    Assert.True((isProved "changed" report = isKept), Checks.text report)

/// A rule about one value: a number, a text, a list or a pair that has a name of its own.
[<Theory>]
[<InlineData("changed : Quantity -> Quantity -> Quantity", "changed many onShelf = min many onShelf", true)>]
[<InlineData("changed : Quantity -> Quantity -> Quantity", "changed one other = one + other", false)>]
[<InlineData("changed : Quantity -> Quantity -> Quantity", "changed one other = min 1000000 (one + other)", true)>]
[<InlineData("changed : Quantity -> Quantity -> Quantity", "changed many onShelf = onShelf - many", false)>]
[<InlineData("changed : Quantity -> Quantity", "changed quantity = quantity // 2", true)>]
[<InlineData("changed : List Quantity -> List Quantity", "changed = List.map (\\one -> one // 2)", true)>]
[<InlineData("changed : List Quantity -> List Quantity", "changed = List.map (\\one -> one - 1)", false)>]
[<InlineData("changed : Int -> Maybe Quantity",
             "changed given = if given >= 0 && given <= 1000000 then Just given else Nothing",
             true)>]
[<InlineData("changed : Int -> Maybe Quantity", "changed given = if given >= 0 then Just given else Nothing", false)>]
[<InlineData("changed : Line -> Line", "changed line = { line | many = 0 }", true)>]
[<InlineData("changed : Line -> Line", "changed line = { line | many = -1 }", false)>]
[<InlineData("changed : Stock -> Stock", "changed stock = stock // 2", true)>]
[<InlineData("changed : Stock -> Stock", "changed stock = stock - 1", false)>]
[<InlineData("changed : Range -> Range", "changed ( from, to ) = ( from, max from to )", true)>]
[<InlineData("changed : Range -> Range", "changed ( from, to ) = ( to, from )", false)>]
[<InlineData("changed : Name -> Name", "changed name = if name == \"Ann\" then \"Bob\" else name", true)>]
[<InlineData("changed : String -> Name", "changed name = name", false)>]
let ``a rule about one value`` (signature: string) (body: string) isKept =
    let report =
        reportOf
            []
            ("type alias Quantity =\n    invariant quantity -> quantity >= 0\n"
             + "    invariant quantity -> quantity <= 1000000\n    Int\n"
             + "type alias Stock = Quantity\ntype alias Line = { product : String, many : Quantity }\n"
             + "type alias Range =\n    invariant ( from, to ) -> from <= to\n    ( Int, Int )\n"
             + "type alias Name =\n    invariant name -> name /= \"\"\n    String\n"
             + signature
             + "\n"
             + body
             + "\n")
    Assert.True((isProved "changed" report = isKept), Checks.text report)

/// What a name stands for stays the same type, so a price goes where a quantity is asked, as long as its number fits.
[<Theory>]
[<InlineData(1000, true)>]
[<InlineData(5000000, false)>]
let ``a value with another name has to fit`` (highest: int) isKept =
    let report =
        reportOf
            []
            ("type alias Quantity =\n    invariant quantity -> quantity >= 0 && quantity <= 1000000\n    Int\n"
             + $"type alias Price =\n    invariant price -> price >= 0 && price <= {highest}\n    Int\n"
             + "half : Quantity -> Quantity\nhalf quantity = quantity // 2\n"
             + "changed : Price -> Quantity\nchanged price = half price\n")
    Assert.True((isProved "changed" report = isKept), Checks.text report)

/// A function has nothing that a rule could look at, whatever its name goes through.
[<Theory>]
[<InlineData("type alias Change =\n    invariant change -> change 1 > 0\n    Int -> Int", "R018")>]
[<InlineData("type alias Own = Int -> Int\n" + "type alias Change =\n    invariant change -> change 1 > 0\n    Own",
             "R018")>]
[<InlineData("type alias Kept item =\n    invariant kept -> List.isEmpty kept\n    List item", "P001")>]
let ``no rule for a function or a type with variables`` (kind: string) code =
    match errorsOf [ moduleOf $"module Main exposing (..)\n\n{kind}\n" ] with
    | error :: _ -> Assert.Equal(code, error.Code)
    | [] -> failwith "It was accepted."

/// The rule belongs inside the type. What it stands under is read as usual.
[<Theory>]
[<InlineData("type alias Money =\n    { owner : String, balance : Int }", "money -> money.balance >= 0", 5)>]
[<InlineData("type alias Money = { balance : Int }", "money -> money.balance >= 0", 4)>]
[<InlineData("type Money\n    = Money Int", "(Money balance) -> balance >= 0", 5)>]
[<InlineData("type Money\n    = Nothing_\n    | Money (List Int)", "money -> True", 6)>]
let ``a rule below its type is told where it goes`` (kind: string) (rule: string) line =
    for indentation in [ ""; "    " ] do
        let text =
            $"module Main exposing (total)\n\n{kind}\n{indentation}invariant {rule}\n\n"
            + $"total : Money -> Int\ntotal _ =\n    1\n"
        match errorsOf [ moduleOf text ] with
        | [ error ] ->
            Assert.Equal("P001", error.Code)
            Assert.Equal("invariant inside its type", error.Expected)
            Assert.Contains("right below the = of the type", error.Hint)
            Assert.Equal((line, 1 + indentation.Length), (error.Range.Start.Line, error.Range.Start.Column))
        | errors -> failwith $"One error was expected: {errors.Length}"

/// Below the `=`, as everywhere else.
[<Fact>]
let ``a rule above the = of its type is told where it goes`` () =
    let text =
        "module Main exposing (Percent)\n\ntype Percent\n    invariant (Percent n) -> n <= 100\n    = Percent Int\n"
    match errorsOf [ moduleOf text ] with
    | [ error ] ->
        Assert.Equal(("P001", "invariant inside its type"), (error.Code, error.Expected))
        Assert.Equal(4, error.Range.Start.Line)
    | errors -> failwith $"One error was expected: {errors.Length}"

[<Fact>]
let ``the first case below a rule needs its bar`` () =
    let text =
        "module Main exposing (Percent)\n\ntype Percent =\n    invariant (Percent n) -> n <= 100\n    Percent Int\n"
    match errorsOf [ moduleOf text ] with
    | error :: _ -> Assert.Equal(("P001", "| before the first case"), (error.Code, error.Expected))
    | [] -> failwith "An error was expected."

/// It may have had a case `Closed`, but no function, so only the case is left out.
[<Fact>]
let ``a type that can't be read hides only its own names`` () =
    let text =
        "module Main exposing (..)\n\ntype State =\n    invariant (Open n) -> n > == 1\n    | Open Int\n\n"
        + "one = missing\n\ntwo = Closed\n\nthree : State\nthree = Open 1\n"
    let found = [ for error in errorsOf [ moduleOf text ] -> error.Code, error.Range.Start.Line ]
    Assert.Equal<(string * int) list>([ "P001", 4; "R001", 7 ], found)

/// Where the type has a variable of that name, it is only a name.
[<Fact>]
let ``invariant can still be a type variable`` () =
    let text =
        """module Main exposing (..)

type alias Change invariant =
    List
        invariant -> Int

type Kept invariant
    = Kept
        invariant
"""
    Assert.Empty(errorsOf [ moduleOf text ])
