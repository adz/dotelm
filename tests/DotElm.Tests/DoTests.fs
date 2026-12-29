/// `do`: steps under each other, put together by the `andThen` of their type.
module DotElm.Tests.DoTests

open DotElm.Tests.Libraries
open Xunit

let private lines = String.concat "\n"

let private source body =
    moduleOf $"module Main exposing (..)\n\nimport Json.Decode\nimport Task exposing (Task)\n\n\n{body}\n"

/// Each error by its code, what it expected, what it found and its advice.
let private said body =
    errorsOf [ source body ] |> List.map (fun error -> error.Code, error.Expected, error.Found, error.Hint)

let private shown body names =
    let program = Generated.running [ source body ]
    names |> List.map (fun name -> program.Show("Main", name))

[<Fact>]
let ``steps give what andThen written out gives`` () =
    let body =
        lines [
            "sum : Maybe Int -> Maybe Int -> Maybe Int"
            "sum left right = do"
            "    a <- left"
            "    b <- right"
            "    Just (a + b)"
            ""
            "sums = [ sum (Just 1) (Just 2), sum Nothing (Just 2), sum (Just 1) Nothing ]"
            ""
            "wholeNumber : String -> Result String Int"
            "wholeNumber text = do"
            "    ( number, _ ) <- text |> String.toInt |> Maybe.map (\\n -> ( n, () )) |> Result.fromMaybe text"
            "    let"
            "        half ="
            "            number // 2"
            "        rest = number - 2 * half"
            "    if rest == 0 then"
            "        Ok ()"
            "    else"
            "        Err \"odd\""
            "    case half of"
            "        0 ->"
            "            Err \"nothing\""
            ""
            "        _ -> do"
            "            more <- Ok 1"
            "            Ok"
            "                (half"
            "                    + more"
            "                )"
            ""
            "numbers = List.map wholeNumber [ \"8\", \"7\", \"0\", \"x\" ]"
            ""
            "pair = do"
            "    number <- Json.Decode.field \"n\" Json.Decode.int"
            "    name <- Json.Decode.field \"t\" Json.Decode.string"
            "    Json.Decode.succeed ( number, name )"
            ""
            "read = Json.Decode.decodeString pair \"{ \\\"n\\\": 3, \\\"t\\\": \\\"a\\\" }\" |> Result.toMaybe"
        ]
    let expected = [ "[Just 3,Nothing,Nothing]"; "[Ok 5,Err \"odd\",Err \"nothing\",Err \"x\"]"; "Just (3,\"a\")" ]
    Assert.Equal<string list>(expected, shown body [ "sums"; "numbers"; "read" ])

/// They could be patterns, if the next line went on with them.
[<Fact>]
let ``a step with a value for a function of a module is a step of its own`` () =
    let body =
        lines [
            "called = do"
            "    Maybe.withDefault Nothing (Just (Just ()))"
            "    first <- Just 1"
            "    Maybe.Just ()"
            "    second <- Just 2"
            "    Just ()"
            "    ( third, _ ) <- Just ( 3, 4 )"
            "    Just [ first, second, third ]"
        ]
    Assert.Equal<string list>([ "Just [1,2,3]" ], shown body [ "called" ])

[<Fact>]
let ``a type of the module itself can have steps`` () =
    let body =
        lines [
            "type Counter a = Counter (Int -> ( a, Int ))"
            ""
            "run : Counter a -> Int -> ( a, Int )"
            "run (Counter step) = step"
            ""
            "andThen : (a -> Counter b) -> Counter a -> Counter b"
            "andThen next first ="
            "    Counter (\\n -> let ( value, later ) = run first n in run (next value) later)"
            ""
            "tick : Counter Int"
            "tick = Counter (\\n -> ( n, n + 1 ))"
            ""
            "three = do"
            "    a <- tick"
            "    _ <- tick"
            "    c <- tick"
            "    Counter (\\n -> ( [ a, c ], n ))"
            ""
            "result = run three 5"
        ]
    Assert.Equal<string list>([ "([5,7],8)" ], shown body [ "result" ])

[<Fact>]
let ``do is a name wherever no lines of its own follow it`` () =
    let body = "do n = n + 1\n\nused = do 3 + do (do 4) + List.sum (List.map do [ 1 ])\n\nasField = { do = 2 }.do"
    Assert.Equal<string list>([ "12"; "2" ], shown body [ "used"; "asField" ])

[<Theory>]
[<InlineData("f : Result Int Int\nf =\n    Result.mapError negate <| do\n        a <- Ok 1\n        Err a")>]
[<InlineData("f : List (Maybe Int)\nf =\n    [ do\n        a <- Just 1\n        Just a\n    , Nothing\n    ]")>]
[<InlineData("f : Maybe Int\nf = (do\n    a <- Just 1\n    Just a\n    )")>]
[<InlineData("f = do\n    a <- Just 1\n    let b = a + 1 in Just b")>]
[<InlineData("f = do\n    a <-\n        Just 1\n    Just\n        a\n        |> Maybe.map negate")>]
[<InlineData("f : Task never ()\nf = do\n    Task.succeed ()\n    Task.succeed ()")>]
// The rest says what the step is.
[<InlineData("f step = do\n    a <- step\n    Just (a + 1)")>]
[<InlineData("f = do\n    Just 1")>]
let ``do can stand wherever an expression can`` (body: string) =
    Assert.Equal<(string * string * string * string) list>([], said body)

[<Literal>]
let private Unnamed = "This step gives a value. Write NAME <- before it, or _ <- to leave the value."

[<Literal>]
let private NameFirst = "A step with a name begins a line, NAME <- STEP, and the line above the steps ends with do."

[<Literal>]
let private NeedsThen = "a step whose type has andThen, such as Task, Maybe or Result"

[<Theory>]
[<InlineData("    a <- Task.succeed 1\n    b <- Just 3\n    Task.succeed (a + b)", "T001", "Maybe.Maybe number")>]
[<InlineData("    a <- Task.succeed 1\n    Task.succeed \"no\"", "T001", "Platform.Task a String")>]
[<InlineData("    a <- Task.succeed 1\n    a", "T001", "number")>]
[<InlineData("    a <- Task.succeed 1", "P001", "end of input")>]
[<InlineData("    let a = 1", "P001", "end of input")>]
[<InlineData("    Just a <- Task.succeed (Just 1)\n    Task.succeed a", "C001", "missing Nothing")>]
let ``a step that does not fit is refused`` (steps: string, code: string, found: string) =
    let errors = said $"f : Task String Int\nf = do\n{steps}"
    Assert.Equal<(string * string) list>([ code, found ], errors |> List.map (fun (code, _, found, _) -> code, found))

[<Theory>]
[<InlineData("    Task.succeed 1\n    Task.succeed 2", "T001", Unnamed)>]
[<InlineData("    Task.succeed \"a\"\n    Task.succeed 2", "T001", Unnamed)>]
[<InlineData("    Task.mapError String.length (Task.fail \"a\")\n    Task.succeed 2",
             "T001",
             "Change this expression to match the expected type.")>]
[<InlineData("    a = 1\n    Task.succeed a",
             "P001",
             "Write let NAME = VALUE for a value, or NAME <- STEP for what a step gives.")>]
[<InlineData("    let! a = Task.succeed 1\n    Task.succeed a",
             "P001",
             "Write NAME <- STEP, without let, for what a step gives.")>]
[<InlineData("    f a <- Task.succeed 1\n    Task.succeed a", "P001", NameFirst)>]
let ``advice says how to write the step that was meant`` (steps: string, code: string, hint: string) =
    let errors = said $"f : Task String Int\nf = do\n{steps}"
    Assert.Equal<(string * string) list>([ code, hint ], errors |> List.map (fun (code, _, _, hint) -> code, hint))

[<Theory>]
[<InlineData("f : Task String Int\nf =\n    a <- Task.succeed 1\n    Task.succeed 2", NameFirst)>]
[<InlineData("f : Task String Int\nf = do a <- Task.succeed 1\n       Task.succeed 2", NameFirst)>]
[<InlineData("f = Maybe.withDefault 0 do\n    Just 1",
             "Write <| before this do, or put it and its steps in round brackets.")>]
let ``advice says where do belongs`` (body: string, hint: string) =
    Assert.Equal<(string * string) list>([ "P001", hint ], said body |> List.map (fun (code, _, _, hint) -> code, hint))

[<Theory>]
[<InlineData("f = do\n    a <- [ 1 ]\n    [ a ]",
             "List number",
             "List has no andThen for this type, so it cannot be a step.")>]
[<InlineData("f = do\n    a <- 'c'\n    'd'", "Char", "Char has no andThen for this type, so it cannot be a step.")>]
[<InlineData("f step = do\n    a <- step\n    step",
             "a",
             "Nothing here says which type this is. Give the definition a signature.")>]
[<InlineData("type T a = T a\n\nf = do\n    a <- T 1\n    T a",
             "Main.T number",
             "Give this module a function andThen for T, as Maybe has one.")>]
let ``a type without andThen has no steps`` (body: string, found: string, hint: string) =
    Assert.Equal<(string * string * string * string) list>([ "T007", NeedsThen, found, hint ], said body)

[<Fact>]
let ``a type from a module that is not imported names the import`` () =
    let body = "module Main exposing (..)\n\nimport Services\n\nf = do\n    Services.wait\n    Services.wait\n"
    let services =
        lines [
            "module Services exposing (wait)"
            "import Task exposing (Task)"
            "wait : Task never ()"
            "wait = Task.succeed ()"
        ]
    let hints = errorsOf [ moduleOf services; moduleOf body ] |> List.map (fun error -> error.Code, error.Hint)
    Assert.Equal<(string * string) list>([ "T007", "Add this line to the imports: import Task" ], hints)
