module Proof.Asking exposing (Asking(..), Question(..), all, andThen, answered, ask, map, step)

{-| Work that needs something from outside before it can go on: an answer of the solver, a program that was run, or how
long it took so far. It says all that it can ask at once, so that whoever runs it can do that at the same time.
-}


type Question
    = {- A script for the solver, with the most milliseconds it may take. The answer is what the solver wrote, `timeout`,
         or `failed ` with the reason.
      -}
      Solve Int String
      {- The text of a .NET program that has the rules as functions; the others name it by the number this gives. -}
    | Load String
      {- In a loaded program, the function to run, whether it may only run in a process of its own, the most milliseconds, and
         the inputs of each case. It stops after the first that fails. The answer is how many ran, how many of those met
         what
         the rule assumes, and then `failed ` or `unavailable ` with the reason, if there is one.
      -}
    | Run String String Bool Int (List (List String))
      {- The text of the program that runs the project's tests, as the wish `tests` writes it. Its answer is empty when
         no test fails that did not fail before, or the id of the first that does.
      -}
    | Tests String
      {- Asks nothing, and its answer is empty. It says what was tried, for who wants to know why something is not
         proved (`Proof.Explained`).
      -}
    | Tell String
      {- Asks nothing, and its answer is empty. Memory is only given back between two rounds of questions, so work that
         may find everything without asking has to end a round itself.
      -}
    | Pause


type Asking value
    = Answered value
    | Waiting (List Question) (List String -> Asking value)


answered : value -> Asking value
answered =
    Answered


ask : Question -> Asking String
ask question =
    Waiting [ question ] (\answers -> answers |> List.head |> Maybe.withDefault "failed no answer" |> Answered)


map : (first -> second) -> Asking first -> Asking second
map change asking =
    asking |> andThen (change >> Answered)


andThen : (first -> Asking second) -> Asking first -> Asking second
andThen next asking =
    case asking of
        Answered value ->
            next value

        Waiting questions go ->
            Waiting questions (go >> andThen next)


{-| Does them side by side. The answers are in the order of the list.
-}
all : List (Asking value) -> Asking (List value)
all askings =
    let
        questions =
            askings |> List.concatMap waitingFor
    in
    if List.isEmpty questions then
        askings |> List.filterMap valueOf |> Answered

    else
        Waiting questions (\answers -> askings |> goOn answers |> all)


waitingFor : Asking value -> List Question
waitingFor asking =
    case asking of
        Answered _ ->
            []

        Waiting questions _ ->
            questions


valueOf : Asking value -> Maybe value
valueOf asking =
    case asking of
        Answered value ->
            Just value

        Waiting _ _ ->
            Nothing


{-| Gives each of them its own part of the answers.
-}
goOn : List String -> List (Asking value) -> List (Asking value)
goOn answers askings =
    let
        one asking ( left, done ) =
            case asking of
                Answered _ ->
                    ( left, asking :: done )

                Waiting questions go ->
                    let
                        count =
                            List.length questions
                    in
                    ( List.drop count left, go (List.take count left) :: done )
    in
    askings |> List.foldl one ( answers, [] ) |> Tuple.second |> List.reverse


{-| Goes on with the answers to what was asked.
-}
step : List String -> Asking value -> Asking value
step answers asking =
    case asking of
        Answered _ ->
            asking

        Waiting _ go ->
            go answers
