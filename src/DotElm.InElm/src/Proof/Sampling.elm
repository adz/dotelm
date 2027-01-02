module Proof.Sampling exposing (Found, Ready, Trouble(..), confirmed, ready, replayOf, requiredOf, sampled)

{-| Runs a rule on many cases, as part of a real program. When a case fails, it looks for a smaller one that fails too.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking, Question(..))
import Proof.Contracts as Contracts
import Proof.Inputs as Inputs
import Proof.Model exposing (Answer, Plan, Verdict(..), typeKey)
import Proof.Reaching as Reaching exposing (Inputs, World)
import Proof.Samples as Samples exposing (Readers)
import Proof.Wording as Wording
import Set exposing (Set)


{-| A rule in a program that was loaded: what to call it, and what is known of it. `isSafe` says that every run of it
ends.
-}
type alias Ready =
    { owner : Module
    , definition : Definition
    , plan : Plan
    , reached : Set TypeName
    , program : String
    , function : String
    , writing : Samples.Writing
    , isSafe : Bool
    }


{-| Of the cases that ran, the last one is the one in trouble.
-}
type alias Replay =
    { ran : Int, met : Int, trouble : Trouble }


type Trouble
    = NoTrouble
    | Failed String
    | Unavailable String


type alias Found =
    { samples : Int, met : Int, failing : Maybe (List String), unavailable : Maybe String }


type alias Pending =
    { owner : Module, definition : Definition, plan : Plan, reached : Set TypeName }


{-| Makes one program that has all these rules, and loads it. `premises` has what a rule assumes, by its name, and
`required` what a function requires.
-}
ready :
    World
    -> Inputs
    -> Dict TypeName Expr
    -> Dict TypeName Expr
    -> List Pending
    -> Asking (Result String (List Ready))
ready world inputs premises required pending =
    let
        bridge =
            unusedName inputs "DotElmChecks"

        readers =
            Samples.readers bridge (List.map .plan pending)

        wrappers =
            pending |> List.indexedMap (wrapper readers bridge)

        guards =
            List.map2 (guard readers inputs premises) pending wrappers |> List.filterMap identity

        makers =
            pending |> List.foldl (.plan >> Inputs.globals >> Set.union) Set.empty

        kept =
            keeping (Dict.filter (\name _ -> Set.member name makers) required)

        program =
            world.make
                (adapter bridge
                    pending
                    (Samples.definitions readers |> List.map kept)
                    (wrappers ++ guards |> List.map kept)
                    :: needed inputs (pending |> List.foldl (.reached >> Set.union) Set.empty)
                )
                (List.map .name (wrappers ++ guards))

        rule number { owner, definition, plan, reached } { name } =
            { owner = owner
            , definition = definition
            , plan = plan
            , reached = reached
            , program = number
            , function = String.join "." bridge.name ++ "." ++ name.name
            , writing = Samples.writing readers plan
            , isSafe = Reaching.isSafe inputs reached
            }
    in
    if List.isEmpty pending then
        Asking.answered (Ok [])

    else
        Asking.ask (Load program)
            |> Asking.map
                (\answer ->
                    if String.startsWith "failed " answer then
                        Err (String.dropLeft 7 answer)

                    else
                        Ok (List.map2 (rule answer) pending wrappers)
                )


unusedName : Inputs -> String -> ModuleId
unusedName inputs name =
    if Dict.member ( "app", [ name ] ) inputs.modules then
        unusedName inputs (name ++ "_")

    else
        { package = "app", name = [ name ] }


{-| A function of the numbers of a case that runs one rule on it.
-}
wrapper : Readers -> ModuleId -> Int -> Pending -> Definition
wrapper readers bridge index { definition, plan } =
    let
        (Expr kind _ _) =
            definition.body

        rule =
            Expr kind index (Global definition.name [])
    in
    { name = { home = bridge, name = "check" ++ String.fromInt index }
    , quantified = []
    , body = ofInputs readers plan index (\arguments -> Expr Inputs.boolType index (Apply rule arguments))
    }


{-| Reads the arguments from the numbers of a case and does something with them.
-}
ofInputs : Readers -> Plan -> Int -> (List Expr -> Expr) -> Expr
ofInputs readers plan index use =
    let
        input =
            Expr Inputs.listType index (Local 0 [])
    in
    Lambda [ { local = 0, name = "inputs", kind = Inputs.listType } ] (Samples.arguments readers plan input use)
        |> Expr (Function Inputs.listType Inputs.boolType) index


{-| The names of everything in what these functions require.
-}
requiredOf : Dict TypeName Expr -> Set TypeName -> Set TypeName
requiredOf required names =
    Set.toList names
        |> List.filterMap (\name -> Dict.get name required)
        |> List.map Contracts.references
        |> List.foldl Set.union Set.empty


{-| A program can't make a value with a call that breaks a `requires`. Such a case says nothing about a rule, so making
the value ends with a fault that `RuleRuns.fs` knows, and the case does not count.
-}
keeping : Dict TypeName Expr -> Definition -> Definition
keeping required definition =
    if Dict.isEmpty required then
        definition

    else
        { definition | body = keepingIn required definition.body }


keepingIn : Dict TypeName Expr -> Expr -> Expr
keepingIn required (Expr kind site form) =
    let
        kept =
            Core.withChildren form (Core.children form |> List.map (keepingIn required)) |> Expr kind site
    in
    case ( form, kept ) of
        ( Apply (Expr _ _ (Global name _)) _, Expr _ _ (Apply _ values) ) ->
            case Dict.get (typeName name) required of
                Just predicate ->
                    Expr kind site (If (Expr Inputs.boolType site (Apply predicate values)) kept (notMade kind site))

                Nothing ->
                    kept

        _ ->
            kept


notMade : Type -> Int -> Expr
notMade kind site =
    Expr kind
        site
        (Apply
            (Expr (Function Inputs.stringType kind) site (External "Elm.Kernel.Debug.todo" [ kind ]))
            [ Expr Inputs.stringType site (Constant (Text "no program can make this value")) ]
        )


{-| Whether a case meets what its rule assumes. Nothing for a rule that assumes nothing.
-}
guard : Readers -> Inputs -> Dict TypeName Expr -> Pending -> Definition -> Maybe Definition
guard readers inputs premises { definition, plan } { name, body } =
    let
        (Expr _ index _) =
            body

        premise =
            Dict.get (typeName definition.name) premises

        outputs =
            Inputs.functionRuleOutputs inputs.rules plan

        truth value =
            Expr Inputs.boolType index (Constant (Bool value))

        both first rest =
            Expr Inputs.boolType index (If first rest (truth False))

        input =
            Expr Inputs.listType index (Local 0 [])

        applied function arguments =
            if List.isEmpty arguments then
                function

            else
                Expr Inputs.boolType index (Apply function arguments)

        ofOutput ( shape, rules ) =
            rules |> List.map (\rule -> applied rule [ Samples.decode input shape ])

        condition arguments =
            (premise |> Maybe.map (\given -> [ applied given arguments ]) |> Maybe.withDefault [])
                ++ List.concatMap ofOutput outputs
                |> List.foldr both (truth True)
    in
    if premise == Nothing && List.isEmpty outputs then
        Nothing

    else
        Just
            { name = { name | name = name.name ++ "_eligible" }
            , quantified = []
            , body = ofInputs readers plan index condition
            }


{-| The site of a wrapper is the number of its rule, and the module has the place of each rule there.
-}
adapter : ModuleId -> List Pending -> List Definition -> List Definition -> Module
adapter bridge pending readers functions =
    let
        siteOf { owner, definition } =
            let
                (Expr _ site _) =
                    definition.body
            in
            owner.sites |> List.drop site |> List.take 1

        unknown =
            Variable 0

        listOf =
            case Inputs.listType of
                Named name _ ->
                    Named name [ unknown ]

                other ->
                    other

        scheme body =
            { variables = [ { id = 0, constraint = Checked.Unconstrained, recordOnly = False } ], body = body }
    in
    { home = bridge
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = []
    , types = []
    , aliases = []
    , hidden = []
    , definitions =
        if List.isEmpty readers then
            [ ( False, functions ) ]

        else
            [ ( True, readers ), ( False, functions ) ]
    , exports = functions |> List.map (.name >> .name) |> Set.fromList
    , externals =
        Dict.fromList
            [ ( "Elm.Kernel.Utils.equal", scheme (Function unknown (Function unknown Inputs.boolType)) )
            , ( "Elm.Kernel.List.cons", scheme (Function unknown (Function listOf listOf)) )
            , ( "Elm.Kernel.Debug.todo", scheme (Function Inputs.stringType unknown) )
            ]
    , sites = List.concatMap siteOf pending
    , derived = Dict.empty
    }


{-| Only what the rules get to. Nothing else may run during a check, least of all .NET code that nobody knows.
-}
needed : Inputs -> Set TypeName -> List Module
needed inputs reached =
    let
        wanted { name } =
            Set.member (typeName name) reached

        inGroup ( isRecursive, members ) =
            case List.filter wanted members of
                [] ->
                    Nothing

                kept ->
                    Just ( isRecursive, kept )
    in
    Dict.values inputs.modules
        |> List.map (\owner -> { owner | definitions = List.filterMap inGroup owner.definitions })



-- RUNNING


{-| How long one case may take that might never end.
-}
patience : Int
patience =
    1000


{-| Runs a rule on these cases in order, until one fails.
-}
run : Ready -> Int -> List (List String) -> Asking Replay
run rule milliseconds cases =
    Run rule.program rule.function (not rule.isSafe) milliseconds (List.map (Samples.numbers rule.writing) cases)
        |> Asking.ask
        |> Asking.map replayOf


{-| How deep calls can go before F007 depends on the computer, and on how busy it is. So that says nothing about the
rule, as little as a case that takes too long, and the case does not count as one that ran.
-}
replayOf : String -> Replay
replayOf answer =
    case String.split " " answer of
        first :: second :: rest ->
            let
                ran =
                    String.toInt first |> Maybe.withDefault 0

                met =
                    String.toInt second |> Maybe.withDefault 0
            in
            case rest of
                [] ->
                    { ran = ran, met = met, trouble = NoTrouble }

                "failed" :: "F007:" :: _ ->
                    { ran = ran - 1
                    , met = met - 1
                    , trouble = Unavailable "a case needs calls that go too deep; recursion needs a bound"
                    }

                "failed" :: reason ->
                    { ran = ran, met = met, trouble = Failed (String.join " " reason) }

                _ ->
                    { ran = ran, met = met, trouble = Unavailable (rest |> List.drop 1 |> String.join " ") }

        _ ->
            { ran = 0, met = 0, trouble = Unavailable answer }


casesOf : World -> Plan -> List (List String)
casesOf world plan =
    let
        sizes =
            List.length plan.sizes

        count =
            if sizes == 0 then
                64

            else
                min 4096 (sizes * 74)

        next round ( seed, found ) =
            let
                ( values, after ) =
                    Inputs.sample plan round seed
            in
            ( after, values :: found )
    in
    if List.isEmpty plan.bits then
        [ [] ]

    else
        List.range 0 (count - 1) |> List.foldl next ( 0, [] ) |> Tuple.second |> List.reverse


sampled : World -> Ready -> Asking Found
sampled world rule =
    let
        cases =
            casesOf world rule.plan

        found { ran, met, trouble } =
            let
                counted =
                    { samples = ran, met = met, failing = Nothing, unavailable = Nothing }
            in
            case trouble of
                Failed _ ->
                    { counted | failing = cases |> List.drop (ran - 1) |> List.head }

                Unavailable reason ->
                    { counted | samples = ran + 1, unavailable = Just reason }

                NoTrouble ->
                    if ran < List.length cases then
                        { counted | unavailable = Just "per-property sampling time budget exhausted (2000 ms)" }

                    else
                        counted
    in
    run rule (2 * patience) cases |> Asking.map found


{-| What a case that should fail does in the real program, with the smallest like it. `ifNot` is the answer when it does
not
fail there.
-}
confirmed : Ready -> List String -> Answer -> Asking Answer
confirmed rule values ifNot =
    run rule patience [ values ]
        |> Asking.andThen
            (\{ trouble } ->
                case trouble of
                    Failed _ ->
                        smaller rule 0 values
                            |> Asking.andThen (\least -> run rule patience [ least ] |> Asking.map (refuted rule least))

                    Unavailable reason ->
                        Asking.answered (Wording.answer rule.owner rule.definition Unknown Nothing reason)

                    NoTrouble ->
                        Asking.answered ifNot
            )


refuted : Ready -> List String -> Replay -> Answer
refuted rule values { trouble } =
    let
        example =
            Inputs.show rule.plan values

        plan =
            rule.plan

        -- Nobody has seen the function that a library wrote, but its arguments have the names of the fields.
        given shown =
            case ( Dict.member (aboutOf rule.definition.name.name) rule.owner.derived, rule.definition.body ) of
                ( True, Expr _ _ (Lambda parameters _) ) ->
                    if List.length parameters == List.length plan.arguments then
                        List.map2 (\{ name } shape -> $"{name} = {Inputs.show { plan | arguments = [ shape ] } values}")
                            parameters
                            plan.arguments
                            |> String.join ", "
                            |> (++) "with "

                    else
                        "arguments " ++ shown

                _ ->
                    "arguments " ++ shown

        aboutOf name =
            String.split "/" name |> List.head |> Maybe.withDefault name
    in
    case ( trouble, example ) of
        ( Failed failure, "" ) ->
            Wording.answer rule.owner rule.definition Refuted Nothing failure

        ( Failed failure, _ ) ->
            Wording.answer rule.owner rule.definition Refuted (Just example) (failure ++ "; " ++ given example)

        _ ->
            Wording.answer rule.owner rule.definition Unknown Nothing "an example fails only sometimes"


maximumTrials : Int
maximumTrials =
    1024


{-| Goes through the numbers again and again, until none can be smaller. What is smaller still fails in the real
program.
-}
smaller : Ready -> Int -> List String -> Asking (List String)
smaller rule trials values =
    let
        go index count current =
            if index >= List.length current || count >= maximumTrials then
                Asking.answered ( count, current )

            else
                let
                    candidates =
                        smallerAt rule.plan index current |> List.take (maximumTrials - count)
                in
                if List.isEmpty candidates then
                    go (index + 1) count current

                else
                    run rule patience candidates
                        |> Asking.andThen
                            (\{ ran, trouble } ->
                                case trouble of
                                    Failed _ ->
                                        candidates
                                            |> List.drop (ran - 1)
                                            |> List.head
                                            |> Maybe.withDefault current
                                            |> go (index + 1) (count + ran)

                                    NoTrouble ->
                                        go (index + 1) (count + ran) current

                                    Unavailable _ ->
                                        go (index + 1) (count + ran + 1) current
                            )
    in
    go 0 trials values
        |> Asking.andThen
            (\( count, found ) ->
                if found == values || count >= maximumTrials then
                    Asking.answered found

                else
                    smaller rule count found
            )


{-| The first number chooses the shape, when there are several. All smaller ones count there.
-}
smallerAt : Plan -> Int -> List String -> List (List String)
smallerAt plan index values =
    let
        before =
            valueAt index values

        isBit =
            plan.bits |> List.drop index |> List.head |> Maybe.withDefault False

        candidates =
            if index == 0 && not (List.isEmpty plan.sizes) then
                List.range 0 (before - 1)

            else if isBit then
                [ 0 ]

            else
                0 :: 1 :: -1 :: List.reverse (halves (before // 2))
    in
    candidates
        |> List.filter (\candidate -> downFromZero candidate > downFromZero before)
        |> List.map (\candidate -> replaceAt index (String.fromInt candidate) values)


valueAt : Int -> List String -> Int
valueAt index values =
    values |> List.drop index |> List.head |> Maybe.andThen String.toInt |> Maybe.withDefault 0


{-| The smallest number has no positive one of its size, so sizes are compared below zero.
-}
downFromZero : Int -> Int
downFromZero number =
    if number > 0 then
        -number

    else
        number


halves : Int -> List Int
halves number =
    if number == 0 then
        []

    else
        number :: halves (number // 2)


replaceAt : Int -> String -> List String -> List String
replaceAt index new values =
    List.take index values ++ new :: List.drop (index + 1) values
