module Proof.Opened exposing (Library, Opened(..), library, prove)

import Checked exposing (GlobalName, TypeName, typeName)
import Core exposing (Condition, Definition, TypeDefinition)
import Dict exposing (Dict)
import Proof.Asking exposing (Asking)
import Proof.Contracts
import Proof.Explained
import Proof.Induction
import Proof.Model exposing (Modules)
import Proof.Opened.PlainLists
import Proof.Opened.Question
import Proof.Opened.Types exposing (Goal(..), Promise)
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))


type alias Library =
    Proof.Opened.Types.Library


type Opened
    = ProvedIn Int Bool
    | Undecided
    | Outside String


keyOf : GlobalName -> TypeName
keyOf =
    typeName


{-| What some rules and promises reach of a program, prepared once for every question about them. What
does not depend on these is found once for the program: the proof of each rule asks for a library of its own.
-}
library :
    Set String
    -> { opaque : Set TypeName, listed : Set TypeName }
    -> Dict TypeName TypeDefinition
    -> Modules
    -> (List GlobalName -> Library)
library trusted { opaque, listed } types modules =
    let
        all =
            modules
                |> Dict.values
                |> List.concatMap (\owner -> owner.definitions |> List.concatMap Tuple.second)
                |> List.map (\definition -> ( keyOf definition.name, Proof.Opened.PlainLists.plain definition ))
                |> Dict.fromList

        conditions =
            modules
                |> Dict.values
                |> List.concatMap .conditions
                |> List.foldl
                    (\condition found ->
                        let
                            key =
                                keyOf condition.function
                        in
                        Dict.update key
                            (\existing ->
                                Just (Maybe.withDefault [] existing ++ [ condition ])
                            )
                            found
                    )
                    Dict.empty

        requires =
            modules
                |> Dict.values
                |> List.concatMap .conditions
                |> List.foldl
                    (\condition found ->
                        case condition.kind of
                            Requires ->
                                Dict.update (keyOf condition.function)
                                    (\existing -> Just (Maybe.withDefault [] existing ++ [ condition.predicate ]))
                                    found

                            Ensures ->
                                found
                    )
                    Dict.empty
    in
    \roots ->
        let
            uses =
                -- `++` is no function of a module, so nothing says that it reaches one.
                collectUses all conditions (keyOf Proof.Opened.PlainLists.append :: List.map keyOf roots) Dict.empty

            definitions =
                uses
                    |> Dict.keys
                    |> List.filterMap
                        (\key ->
                            Dict.get key all
                                |> Maybe.map (\definition -> ( key, definition ))
                        )
                    |> Dict.fromList

            reaches start =
                let
                    initial =
                        Dict.get start uses
                            |> Maybe.withDefault Set.empty
                            |> Set.remove start
                            |> Set.toList
                in
                reachLoop definitions uses initial Set.empty

            throughOthers =
                definitions
                    |> Dict.keys
                    |> List.filter (\name -> Set.member name (reaches name))
                    |> Set.fromList

            direct =
                uses
                    |> Dict.toList
                    |> List.filter (\( key, names ) -> Set.member key names)
                    |> List.map Tuple.first
                    |> Set.fromList

            walks =
                Proof.Induction.walks definitions
                    |> Dict.filter (\name _ -> not (Set.member name throughOthers))
                    |> Dict.map (\_ walk -> walk.argument)
        in
        { definitions = definitions
        , types = types
        , opaque = opaque
        , listed = listed
        , trusted = trusted
        , requires = requires
        , walks = walks
        , recursive = Set.union direct throughOthers
        , explaining = Nothing
        }


collectUses :
    Dict TypeName Definition
    -> Dict TypeName (List Condition)
    -> List TypeName
    -> Dict TypeName (Set TypeName)
    -> Dict TypeName (Set TypeName)
collectUses all conditions stack uses =
    case stack of
        [] ->
            uses

        key :: rest ->
            if Dict.member key uses then
                collectUses all conditions rest uses

            else
                case Dict.get key all of
                    Nothing ->
                        collectUses all conditions rest uses

                    Just definition ->
                        let
                            fromBody =
                                Proof.Contracts.references definition.body

                            fromConditions =
                                Dict.get key conditions
                                    |> Maybe.withDefault []
                                    |> List.map (\condition -> Proof.Contracts.references condition.predicate)
                                    |> List.foldl Set.union Set.empty

                            allReferences =
                                Set.union fromBody fromConditions

                            nextUses =
                                Dict.insert key allReferences uses

                            nextStack =
                                Set.toList allReferences ++ rest
                        in
                        collectUses all conditions nextStack nextUses


reachLoop :
    Dict TypeName Definition
    -> Dict TypeName (Set TypeName)
    -> List TypeName
    -> Set TypeName
    -> Set TypeName
reachLoop definitions uses stack seen =
    case stack of
        [] ->
            seen

        name :: rest ->
            if Dict.member name definitions && not (Set.member name seen) then
                let
                    nextSeen =
                        Set.insert name seen

                    others =
                        Dict.get name uses
                            |> Maybe.withDefault Set.empty
                            |> Set.toList
                            |> List.filter (\other -> other /= name)
                in
                reachLoop definitions uses (others ++ rest) nextSeen

            else
                reachLoop definitions uses rest seen


promises : Library -> Modules -> List Promise
promises book modules =
    modules
        |> Dict.values
        |> List.concatMap
            (\owner ->
                owner.conditions
                    |> List.filterMap
                        (\condition ->
                            case condition.kind of
                                Ensures ->
                                    if Dict.member (keyOf condition.function) book.definitions then
                                        Just
                                            { function = condition.function
                                            , number = condition.number
                                            , requires =
                                                Dict.get (keyOf condition.function) book.requires
                                                    |> Maybe.withDefault []
                                            , ensures = condition.predicate
                                            }

                                    else
                                        Nothing

                                Requires ->
                                    Nothing
                        )
            )


isProved : Opened -> Bool
isProved outcome =
    case outcome of
        ProvedIn _ _ ->
            True

        Undecided ->
            False

        Outside _ ->
            False


settings : Int -> String
settings effort =
    "(set-option :rlimit "
        ++ String.fromInt effort
        ++ ")\n(set-option :smt.mbqi false)\n"


firstUnsatIndex : List String -> Maybe Int
firstUnsatIndex lines =
    case List.indexedMap Tuple.pair lines of
        pairs ->
            pairs
                |> List.filter (\( _, line ) -> line == "unsat")
                |> List.head
                |> Maybe.map Tuple.first


replyOutcome : String -> Opened
replyOutcome answer =
    if answer == "timeout" then
        Outside "the solver took too long"

    else if String.startsWith "failed " answer then
        Outside "the solver could not run"

    else
        let
            lines =
                String.split "\n" answer

            errors =
                lines |> List.filter (\line -> String.contains "(error" line)
        in
        case List.head errors of
            Just errorLine ->
                Outside errorLine

            Nothing ->
                let
                    found =
                        lines
                            |> List.filter (\line -> line == "unsat" || line == "sat" || line == "unknown")
                in
                case firstUnsatIndex found of
                    Just at ->
                        ProvedIn at False

                    Nothing ->
                        Undecided


outcomeText : Opened -> String
outcomeText outcome =
    case outcome of
        ProvedIn _ _ ->
            "proved"

        Undecided ->
            "z3 found no proof"

        Outside reason ->
            "not asked: " ++ reason


askGoals :
    Int
    -> Int
    -> Library
    -> List Promise
    -> List Goal
    -> Asking (List Opened)
askGoals effort steps book proved goals =
    let
        asking goal =
            (case Proof.Opened.Question.questionText book proved goal steps of
                Err reason ->
                    Proof.Asking.answered (Outside reason)

                Ok text ->
                    Proof.Asking.ask (Proof.Asking.Solve 60000 (settings effort ++ text))
                        |> Proof.Asking.map replyOutcome
            )
                |> told goal

        attempt definition how =
            Proof.Explained.attempt book.explaining book.definitions definition how outcomeText

        told goal =
            case goal of
                RuleGoal rule ->
                    attempt rule "opening calls"

                InductiveGoal rule ->
                    attempt rule "opening calls, by induction"

                PromiseGoal { function, number, ensures } ->
                    attempt
                        { name = { function | name = function.name ++ "/ensures" ++ String.fromInt number }
                        , quantified = []
                        , body = ensures
                        }
                        "opening calls"
    in
    Proof.Asking.all (List.map asking goals)


settle :
    Int
    -> Int
    -> Library
    -> List ( Promise, Opened )
    -> List Promise
    -> Asking ( List ( Promise, Opened ), List ( Promise, Opened ) )
settle effort steps book proved waiting =
    let
        known =
            List.map Tuple.first proved

        goals =
            List.map PromiseGoal waiting
    in
    askGoals effort steps book known goals
        |> Proof.Asking.andThen
            (\answers ->
                let
                    pairs =
                        List.map2 Tuple.pair waiting answers

                    found =
                        pairs |> List.filter (\( _, outcome ) -> isProved outcome)

                    left =
                        pairs |> List.filter (\( _, outcome ) -> not (isProved outcome))
                in
                if List.isEmpty found then
                    Proof.Asking.answered ( proved, left )

                else if List.isEmpty left then
                    Proof.Asking.answered ( proved ++ found, [] )

                else
                    settle effort steps book (proved ++ found) (List.map Tuple.first left)
            )


prove :
    Int
    -> Int
    -> Library
    -> Modules
    -> List Definition
    -> Asking (Dict TypeName Opened)
prove effort steps book modules rules =
    settle effort steps book [] (promises book modules)
        |> Proof.Asking.andThen
            (\( provedPromises, leftPromises ) ->
                let
                    known =
                        List.map Tuple.first provedPromises
                in
                askGoals effort steps book known (List.map RuleGoal rules)
                    |> Proof.Asking.andThen
                        (\firstAnswers ->
                            let
                                first =
                                    List.map2 Tuple.pair rules firstAnswers

                                still =
                                    first
                                        |> List.filter (\( _, outcome ) -> outcome == Undecided)
                                        |> List.map Tuple.first
                            in
                            askGoals effort steps book known (List.map InductiveGoal still)
                                |> Proof.Asking.andThen
                                    (\secondAnswers ->
                                        let
                                            second =
                                                List.map2
                                                    (\rule outcome ->
                                                        case outcome of
                                                            ProvedIn countDown _ ->
                                                                ( keyOf rule.name, ProvedIn countDown True )

                                                            Undecided ->
                                                                ( keyOf rule.name, Undecided )

                                                            Outside reason ->
                                                                ( keyOf rule.name, Outside reason )
                                                    )
                                                    still
                                                    secondAnswers
                                                    |> Dict.fromList

                                            promiseEntries =
                                                List.map
                                                    (\( item, outcome ) ->
                                                        let
                                                            promiseName =
                                                                item.function.name
                                                                    ++ "/ensures"
                                                                    ++ String.fromInt item.number

                                                            function =
                                                                item.function

                                                            named =
                                                                { function | name = promiseName }
                                                        in
                                                        ( keyOf named, outcome )
                                                    )
                                                    (provedPromises ++ leftPromises)

                                            ruleEntries =
                                                List.map
                                                    (\( rule, outcome ) ->
                                                        ( keyOf rule.name
                                                        , Dict.get (keyOf rule.name) second
                                                            |> Maybe.withDefault outcome
                                                        )
                                                    )
                                                    first
                                        in
                                        Proof.Asking.answered
                                            (Dict.fromList (promiseEntries ++ ruleEntries))
                                    )
                        )
            )
