module Proof.Emptiness exposing (check)

{-| Proofs that would hold whatever the code did (Q007): a check in `checks/` that reaches no function of its own
project outside the checks, and an `ensures` whose condition never reads `result`. The verdict stays Proved; only the
code and words change, so the weakness shows where the proof is reported.
-}

import Checked exposing (GlobalName, ModuleId, TypeName, typeName)
import Core exposing (Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Proof.Model as Model exposing (Answer, Modules, Verdict(..))
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


definitions : Modules -> Dict TypeName Definition
definitions modules =
    Dict.values modules
        |> List.concatMap
            (\owner ->
                owner.definitions
                    |> List.concatMap Tuple.second
            )
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


usesLocal : Int -> Expr -> Bool
usesLocal local (Expr _ _ form) =
    case form of
        Local found _ ->
            found == local

        _ ->
            Core.children form |> List.any (usesLocal local)


globalsOf : Expr -> List GlobalName
globalsOf (Expr _ _ form) =
    case form of
        Global name _ ->
            [ name ]

        _ ->
            Core.children form |> List.concatMap globalsOf


{-| Whether a single name is a function of this package outside the check modules.
-}
inSource : (ModuleId -> Bool) -> Modules -> GlobalName -> GlobalName -> Bool
inSource isCheck modules start name =
    typeName name
        /= typeName start
        && name.home.package
        == start.home.package
        && (case Dict.get (moduleKey name.home) modules of
                Just owner ->
                    not (isCheck owner.home)

                Nothing ->
                    False
           )


{-| Whether any function reached from `start` belongs to a module of the project that is not a checks module.
-}
reachesCode : (ModuleId -> Bool) -> Modules -> Dict TypeName Definition -> GlobalName -> Bool
reachesCode isCheck modules known start =
    let
        recReaches visited name =
            let
                key =
                    typeName name
            in
            if Set.member key visited then
                ( False, visited )

            else
                let
                    nextVisited =
                        Set.insert key visited
                in
                if inSource isCheck modules start name then
                    ( True, nextVisited )

                else
                    case Dict.get key known of
                        Just definition ->
                            reachesAll nextVisited (globalsOf definition.body)

                        Nothing ->
                            ( False, nextVisited )

        reachesAll visited items =
            case items of
                [] ->
                    ( False, visited )

                item :: rest ->
                    let
                        ( found, nextVisited ) =
                            recReaches visited item
                    in
                    if found then
                        ( True, nextVisited )

                    else
                        reachesAll nextVisited rest
    in
    recReaches Set.empty start |> Tuple.first


{-| The postcondition an answer is about, when it is an `ensures` with a `result`.
-}
ensures : Modules -> GlobalName -> Maybe Core.Condition
ensures modules property =
    Dict.get (moduleKey property.home) modules
        |> Maybe.andThen
            (\owner ->
                owner.conditions
                    |> List.filter
                        (\condition ->
                            condition.kind
                                == Ensures
                                && condition.function.name
                                ++ "/ensures"
                                ++ String.fromInt condition.number
                                == property.name
                        )
                    |> List.head
            )


mark : Answer -> String -> String -> Answer
mark answer found hintText =
    let
        detail =
            case String.indexes ": " answer.found of
                colon :: _ ->
                    " (" ++ String.dropLeft (colon + 2) answer.found ++ ")"

                [] ->
                    ""
    in
    { answer
        | code = "Q007"
        , found = found ++ detail
        , hint = hintText
    }


markEnsures : Answer -> Core.Condition -> Answer
markEnsures answer condition =
    case condition.predicate of
        Expr _ _ (Lambda parameters body) ->
            case List.reverse parameters of
                parameter :: _ ->
                    if usesLocal parameter.local body then
                        answer

                    else
                        mark answer
                            ("proved, but it never mentions result, so it says nothing about what "
                                ++ condition.function.name
                                ++ " returns"
                            )
                            "State what the function returns using result, or move the condition to requires."

                [] ->
                    answer

        _ ->
            answer


classify : (ModuleId -> Bool) -> Modules -> Dict TypeName Definition -> Answer -> Answer
classify isCheck modules known answer =
    let
        property =
            answer.property

        afterCheck =
            case ensures modules property of
                Just condition ->
                    markEnsures answer condition

                Nothing ->
                    answer
    in
    if answer.code /= "Q001" then
        answer

    else
        case Dict.get (moduleKey property.home) modules of
            Just owner ->
                if
                    isCheck owner.home
                        && not (String.contains "/" property.name)
                        && Dict.member (typeName property) known
                        && not (reachesCode isCheck modules known property)
                then
                    mark answer
                        "proved, but it uses no function from src/, so it holds whatever the code does"
                        "Make the check call the code it is about, or remove it."

                else
                    afterCheck

            Nothing ->
                afterCheck


check : (ModuleId -> Bool) -> Modules -> List Answer -> List Answer
check isCheck modules answers =
    let
        known =
            definitions modules
    in
    answers |> List.map (classify isCheck modules known)
