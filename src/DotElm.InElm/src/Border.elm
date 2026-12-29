module Border exposing (guarded)

{-| What a program written in another language may call. The prover has seen no such call, so each function that has
rules for its arguments gets an entrance that checks them. Calls from Elm are proved, and go past it to the function
itself.
-}

import Checked exposing (GlobalName)
import Core exposing (Condition, Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Set
import Syntax exposing (ConditionKind(..))
import Types
import Watched


type alias Key =
    ( String, List String, String )


{-| The rules of each function that has any and can be called from outside.
-}
type alias Ruled =
    Dict Key (List Condition)


guarded : Dict ( String, List String ) String -> List GlobalName -> List Module -> List Module
guarded paths offered modules =
    let
        names =
            offered |> List.map keyOf |> Set.fromList

        add condition found =
            Dict.update (keyOf condition.function) (Maybe.withDefault [] >> (::) condition >> Just) found

        ruled =
            modules
                |> List.concatMap .conditions
                |> List.filter (\{ kind, function } -> kind == Requires && Set.member (keyOf function) names)
                |> List.foldr add Dict.empty
    in
    if Dict.isEmpty ruled then
        modules

    else
        Watched.withInvariants modules |> List.map (withEntrances paths ruled)


withEntrances : Dict ( String, List String ) String -> Ruled -> Module -> Module
withEntrances paths ruled owner =
    let
        path =
            Dict.get ( owner.home.package, owner.home.name ) paths |> Maybe.withDefault ""

        moved definition =
            { definition | name = inside ruled definition.name, body = toInside ruled definition.body }

        withRules definition =
            Dict.get (keyOf definition.name) ruled |> Maybe.map (entrance path ruled definition)

        entrances =
            owner.definitions
                |> List.concatMap Tuple.second
                |> List.filterMap withRules
    in
    { owner
        | definitions =
            List.map (Tuple.mapSecond (List.map moved)) owner.definitions
                ++ List.map (\definition -> ( False, [ definition ] )) entrances
        , externals =
            if List.isEmpty entrances then
                owner.externals

            else
                Dict.union Watched.externals owner.externals
    }


{-| Takes as many arguments as the rules ask about. That can be more than the function has names for.
-}
entrance : String -> Ruled -> Definition -> List Condition -> Definition
entrance path ruled definition conditions =
    let
        (Expr kind site form) =
            definition.body

        written =
            case form of
                Lambda named _ ->
                    List.map .name named

                _ ->
                    []

        count =
            conditions |> List.map (.predicate >> argumentsOf >> List.length) |> List.maximum |> Maybe.withDefault 0

        nameAt index =
            List.drop index written |> List.head |> Maybe.withDefault ("argument" ++ String.fromInt (index + 1))

        parameter index argument =
            { local = 900000000 + index
            , name = nameAt index
            , kind = argument
            }

        parameters =
            argumentsOf definition.body |> List.take count |> List.indexedMap parameter

        result =
            Watched.afterArrows count kind

        variables =
            List.map (.id >> Checked.Variable) definition.quantified

        itself =
            Expr kind site (Global (inside ruled definition.name) variables)

        call =
            Expr result site (Apply itself (List.map (Watched.localExpr site) parameters))

        checks =
            conditions
                |> List.map (\condition -> { condition | predicate = toInside ruled condition.predicate })
                |> Watched.conditionChecks path site parameters result Nothing
                |> List.map (\check -> { check | isFromOutside = True })

        { home, name } =
            definition.name
    in
    { definition
        | body = Expr kind site (Lambda parameters (Watched.guard home name site checks call))
    }


argumentsOf : Expr -> List Checked.Type
argumentsOf (Expr kind _ _) =
    Types.split kind |> Tuple.first


{-| The name of the function itself, when the entrance has taken its own.
-}
inside : Ruled -> GlobalName -> GlobalName
inside ruled name =
    if Dict.member (keyOf name) ruled then
        { name | name = name.name ++ "$inside" }

    else
        name


toInside : Ruled -> Expr -> Expr
toInside ruled (Expr kind site form) =
    case form of
        Global name types ->
            Expr kind site (Global (inside ruled name) types)

        _ ->
            Expr kind site (Core.withChildren form (Core.children form |> List.map (toInside ruled)))


keyOf : GlobalName -> Key
keyOf { home, name } =
    ( home.package, home.name, name )
