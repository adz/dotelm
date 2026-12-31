module ForeignCases exposing (Handed, handOver, handed, withCases)

{-| .NET cannot make a value of a custom type that is written in Elm, because its class exists only in the program. So
a function of .NET that answers with one gets the cases of the type first, as functions that make them.
-}

import Checked exposing (..)
import Dict exposing (Dict)
import ForeignSyntax
import Set
import Syntax exposing (Declaration(..), Expression(..), Located(..))


{-| The type that the source says, and the cases that .NET has to be given for it.
-}
type alias Handed =
    { scheme : Scheme, cases : List ConstructorInfo }


{-| The cases of this module's own custom types in the answer. One with parameters is left out, and so is one with
rules, which .NET doesn't know.
-}
handed : Dict String TypeInfo -> Scheme -> Handed
handed types scheme =
    let
        union name =
            case Dict.get name.name types of
                Just info ->
                    case ( info.name == name && List.isEmpty info.parameters && hasNoRules info, info.shape ) of
                        ( True, Union cases ) ->
                            cases

                        _ ->
                            []

                Nothing ->
                    []
    in
    { scheme = scheme, cases = namesIn (answerOf scheme.body) |> distinct |> List.concatMap union }


hasNoRules : TypeInfo -> Bool
hasNoRules info =
    List.isEmpty info.rules && List.all List.isEmpty info.parts


answerOf : Type -> Type
answerOf body =
    case body of
        Function _ result ->
            answerOf result

        _ ->
            body


namesIn : Type -> List GlobalName
namesIn body =
    case body of
        Named name arguments ->
            name :: List.concatMap namesIn arguments

        Tuple items ->
            List.concatMap namesIn items

        _ ->
            []


distinct : List GlobalName -> List GlobalName
distinct names =
    let
        step name ( seen, kept ) =
            if Set.member name.name seen then
                ( seen, kept )

            else
                ( Set.insert name.name seen, name :: kept )
    in
    names |> List.foldl step ( Set.empty, [] ) |> Tuple.second |> List.reverse


{-| The type of the method: the cases before all else, with a type variable in the place of each custom type.
-}
withCases : Handed -> Scheme
withCases { scheme, cases } =
    let
        first =
            scheme.variables |> List.map .id |> List.maximum |> Maybe.withDefault 0

        unions =
            cases |> List.filterMap madeBy |> distinct

        variables =
            unions
                |> List.indexedMap
                    (\index name ->
                        ( name.name, { id = first + index + 1, constraint = Unconstrained, recordOnly = False } )
                    )

        inPlace body =
            case body of
                Named name [] ->
                    case ( List.member name unions, Dict.get name.name (Dict.fromList variables) ) of
                        ( True, Just { id } ) ->
                            Variable id

                        _ ->
                            body

                Named name arguments ->
                    Named name (List.map inPlace arguments)

                Tuple items ->
                    Tuple (List.map inPlace items)

                Function argument result ->
                    Function (inPlace argument) (inPlace result)

                _ ->
                    body
    in
    { variables = scheme.variables ++ List.map Tuple.second variables
    , body = List.foldr Function scheme.body (List.map (\one -> one.scheme.body) cases) |> inPlace
    }


madeBy : ConstructorInfo -> Maybe GlobalName
madeBy one =
    case answerOf one.scheme.body of
        Named name _ ->
            Just name

        _ ->
            Nothing


{-| Gives the private function of .NET the cases that it takes.
-}
handOver : Dict String Handed -> List (Located Declaration) -> List (Located Declaration)
handOver found declarations =
    let
        given place { cases } =
            List.map (\made -> At place (Reference (At place [ made.name.name ]))) cases

        one ((At range declaration) as whole) =
            case declaration of
                ValueDeclaration ((Syntax.Named (At _ name) []) as head) ((At place _) as body) ->
                    case ( isPrivate name body, Dict.get name found |> Maybe.map (given place) ) of
                        ( True, Just ((_ :: _) as arguments) ) ->
                            At range (ValueDeclaration head (At place (Application body arguments)))

                        _ ->
                            whole

                _ ->
                    whole

        isPrivate name (At _ body) =
            case body of
                Reference (At _ used) ->
                    used == [ ForeignSyntax.privateName name ]

                _ ->
                    False
    in
    if List.all (.cases >> List.isEmpty) (Dict.values found) then
        declarations

    else
        List.map one declarations
