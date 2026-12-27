module Types exposing (instantiate, mentioned, split, substitute, unknown)

{-| What the steps after checking do with types.
-}

import Checked exposing (Type(..), VariableInfo)
import Dict exposing (Dict)
import Set exposing (Set)


{-| Replaces variables. One that stands for the rest of a record is replaced by that record's fields. A type that no
value has can name something else there, as `Step { a | host : () }` can for `Step Int`: that adds no fields.
-}
substitute : (Int -> Type) -> Type -> Type
substitute replace kind =
    case kind of
        Variable id ->
            replace id

        Named _ [] ->
            kind

        Named name items ->
            Named name (items |> List.map (substitute replace))

        Function argument result ->
            Function (substitute replace argument) (substitute replace result)

        Unit ->
            kind

        Tuple items ->
            Tuple (items |> List.map (substitute replace))

        Record fields rest ->
            joined (fields |> Dict.map (\_ item -> substitute replace item)) (rest |> Maybe.map replace)

        Poison _ ->
            kind


joined : Dict String Type -> Maybe Type -> Type
joined fields rest =
    case rest of
        Just (Variable id) ->
            if Dict.isEmpty fields then
                Variable id

            else
                Record fields (Just id)

        Just (Record more last) ->
            Record (Dict.union fields more) last

        Just other ->
            if Dict.isEmpty fields then
                other

            else
                Record fields Nothing

        Nothing ->
            Record fields Nothing


mentioned : Type -> Set Int -> Set Int
mentioned kind found =
    case kind of
        Variable id ->
            Set.insert id found

        Named _ items ->
            items |> List.foldl mentioned found

        Function argument result ->
            found |> mentioned argument |> mentioned result

        Unit ->
            found

        Tuple items ->
            items |> List.foldl mentioned found

        Record fields rest ->
            rest
                |> Maybe.map (\id -> Set.insert id found)
                |> Maybe.withDefault found
                |> (\before -> fields |> Dict.foldl (\_ item all -> mentioned item all) before)

        Poison _ ->
            found


{-| A function type's arguments and its result.
-}
split : Type -> ( List Type, Type )
split kind =
    splitAfter [] kind


splitAfter : List Type -> Type -> ( List Type, Type )
splitAfter before kind =
    case kind of
        Function argument result ->
            splitAfter (argument :: before) result

        _ ->
            ( List.reverse before, kind )


{-| For a type that has to be known and is not.
-}
unknown : String -> Type
unknown fault =
    Poison [ fault ]


{-| The type with these in place of its own variables.
-}
instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate parameters given =
    let
        known =
            List.map2 (\{ id } kind -> ( id, kind )) parameters given |> Dict.fromList
    in
    substitute (\number -> Dict.get number known |> Maybe.withDefault (Variable number))
