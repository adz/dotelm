module Specialised exposing (isClosed, run)

{-| Makes a version of a function that takes any record with certain fields, for each record that a finished program
gives it. A function without an annotation often is one.

.NET finds each field of such a record through an interface, and can only copy the record to change it. With the type
written in, neither is needed. Other generic functions stay as they are, as versions of those made programs larger and
none faster.

-}

import Checked exposing (Type(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op(..), substitute)
import Set exposing (Set)


{-| A function that calls itself with ever larger types would have versions without end.
-}
mostVersions : Int
mostVersions =
    40


{-| `versions` has those of each method, by the types it was made for. `waiting` has those without their code yet, the
newest first.
-}
type alias State =
    { versions : Dict Int (List ( List Type, Int ))
    , lastId : Int
    , waiting : List ( Method, Given )
    }


type alias Env =
    { methods : Dict Int Method, chosen : Set Int }


run : List Method -> List Method
run methods =
    let
        env =
            { methods = methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList
            , chosen = takingAnyRecord methods
            }

        write method ( done, state ) =
            if List.isEmpty method.keys then
                typed env Dict.empty method.body state
                    |> Tuple.mapFirst (\body -> { method | body = body } :: done)

            else
                ( method :: done, state )

        ( written, versions ) =
            methods
                |> List.foldl write
                    ( [], { versions = Dict.empty, lastId = List.foldl (.id >> max) 0 methods, waiting = [] } )
    in
    if Set.isEmpty env.chosen then
        methods

    else
        List.reverse (made env versions written)


{-| Writes the versions that wait, which can ask for more.
-}
made : Env -> State -> List Method -> List Method
made env state done =
    let
        write ( method, known ) ( more, after ) =
            typed env known method.body after |> Tuple.mapFirst (\body -> { method | body = body } :: more)
    in
    if List.isEmpty state.waiting then
        done

    else
        let
            ( more, next ) =
                List.reverse state.waiting |> List.foldl write ( done, { state | waiting = [] } )
        in
        made env next more


isClosed : Type -> Bool
isClosed kind =
    case kind of
        Variable _ ->
            False

        Checked.Record _ (Just _) ->
            False

        Checked.Record fields Nothing ->
            Dict.values fields |> List.all isClosed

        Named _ items ->
            List.all isClosed items

        Checked.Tuple items ->
            List.all isClosed items

        Function argument result ->
            isClosed argument && isClosed result

        Unit ->
            True

        Poison _ ->
            True


{-| The methods that take any record with certain fields, and the generic ones that lead to them: only a version of the
caller knows which record it is.
-}
takingAnyRecord : List Method -> Set Int
takingAnyRecord methods =
    let
        isOpen kind =
            case kind of
                Checked.Record _ (Just _) ->
                    True

                _ ->
                    False

        named (Code _ _ op) found =
            case op of
                Call id _ _ ->
                    Set.insert id found

                Closure id _ ->
                    Set.insert id found

                _ ->
                    found

        uses =
            methods
                |> List.filter (\method -> not (List.isEmpty method.keys))
                |> List.map (\method -> ( method.id, Flat.fold named method.body Set.empty ))

        leading found =
            let
                add ( id, used ) all =
                    if not (Set.member id all) && Set.foldl (\one -> (||) (Set.member one all)) False used then
                        Set.insert id all

                    else
                        all

                next =
                    uses |> List.foldl add found
            in
            if Set.size next == Set.size found then
                found

            else
                leading next
    in
    methods |> List.filter (.keys >> List.any isOpen) |> List.map .id |> Set.fromList |> leading


{-| The code with these types, and with versions of what it calls.
-}
typed : Env -> Given -> Code -> State -> ( Code, State )
typed env known code state =
    let
        (Code _ _ whole) =
            code

        part item ( items, before ) =
            typed env known item before |> Tuple.mapFirst (\one -> one :: items)

        ( parts, after ) =
            Flat.children code |> List.foldl part ( [], state )

        (Code kind site op) =
            if Dict.isEmpty known then
                code

            else
                Flat.retyped (substitute known) code

        with ( id, given ) build =
            Code kind site (build id given)
    in
    case whole of
        Call id given _ ->
            called env known id given after
                |> Tuple.mapFirst (\one -> with one (\to types -> Call to types (List.reverse parts)))

        Closure id given ->
            called env known id given after |> Tuple.mapFirst (\one -> with one Closure)

        Value id given ->
            called env known id given after |> Tuple.mapFirst (\one -> with one Value)

        _ ->
            ( if List.isEmpty parts then
                Code kind site op

              else
                Code kind site (op |> Flat.withChildren (List.reverse parts))
            , after
            )


{-| The version for these types, when all of them are known. A function inside another one has the types of that one
too, also when it gets no version itself.
-}
called : Env -> Given -> Int -> Given -> State -> ( ( Int, Given ), State )
called env known id given state =
    let
        inside =
            Dict.union (given |> Dict.map (\_ kind -> substitute known kind)) known

        chosen =
            if Set.member id env.chosen then
                Dict.get id env.methods

            else
                Nothing
    in
    case chosen of
        Just method ->
            let
                kinds =
                    method.keys |> List.map (substitute inside)

                versions =
                    Dict.get id state.versions |> Maybe.withDefault []
            in
            if List.isEmpty method.parameters || not (List.all isClosed kinds) then
                ( ( id, inside ), state )

            else
                case versions |> List.filter (Tuple.first >> (==) kinds) of
                    ( _, found ) :: _ ->
                        ( ( found, Dict.empty ), state )

                    [] ->
                        if List.length versions >= mostVersions then
                            ( ( id, inside ), state )

                        else
                            ( ( state.lastId + 1, Dict.empty ), state |> withVersion method inside kinds versions )

        Nothing ->
            ( ( id, inside ), state )


withVersion : Method -> Given -> List Type -> List ( List Type, Int ) -> State -> State
withVersion method known kinds versions state =
    let
        id =
            state.lastId + 1

        change =
            substitute known

        version =
            { method
                | id = id
                , name = method.name ++ "." ++ String.fromInt id
                , isTop = False
                , parameters = method.parameters |> List.map (Flat.retypedParameter change)
                , captures = method.captures |> List.map (Flat.retypedParameter change)
                , result = change method.result
                , keys = []
                , delayed = False
            }
    in
    { versions = state.versions |> Dict.insert method.id (( kinds, id ) :: versions)
    , lastId = id
    , waiting = ( version, known ) :: state.waiting
    }
