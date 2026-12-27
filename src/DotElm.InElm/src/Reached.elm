module Reached exposing (Reached, Use, inside)

{-| What the methods of a program need classes for, and what they use from outside.
-}

import Checked exposing (ModuleId, Type(..), TypeName, typeName)
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op)
import Flattening exposing (Layout)
import Naming exposing (Names)
import Set exposing (Set)


{-| `records` has the names of the fields of each record, and `labels` those that any record may have. `closures` are
the methods that are used as function values, and `known` has the types that get a number.
-}
type alias Reached =
    { records : Set (List String)
    , labels : Set String
    , types : Set TypeName
    , closures : Set Int
    , uses : Dict String Use
    , known : Naming.Known
    }


{-| The first place that uses something from outside.
-}
type alias Use =
    { home : ModuleId, owner : String, site : Int }


{-| `isOutside` says which types have a class already.
-}
inside : (TypeName -> Bool) -> Names -> Dict TypeName Layout -> List Method -> Reached
inside isOutside names types methods =
    let
        empty =
            { records = Set.empty
            , labels = Set.empty
            , types = Set.empty
            , closures = Set.empty
            , uses = Dict.empty
            , known = Dict.empty
            }

        all kinds found =
            kinds |> List.foldl one found

        one kind found =
            { found | known = Naming.noted names kind found.known } |> seen isOutside types kind

        keys =
            methods |> List.map (\method -> ( method.id, method.keys )) |> Dict.fromList

        -- What is given for the rest of an open record is no record of its own, so only whole types count.
        given : Int -> Given -> Reached -> Reached
        given id kinds =
            Dict.get id keys |> Maybe.withDefault [] |> List.map (Flat.substitute kinds) |> all

        visit method (Code kind site op) found =
            case op of
                Flat.Call id kinds _ ->
                    given id kinds found

                Flat.Value id kinds ->
                    given id kinds found

                Flat.Closure id kinds ->
                    given id kinds { found | closures = Set.insert id found.closures }

                Flat.External view kinds _ ->
                    if Dict.member view found.uses then
                        all (kind :: kinds) found

                    else
                        let
                            use =
                                { home = method.home, owner = method.owner, site = site }
                        in
                        all (kind :: kinds) { found | uses = Dict.insert view use found.uses }

                Flat.Case _ _ ->
                    all [ kind ] found

                Flat.Record _ ->
                    all [ kind ] found

                Flat.ListOf _ ->
                    all [ kind ] found

                _ ->
                    found

        reached method found =
            found
                |> all (method.result :: List.map .kind (method.captures ++ method.parameters) ++ method.keys)
                |> Flat.fold (visit method) method.body
    in
    methods |> List.foldl reached empty


seen : (TypeName -> Bool) -> Dict TypeName Layout -> Type -> Reached -> Reached
seen isOutside types kind found =
    let
        all kinds state =
            kinds |> List.foldl (seen isOutside types) state
    in
    case kind of
        Named name items ->
            let
                key =
                    typeName name
            in
            if isOutside key || Set.member key found.types then
                all items found

            else
                case Dict.get key types of
                    Just { info } ->
                        { found | types = Set.insert key found.types }
                            |> all (List.concatMap Tuple.second info.cases)
                            |> all items

                    Nothing ->
                        all items found

        Function argument result ->
            all [ argument, result ] found

        Tuple items ->
            all items found

        Record fields rest ->
            let
                names =
                    Dict.keys fields

                added =
                    if rest /= Nothing then
                        { found | labels = Set.union (Set.fromList names) found.labels }

                    else if Set.member names found.records then
                        found

                    else
                        { found
                            | records = Set.insert names found.records
                            , labels = Set.union (Set.fromList names) found.labels
                        }
            in
            all (Dict.values fields) added

        _ ->
            found
