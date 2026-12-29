module Reached exposing (Reached, Use, has, inside)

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


{-| `isOutside` says which types have a class already. Each method is looked at alone, so that many can be at the same
time and what that takes in memory is given back after each.
-}
inside : (TypeName -> Bool) -> Names -> Dict TypeName Layout -> List Method -> Reached
inside isOutside names types methods =
    let
        keys =
            methods |> List.map (\method -> ( method.id, method.keys )) |> Dict.fromList
    in
    methods
        |> List.map (inMethod isOutside names keys)
        -- `foldl` would be made one loop with the `map`, on one core and with nothing given back until its end.
        |> List.foldr joined empty
        |> withParts isOutside types


empty : Reached
empty =
    { records = Set.empty
    , labels = Set.empty
    , types = Set.empty
    , closures = Set.empty
    , uses = Dict.empty
    , known = Dict.empty
    }


{-| The second has all that come later, so it should be the larger one. Of two uses the first counts.
-}
joined : Reached -> Reached -> Reached
joined one all =
    { records = Set.foldl Set.insert all.records one.records
    , labels = Set.foldl Set.insert all.labels one.labels
    , types = Set.foldl Set.insert all.types one.types
    , closures = Set.foldl Set.insert all.closures one.closures
    , uses = Dict.union one.uses all.uses
    , known = Dict.foldl Dict.insert all.known one.known
    }


{-| Also what the types are made of that the methods use.
-}
withParts : (TypeName -> Bool) -> Dict TypeName Layout -> Reached -> Reached
withParts isOutside types =
    let
        partsOf key found =
            Dict.get key types
                |> Maybe.map (.info >> .cases >> List.concatMap Tuple.second)
                |> Maybe.withDefault []
                |> List.foldl (seen isOutside) found

        go before found =
            case Set.diff found.types before |> Set.toList of
                [] ->
                    found

                more ->
                    go found.types (List.foldl partsOf found more)
    in
    \start ->
        go Set.empty start
            |> (\found -> { found | types = Set.filter (\key -> Dict.member key types) found.types })


inMethod : (TypeName -> Bool) -> Names -> Dict Int (List Type) -> Method -> Reached
inMethod isOutside names keys method =
    let
        all kinds found =
            kinds |> List.foldl one found

        one kind found =
            { found | known = Naming.noted names kind found.known } |> seen isOutside kind

        -- What is given for the rest of an open record is no record of its own, so only whole types count.
        given : Int -> Given -> Reached -> Reached
        given id kinds =
            Dict.get id keys |> Maybe.withDefault [] |> List.map (Flat.substitute kinds) |> all

        visit (Code kind site op) found =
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
    in
    empty
        |> all (method.result :: List.map .kind (method.captures ++ method.parameters) ++ method.keys)
        |> Flat.fold visit method.body


{-| Whether there are classes for all that this type is made of. An open record has none of its own.
-}
has : (TypeName -> Bool) -> Reached -> Type -> Bool
has isOutside reached kind =
    let
        all =
            List.all (has isOutside reached)
    in
    case kind of
        Named name items ->
            (isOutside (typeName name) || Set.member (typeName name) reached.types) && all items

        Function argument result ->
            all [ argument, result ]

        Tuple items ->
            all items

        Record fields Nothing ->
            Set.member (Dict.keys fields) reached.records && all (Dict.values fields)

        Variable _ ->
            True

        Unit ->
            True

        _ ->
            False


{-| Of a type with a name only the name is noted, and not what it is made of.
-}
seen : (TypeName -> Bool) -> Type -> Reached -> Reached
seen isOutside kind found =
    let
        all kinds state =
            kinds |> List.foldl (seen isOutside) state
    in
    case kind of
        Named name items ->
            if isOutside (typeName name) then
                all items found

            else
                all items { found | types = Set.insert (typeName name) found.types }

        Function argument result ->
            all [ argument, result ] found

        Tuple items ->
            all items found

        Record fields rest ->
            let
                names =
                    Dict.keys fields

                labels =
                    List.foldl Set.insert found.labels names
            in
            if rest == Nothing then
                { found | records = Set.insert names found.records, labels = labels } |> all (Dict.values fields)

            else
                { found | labels = labels } |> all (Dict.values fields)

        _ ->
            found
