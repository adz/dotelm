module Proof.RulePlaces exposing
    ( Mark
    , Step(..)
    , below
    , constructorFields
    , flatten
    , kindOf
    , marksAt
    , marksOf
    , payload
    , pieces
    , pull
    , sameMark
    , splitAt
    , spread
    , timesReceived
    )

{-| Where in a type a rule is about a value: a mark is a rule with the way to it. A function has values that it gives
back and values that it receives, and for the second kind it is the caller that has to keep the rule.
-}

import Checked exposing (Rule(..), Type(..), VariableInfo)
import Core exposing (Expr(..), Form(..))
import Dict
import RecordRules


type Step
    = Argument Int
    | Field String
    | Item Int
    | Received
    | Returned


type alias Mark =
    { path : List Step, rule : Rule, number : Int, wanted : Bool }


payload : List Step -> Rule -> Int -> Mark
payload reversed rule number =
    case rule of
        InArgument index inner ->
            payload (Argument index :: reversed) inner number

        InField label inner ->
            payload (Field label :: reversed) inner number

        InItem index inner ->
            payload (Item index :: reversed) inner number

        InInput inner ->
            payload (Received :: reversed) inner number

        InOutput inner ->
            payload (Returned :: reversed) inner number

        _ ->
            { path = List.reverse reversed, rule = rule, number = number, wanted = True }


sameMark : Mark -> Mark -> Bool
sameMark first second =
    first.path == second.path && first.rule == second.rule && first.number == second.number


marksOf : List (List Rule) -> List Mark
marksOf takes =
    takes
        |> List.indexedMap (\index -> List.concatMap (marksAt (Received :: List.repeat index Returned)))
        |> List.concat


marksAt : List Step -> Rule -> List Mark
marksAt path rule =
    List.range 1 (RecordRules.meant "" rule).count |> List.map (payload path rule)


splitAt : Int -> Type -> ( List Type, Type )
splitAt count kind =
    case kind of
        Function input outputKind ->
            if count <= 0 then
                ( [], kind )

            else
                splitAt (count - 1) outputKind |> Tuple.mapFirst ((::) input)

        _ ->
            ( [], kind )


pull : List VariableInfo -> Type -> Mark -> Maybe ( Int, Mark )
pull variables kind mark =
    case kind of
        Variable id ->
            let
                isFree info =
                    info.id == id && info.constraint == Checked.Unconstrained && not info.recordOnly
            in
            if List.any isFree variables then
                Just ( id, mark )

            else
                Nothing

        _ ->
            case mark.path of
                first :: rest ->
                    pieces kind
                        |> List.filter (Tuple.first >> (==) first)
                        |> List.head
                        |> Maybe.andThen (\( _, part ) -> pull variables part { mark | path = rest })

                [] ->
                    Nothing


spread : Type -> ( Int, Mark ) -> List Mark
spread kind (( id, mark ) as assignment) =
    case kind of
        Variable found ->
            if found == id then
                [ mark ]

            else
                []

        _ ->
            pieces kind
                |> List.concatMap
                    (\( step, part ) -> spread part assignment |> List.map (\sub -> { sub | path = step :: sub.path }))


pieces : Type -> List ( Step, Type )
pieces kind =
    case kind of
        Named _ parts ->
            List.indexedMap (\index part -> ( Argument index, part )) parts

        Checked.Tuple parts ->
            List.indexedMap (\index part -> ( Item index, part )) parts

        Checked.Record fields _ ->
            -- The extra fields are unknown, but the declared fields can still carry the variable.
            Dict.toList fields |> List.map (Tuple.mapFirst Field)

        Function input outputKind ->
            [ ( Received, input ), ( Returned, outputKind ) ]

        _ ->
            []


below : Step -> List Mark -> List Mark
below step marks =
    marks
        |> List.filterMap
            (\mark ->
                case mark.path of
                    first :: rest ->
                        if first == step then
                            Just { mark | path = rest }

                        else
                            Nothing

                    [] ->
                        Nothing
            )


constructorFields : Core.TypeDefinition -> Int -> List Mark -> Maybe (List (List Mark))
constructorFields kind index marks =
    let
        variables =
            List.map (.id >> Variable) kind.parameters

        ( inside, generic ) =
            List.partition (\mark -> mark.rule == Inside kind.name && List.isEmpty mark.path) marks

        assignments =
            List.filterMap (pull kind.parameters (Named kind.name variables)) generic

        own =
            kind.partRules |> List.drop index |> List.head |> Maybe.withDefault [] |> List.concatMap (marksAt [])

        fields position part =
            let
                fromCase mark =
                    below (Item position) own
                        |> List.map (\found -> { found | wanted = mark.wanted })
            in
            List.concatMap fromCase inside ++ List.concatMap (spread part) assignments
    in
    if List.length assignments /= List.length generic then
        Nothing

    else
        kind.cases
            |> List.filter (Tuple.first >> .index >> (==) index)
            |> List.head
            |> Maybe.map (Tuple.second >> List.indexedMap fields)


flatten : Expr -> List Expr -> ( Expr, List Expr )
flatten ((Expr _ _ form) as value) arguments =
    case form of
        Apply head given ->
            flatten head (given ++ arguments)

        _ ->
            ( value, arguments )


kindOf : Expr -> Type
kindOf (Expr kind _ _) =
    kind


{-| How often the way to a value goes into what a function is given. Once is for those who call the function to keep.
-}
timesReceived : Mark -> Int
timesReceived mark =
    mark.path |> List.filter ((==) Received) |> List.length
