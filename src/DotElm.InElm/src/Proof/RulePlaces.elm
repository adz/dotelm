module Proof.RulePlaces exposing
    ( Mark
    , Step(..)
    , Taking
    , below
    , constructorFields
    , flatten
    , kindOf
    , marksAt
    , marksOf
    , payload
    , pieces
    , piecesOf
    , placesOf
    , pull
    , pullOf
    , sameMark
    , splitAt
    , spread
    , spreadOf
    , takingOf
    , timesReceived
    )

{-| Where in a type a rule is about a value: a mark is a rule with the way to it. A function has values that it gives
back and values that it receives, and for the second kind it is the caller that has to keep the rule.
-}

import Checked exposing (Rule(..), Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Expr(..), Form(..))
import Dict exposing (Dict)
import RecordRules
import Set exposing (Set)


{-| `Argument` is all that a value has to do with one argument of its type. `Taken` is only what the functions in it are
given of that, and how often the way there goes into what a function is given.
-}
type Step
    = Argument Int
    | Field String
    | Item Int
    | Received
    | Returned
    | Taken Int Int


{-| For each type the arguments that a function in it is given, as `item` is in

    type Codec item
        = Codec (Decoder item) (item -> Value)

-}
type alias Taking =
    Dict TypeName (Set ( Int, Int ))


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
pull =
    pullOf Dict.empty


{-| The variable that the way leads to, with what is left of the way.
-}
pullOf : Taking -> List VariableInfo -> Type -> Mark -> Maybe ( Int, Mark )
pullOf taking variables kind mark =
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
                    piecesOf taking kind
                        |> List.filter (Tuple.first >> (==) first)
                        |> List.head
                        |> Maybe.andThen (\( _, part ) -> pullOf taking variables part { mark | path = rest })

                [] ->
                    Nothing


spread : Type -> ( Int, Mark ) -> List Mark
spread =
    spreadOf Dict.empty


{-| Every way to the variable.
-}
spreadOf : Taking -> Type -> ( Int, Mark ) -> List Mark
spreadOf taking kind (( id, mark ) as assignment) =
    case kind of
        Variable found ->
            if found == id then
                [ mark ]

            else
                []

        _ ->
            piecesOf taking kind
                |> List.concatMap
                    (\( step, part ) ->
                        spreadOf taking part assignment |> List.map (\sub -> { sub | path = step :: sub.path })
                    )


{-| All parts, and what the functions in a hidden type are given.
-}
piecesOf : Taking -> Type -> List ( Step, Type )
piecesOf taking kind =
    pieces kind ++ taken taking kind


taken : Taking -> Type -> List ( Step, Type )
taken taking kind =
    case kind of
        Named name parts ->
            let
                ofPart ( index, times ) =
                    List.drop index parts |> List.head |> Maybe.map (Tuple.pair (Taken index times))
            in
            Dict.get (typeName name) taking |> Maybe.withDefault Set.empty |> Set.toList |> List.filterMap ofPart

        _ ->
            []


{-| Goes over the types until nothing new is found, as they can contain each other.
-}
takingOf : List Core.TypeDefinition -> Taking
takingOf types =
    let
        again before =
            let
                after =
                    types |> List.foldl (\one -> Dict.insert (typeName one.name) (inType before one)) before
            in
            if after == before then
                after

            else
                again after

        inType before { parameters, cases } =
            let
                index id =
                    parameters
                        |> List.indexedMap Tuple.pair
                        |> List.filter (Tuple.second >> .id >> (==) id)
                        |> List.map Tuple.first

                found ( id, times ) =
                    if times == 0 then
                        []

                    else
                        List.map (\one -> ( one, times )) (index id)
            in
            cases
                |> List.concatMap Tuple.second
                |> List.concatMap (variablesIn before 0)
                |> List.concatMap found
                |> Set.fromList
    in
    again Dict.empty


{-| Each variable, with how often the way to it goes into what a function is given. Above 3 only odd or even matters.
-}
variablesIn : Taking -> Int -> Type -> List ( Int, Int )
variablesIn taking times kind =
    case kind of
        Variable id ->
            [ ( id, times ) ]

        _ ->
            let
                within ( step, part ) =
                    variablesIn taking (few (times + received step)) part

                few number =
                    if number > 3 then
                        few (number - 2)

                    else
                        number
            in
            List.concatMap within (piecesOf taking kind)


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
    mark.path |> List.map received |> List.sum


received : Step -> Int
received step =
    case step of
        Received ->
            1

        Taken _ times ->
            times

        _ ->
            0


{-| Where the names of a branch come from in the value that is taken apart.
-}
placesOf : Int -> Core.Tree -> List Core.Place
placesOf wanted tree =
    case tree of
        Core.Leaf index places ->
            if index == wanted then
                places

            else
                []

        Core.Switch _ tests otherwise ->
            (List.map Tuple.second tests ++ (Maybe.map List.singleton otherwise |> Maybe.withDefault []))
                |> List.map (placesOf wanted)
                |> List.filter (not << List.isEmpty)
                |> List.head
                |> Maybe.withDefault []

        Core.Stuck _ ->
            []
