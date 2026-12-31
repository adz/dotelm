module Proof.Opened.Placed exposing (Placed, inPlace)

{-| A function that is written in place, as `\item -> item.count >= 1`, has no name. When it is given to a function that
calls itself, the question to the solver needs one. What it is made of serves as its name, and the values that it takes
from around it become arguments. So a function that is written at two places, as in a `requires` and an `ensures`, is
one function.
-}

import Checked exposing (Type, TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Proof.Model
import Proof.Opened.Types exposing (Given, unique)
import Types


{-| `taken` are the names from around it, in the order in which `key` counts them.
-}
type alias Placed =
    { key : String, taken : List Int }


{-| `own` are the names that are bound inside, by what the key says for them, and `count` is how many there were.
-}
type alias Names =
    { own : Dict Int String, count : Int, taken : List Int }


type alias Definitions =
    Dict TypeName Definition


{-| `Nothing` when a function in it calls itself.
-}
inPlace : Definitions -> Given -> List Parameter -> Expr -> Maybe Placed
inPlace definitions given parameters body =
    lambda definitions given parameters body { own = Dict.empty, count = 0, taken = [] }
        |> Maybe.map (\( key, names ) -> { key = key, taken = List.reverse names.taken })


type alias Writing =
    Names -> Maybe ( String, Names )


plain : String -> Writing
plain text names =
    Just ( text, names )


inOrder : String -> List Writing -> Writing
inOrder word parts names =
    let
        step part =
            Maybe.andThen
                (\( done, before ) ->
                    part before |> Maybe.map (\( one, after ) -> ( one :: done, after ))
                )
    in
    List.foldl step (Just ( [], names )) parts
        |> Maybe.map
            (\( done, after ) -> ( word ++ "(" ++ String.join "," (List.reverse done) ++ ")", after ))


typeOf : Given -> Type -> String
typeOf given kind =
    substituted given kind |> Proof.Model.typeKey


substituted : Given -> Type -> Type
substituted given =
    Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Checked.Variable id))


typesOf : Given -> List Type -> String
typesOf given kinds =
    "<" ++ String.join "," (List.map (typeOf given) kinds) ++ ">"


{-| With its length, so that nothing in it can be taken for what follows.
-}
quoted : String -> String
quoted text =
    String.fromInt (String.length text) ++ ":" ++ text


bind : List Int -> Names -> Names
bind locals names =
    let
        step local before =
            { before
                | own = Dict.insert local ("own" ++ String.fromInt before.count) before.own
                , count = before.count + 1
            }
    in
    List.foldl step names locals


name : Int -> Writing
name local names =
    case Dict.get local names.own of
        Just known ->
            Just ( known, names )

        Nothing ->
            let
                known =
                    List.reverse names.taken
                        |> List.indexedMap Tuple.pair
                        |> List.filter (Tuple.second >> (==) local)
                        |> List.head
            in
            case known of
                Just ( number, _ ) ->
                    Just ( "taken" ++ String.fromInt number, names )

                Nothing ->
                    Just
                        ( "taken" ++ String.fromInt (List.length names.taken)
                        , { names | taken = local :: names.taken }
                        )


lambda : Definitions -> Given -> List Parameter -> Expr -> Writing
lambda definitions given parameters body names =
    bind (List.map .local parameters) names
        |> inOrder ("\\" ++ typesOf given (List.map .kind parameters)) [ expression definitions given body ]


expression : Definitions -> Given -> Expr -> Writing
expression definitions given (Expr kind _ form) =
    let
        each =
            List.map (expression definitions given)

        kindHere =
            typeOf given kind

        fields word =
            word ++ String.concat (List.map (Tuple.first >> quoted) (fieldsOf form))
    in
    case form of
        Constant constant ->
            plain (constantOf constant ++ ":" ++ kindHere)

        Local local types ->
            inOrder (typesOf given types) [ name local ]

        Global called types ->
            plain (unique called ++ typesOf given types)

        External view types ->
            plain (view ++ typesOf given types ++ ":" ++ kindHere)

        Constructor constructor types ->
            plain (caseOf constructor ++ typesOf given types ++ ":" ++ kindHere)

        Tuple items ->
            inOrder "tuple" (each items)

        ListOf items ->
            inOrder ("list:" ++ kindHere) (each items)

        Record found ->
            inOrder (fields "record") (each (List.map Tuple.second found))

        Update target found ->
            inOrder (fields "update") (each (target :: List.map Tuple.second found))

        Part target step ->
            inOrder ("part " ++ stepOf step) (each [ target ])

        Lambda parameters body ->
            lambda definitions given parameters body

        Apply head items ->
            inBody definitions given head items
                |> Maybe.withDefault (inOrder "call" (each (head :: items)))

        Negate item ->
            inOrder "negate" (each [ item ])

        If test (Expr _ _ (Constant (Bool True))) (Expr _ _ (Constant (Bool False))) ->
            expression definitions given test

        If test yes no ->
            inOrder "if" (each [ test, yes, no ])

        Let (Group True _) _ ->
            always Nothing

        Let (Group False bindings) body ->
            let
                bound (Binding local _ quantified value) names =
                    expression definitions given value names
                        |> Maybe.map
                            (\( text, after ) ->
                                ( String.join " " (List.map (.id >> String.fromInt) quantified) ++ "=" ++ text
                                , bind [ local ] after
                                )
                            )
            in
            inOrder "let" (List.map bound bindings ++ each [ body ])

        Match subject tree branches ->
            let
                branch (Branch parameters body) =
                    lambda definitions given parameters body
            in
            inOrder ("match " ++ treeOf given tree) (each [ subject ] ++ List.map branch branches)

        Impossible fault ->
            plain ("impossible " ++ quoted fault)


{-| What a function requires has a name of its own for each function. Two that require the same are one here, so this
writes what it says. A function that is called where it is written is its body too. Only names are given to it, because
anything else could fault where it is not used.
-}
inBody : Definitions -> Given -> Expr -> List Expr -> Maybe Writing
inBody definitions given head items =
    let
        locals =
            List.filterMap localOf items

        bodyOf ofBody parameters body =
            if List.length locals == List.length items && List.length items == List.length parameters then
                Just (written (List.map .local parameters) locals (expression definitions ofBody body))

            else
                Nothing
    in
    case head of
        Expr _ _ (Lambda parameters body) ->
            bodyOf given parameters body

        Expr _ _ (Global called types) ->
            case Dict.get (typeName called) definitions |> Maybe.map (\found -> ( found.quantified, found.body )) of
                Just ( quantified, Expr _ _ (Lambda parameters body) ) ->
                    let
                        kinds =
                            List.map2 (\{ id } kind -> ( id, substituted given kind )) quantified types
                                |> Dict.fromList
                    in
                    if String.startsWith "$requires/" called.name then
                        bodyOf kinds parameters body

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


localOf : Expr -> Maybe Int
localOf (Expr _ _ form) =
    case form of
        Local local [] ->
            Just local

        _ ->
            Nothing


{-| The body of a function, with the names that it is given for its own.
-}
written : List Int -> List Int -> Writing -> Writing
written parameters locals body names =
    let
        step ( parameter, local ) ( own, before ) =
            name local before
                |> Maybe.map (\( known, after ) -> ( Dict.insert parameter known own, after ))
                |> Maybe.withDefault ( own, before )

        ( ownOfBody, afterNames ) =
            List.map2 Tuple.pair parameters locals
                |> List.foldl step ( Dict.empty, names )
    in
    body { afterNames | own = Dict.union ownOfBody afterNames.own }
        |> Maybe.map (Tuple.mapSecond (\after -> { after | own = names.own }))


fieldsOf : Form -> List ( String, Expr )
fieldsOf form =
    case form of
        Record found ->
            found

        Update _ found ->
            found

        _ ->
            []


constantOf : Constant -> String
constantOf constant =
    case constant of
        Number text ->
            "number" ++ quoted text

        Bool isTrue ->
            if isTrue then
                "true"

            else
                "false"

        Char text ->
            "char" ++ quoted text

        Text text ->
            "text" ++ quoted text

        Unit ->
            "unit"


caseOf : Case -> String
caseOf { owner, index } =
    unique owner ++ "#" ++ String.fromInt index


stepOf : Step -> String
stepOf step =
    case step of
        Item index ->
            "item" ++ String.fromInt index

        Head ->
            "head"

        Tail ->
            "tail"

        Argument constructor index ->
            caseOf constructor ++ "." ++ String.fromInt index

        Label label ->
            "field" ++ quoted label


placeOf : Given -> Place -> String
placeOf given place =
    case place of
        SubjectPlace ->
            "it"

        PartPlace inner step kind ->
            placeOf given inner ++ "/" ++ stepOf step ++ ":" ++ typeOf given kind


testOf : Test -> String
testOf test =
    case test of
        CaseTest constructor ->
            caseOf constructor

        NilTest ->
            "nil"

        ConsTest ->
            "cons"

        ConstantTest constant ->
            constantOf constant


treeOf : Given -> Tree -> String
treeOf given tree =
    case tree of
        Leaf index places ->
            String.fromInt index ++ "[" ++ String.join "," (List.map (placeOf given) places) ++ "]"

        Switch place tests otherwise ->
            let
                one ( test, next ) =
                    testOf test ++ "->" ++ treeOf given next
            in
            placeOf given place
                ++ "{"
                ++ String.join "," (List.map one tests)
                ++ "|"
                ++ (otherwise |> Maybe.map (treeOf given) |> Maybe.withDefault "")
                ++ "}"

        Stuck fault ->
            "stuck" ++ quoted fault
