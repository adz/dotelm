module Proof.Opened.Placed exposing (Placed, inPlace)

{-| A function that is written in place, as `\item -> item.count >= 1`, has no name. When it is given to a function that
calls itself, the question to the solver needs one. What it is made of serves as its name, and the values that it takes
from around it become arguments. So a function that is written at two places, as in a `requires` and an `ensures`, is
one function.
-}

import Checked exposing (Type)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Constant(..)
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


{-| `own` are the names that are bound inside, by the numbers that the key has for them.
-}
type alias Names =
    { own : Dict Int Int, taken : List Int }


{-| `Nothing` when a function in it calls itself.
-}
inPlace : Given -> List Parameter -> Expr -> Maybe Placed
inPlace given parameters body =
    lambda given parameters body { own = Dict.empty, taken = [] }
        |> Maybe.map (\( key, names ) -> { key = key, taken = List.reverse names.taken })


type alias Writing =
    Names -> Maybe ( String, Names )


plain : String -> Writing
plain written names =
    Just ( written, names )


inOrder : String -> List Writing -> Writing
inOrder word parts names =
    let
        step part =
            Maybe.andThen
                (\( written, before ) ->
                    part before |> Maybe.map (\( one, after ) -> ( one :: written, after ))
                )
    in
    List.foldl step (Just ( [], names )) parts
        |> Maybe.map
            (\( written, after ) -> ( word ++ "(" ++ String.join "," (List.reverse written) ++ ")", after ))


typeOf : Given -> Type -> String
typeOf given kind =
    Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Checked.Variable id)) kind
        |> Proof.Model.typeKey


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
    { names | own = List.foldl (\local own -> Dict.insert local (Dict.size own) own) names.own locals }


name : Int -> Writing
name local names =
    case Dict.get local names.own of
        Just number ->
            Just ( "own" ++ String.fromInt number, names )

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


lambda : Given -> List Parameter -> Expr -> Writing
lambda given parameters body names =
    bind (List.map .local parameters) names
        |> inOrder ("\\" ++ typesOf given (List.map .kind parameters)) [ expression given body ]


expression : Given -> Expr -> Writing
expression given (Expr kind _ form) =
    let
        each =
            List.map (expression given)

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
            lambda given parameters body

        Apply head items ->
            inOrder "call" (each (head :: items))

        Negate item ->
            inOrder "negate" (each [ item ])

        If test yes no ->
            inOrder "if" (each [ test, yes, no ])

        Let (Group True _) _ ->
            always Nothing

        Let (Group False bindings) body ->
            let
                bound (Binding local _ quantified value) names =
                    expression given value names
                        |> Maybe.map
                            (\( written, after ) ->
                                ( String.join " " (List.map (.id >> String.fromInt) quantified) ++ "=" ++ written
                                , bind [ local ] after
                                )
                            )
            in
            inOrder "let" (List.map bound bindings ++ each [ body ])

        Match subject tree branches ->
            let
                branch (Branch parameters body) =
                    lambda given parameters body
            in
            inOrder ("match " ++ treeOf given tree) (each [ subject ] ++ List.map branch branches)

        Impossible fault ->
            plain ("impossible " ++ quoted fault)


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
