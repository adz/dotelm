module Proof.Opened.PlainLists exposing (append, plain)

{-| Functions of elm/core's `List` as their documentation means them: one item, and then the rest. elm/core has them
four items at a time and with a counter, for speed, and no proof by induction goes through that. `PlainListsTests`
compares these with what runs.
-}

import Checked exposing (GlobalName, Type(..), arrows)
import Core
    exposing
        ( Branch(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Parameter
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Proof.Opened.Types exposing (boolType, intType)


coreName : String -> String -> GlobalName
coreName home name =
    { home = { package = "elm/core@1.0.5", name = [ home ] }, name = name }


{-| What `++` is between two lists.
-}
append : GlobalName
append =
    coreName "List" "append"


{-| The definition that a proof reads, which is mostly the one that is written.
-}
plain : Definition -> Definition
plain definition =
    let
        (Expr kind site form) =
            definition.body
    in
    case form of
        Lambda parameters (Expr result _ _) ->
            case bodyOf definition parameters result site of
                Just body ->
                    { definition | body = Expr kind site (Lambda parameters body) }

                Nothing ->
                    definition

        _ ->
            definition


bodyOf : Definition -> List Parameter -> Type -> Int -> Maybe Expr
bodyOf { name, quantified } parameters result site =
    let
        again =
            call result site name (quantified |> List.map (.id >> Variable)) (List.map .kind parameters)

        joined item first rest =
            call result site (coreName "List" "cons") [ item ] [ item, result ] [ first, rest ]

        empty =
            Expr result site (ListOf [])
    in
    case ( parameters, List.map .kind parameters ) of
        ( [ left, right ], [ Named _ [ item ], _ ] ) ->
            if name == append then
                (\first rest -> joined item first (again [ rest, written site right ]))
                    |> eachOf result site left item (written site right)
                    |> Just

            else
                Nothing

        ( [ count, list ], [ _, Named _ [ item ] ] ) ->
            if name == coreName "List" "take" then
                (\first rest -> joined item first (again [ oneLess site count, rest ]))
                    |> eachOf result site list item empty
                    |> If (onNumbers boolType site "le" count "0") empty
                    |> Expr result site
                    |> Just

            else
                Nothing

        ( [ step, start, list ], [ _, _, Named _ [ item ] ] ) ->
            if name == coreName "List" "foldr" then
                (\first rest ->
                    Expr result
                        site
                        (Apply (written site step) [ first, again [ written site step, written site start, rest ] ])
                )
                    |> eachOf result site list item (written site start)
                    |> Just

            else
                Nothing

        _ ->
            Nothing


call : Type -> Int -> GlobalName -> List Type -> List Type -> List Expr -> Expr
call result site name types parameters arguments =
    Expr result site (Apply (Expr (arrows parameters result) site (Global name types)) arguments)


written : Int -> Parameter -> Expr
written site { kind, local } =
    Expr kind site (Local local [])


onNumbers : Type -> Int -> String -> Parameter -> String -> Expr
onNumbers result site name parameter number =
    call result
        site
        (coreName "Basics" name)
        [ intType ]
        [ intType, intType ]
        [ written site parameter, Expr intType site (Constant (Number number)) ]


oneLess : Int -> Parameter -> Expr
oneLess site parameter =
    onNumbers intType site "sub" parameter "1"


{-| A match on a list: what an empty one gives, and what the first item and the rest give. The numbers of names are
only told apart inside one definition, which has three parameters at most.
-}
eachOf : Type -> Int -> Parameter -> Type -> Expr -> (Expr -> Expr -> Expr) -> Expr
eachOf result site list item whenEmpty whenMore =
    let
        first =
            { local = list.local + 10, name = "first", kind = item }

        rest =
            { local = list.local + 11, name = "rest", kind = list.kind }

        parts =
            [ PartPlace SubjectPlace Head item, PartPlace SubjectPlace Tail list.kind ]
    in
    Expr result
        site
        (Match (written site list)
            (Switch SubjectPlace [ ( NilTest, Leaf 0 [] ), ( ConsTest, Leaf 1 parts ) ] Nothing)
            [ Branch [] whenEmpty, Branch [ first, rest ] (whenMore (written site first) (written site rest)) ]
        )
