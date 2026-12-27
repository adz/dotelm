module Proof.InductionTests exposing (all)

{-| What the induction prover's facts, walks, lemmas and entry points give, including odd shapes.
-}

import Checked exposing (GlobalName, Type(..), TypeName, arrows, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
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
import Proof.Asking as Asking exposing (Asking(..))
import Proof.Induction as Induction exposing (Induction(..))
import Proof.Model as Model
import Set exposing (Set)


all : List ( String, Bool )
all =
    factsTests ++ walksTests ++ lemmaTests ++ suggestTests ++ entryTests


coreName : List String -> String -> GlobalName
coreName moduleName nameText =
    { home = { package = "elm/core@1.0.5", name = moduleName }, name = nameText }


intType : Type
intType =
    Named (coreName [ "Basics" ] "Int") []


boolType : Type
boolType =
    Named (coreName [ "Basics" ] "Bool") []


listOf : Type -> Type
listOf element =
    Named (coreName [ "List" ] "List") [ element ]


applicationName : String -> GlobalName
applicationName nameText =
    { home = { package = "app", name = [ "M" ] }, name = nameText }


boolComparison : String -> GlobalName
boolComparison nameText =
    coreName [ "Basics" ] nameText


parameter : Int -> String -> Type -> Parameter
parameter local nameText kind =
    { local = local, name = nameText, kind = kind }


exprKind : Expr -> Type
exprKind (Expr kind _ _) =
    kind


localExpr : Type -> Int -> Expr
localExpr kind local =
    Expr kind 0 (Local local [])


globalExpr : Type -> GlobalName -> Expr
globalExpr kind name =
    Expr kind 0 (Global name [])


callExpr : Type -> Expr -> List Expr -> Expr
callExpr kind head arguments =
    Expr kind 0 (Apply head arguments)


makeDefinition : String -> List Parameter -> Expr -> Definition
makeDefinition nameText parameters body =
    { name = applicationName nameText
    , quantified = []
    , body =
        Expr (arrows (List.map (\item -> item.kind) parameters) (exprKind body))
            0
            (Lambda parameters body)
    }


addCall : Expr -> Expr -> Expr
addCall left right =
    callExpr intType
        (globalExpr (Function intType (Function intType intType)) (boolComparison "add"))
        [ left, right ]


lessOrEqual : Expr -> Expr -> Expr
lessOrEqual left right =
    callExpr boolType
        (globalExpr (Function intType (Function intType boolType)) (boolComparison "le"))
        [ left, right ]


lessThan : Expr -> Expr -> Expr
lessThan left right =
    callExpr boolType
        (globalExpr (Function intType (Function intType boolType)) (boolComparison "lt"))
        [ left, right ]


listMatchTree : Tree
listMatchTree =
    Switch SubjectPlace
        [ ( NilTest, Leaf 0 [] )
        , ( ConsTest
          , Leaf 1
                [ PartPlace SubjectPlace Head intType
                , PartPlace SubjectPlace Tail (listOf intType)
                ]
          )
        ]
        Nothing



-- FACTS


belowDefinition : Definition
belowDefinition =
    let
        limit =
            parameter 0 "limit" intType

        items =
            parameter 1 "items" (listOf intType)

        element =
            parameter 2 "element" intType

        rest =
            parameter 3 "rest" (listOf intType)
    in
    makeDefinition "below"
        [ limit, items ]
        (Expr boolType
            0
            (Match (localExpr (listOf intType) 1)
                listMatchTree
                [ Branch [] (Expr boolType 0 (Constant (Bool True)))
                , Branch [ element, rest ]
                    (Expr boolType
                        0
                        (If (lessOrEqual (localExpr intType 0) (localExpr intType 2))
                            (callExpr boolType
                                (globalExpr (arrows [ intType, listOf intType ] boolType) (applicationName "below"))
                                [ localExpr intType 0, localExpr (listOf intType) 3 ]
                            )
                            (Expr boolType 0 (Constant (Bool False)))
                        )
                    )
                ]
            )
        )


nonRecursiveDefinition : Definition
nonRecursiveDefinition =
    makeDefinition "small"
        [ parameter 0 "value" intType ]
        (lessThan (localExpr intType 0) (Expr intType 0 (Constant (Number "10"))))


zigzagDefinition : Definition
zigzagDefinition =
    let
        first =
            parameter 0 "first" intType

        second =
            parameter 1 "second" intType

        outerBinder =
            parameter 2 "outer" intType

        innerBinder =
            parameter 3 "inner" intType

        targetCall arguments =
            callExpr boolType
                (globalExpr (arrows [ intType, intType ] boolType) (applicationName "zigzag"))
                arguments

        constantLeaf =
            Switch SubjectPlace
                [ ( ConstantTest (Number "0"), Leaf 0 [ SubjectPlace ] ) ]
                Nothing
    in
    makeDefinition "zigzag"
        [ first, second ]
        (Expr boolType
            0
            (If (lessOrEqual (localExpr intType 0) (localExpr intType 1))
                (Expr boolType
                    0
                    (Match (localExpr intType 0)
                        constantLeaf
                        [ Branch [ outerBinder ]
                            (targetCall [ localExpr intType 2, localExpr intType 1 ])
                        ]
                    )
                )
                (Expr boolType
                    0
                    (Match (localExpr intType 1)
                        constantLeaf
                        [ Branch [ innerBinder ]
                            (targetCall [ localExpr intType 0, localExpr intType 3 ])
                        ]
                    )
                )
            )
        )


badStepDefinition : Definition
badStepDefinition =
    let
        first =
            parameter 0 "first" intType

        second =
            parameter 1 "second" intType

        recursiveCall =
            callExpr boolType
                (globalExpr (arrows [ intType, intType ] boolType) (applicationName "badStep"))
                [ addCall (localExpr intType 0) (localExpr intType 1), localExpr intType 1 ]
    in
    makeDefinition "badStep"
        [ first, second ]
        (Expr boolType
            0
            (If (lessThan (localExpr intType 0) (localExpr intType 1))
                recursiveCall
                (Expr boolType 0 (Constant (Bool False)))
            )
        )


intRecursiveDefinition : Definition
intRecursiveDefinition =
    let
        value =
            parameter 0 "value" intType

        recursiveCall =
            callExpr intType
                (globalExpr (arrows [ intType ] intType) (applicationName "deeper"))
                [ localExpr intType 0 ]
    in
    makeDefinition "deeper" [ value ] recursiveCall


factsTests : List ( String, Bool )
factsTests =
    let
        definitions =
            Dict.fromList
                [ ( typeName (applicationName "below"), belowDefinition )
                , ( typeName (applicationName "small"), nonRecursiveDefinition )
                , ( typeName (applicationName "zigzag"), zigzagDefinition )
                , ( typeName (applicationName "badStep"), badStepDefinition )
                , ( typeName (applicationName "deeper"), intRecursiveDefinition )
                ]
    in
    [ ( "facts keeps a recursive predicate that shrinks one parameter"
      , Set.member (typeName (applicationName "below")) (Induction.facts definitions)
      )
    , ( "facts leaves out a predicate that does not call itself"
      , not (Set.member (typeName (applicationName "small")) (Induction.facts definitions))
      )
    , ( "facts leaves out a predicate whose calls shrink different arguments"
      , not (Set.member (typeName (applicationName "zigzag")) (Induction.facts definitions))
      )
    , ( "facts leaves out a predicate that calls itself on a compound argument"
      , not (Set.member (typeName (applicationName "badStep")) (Induction.facts definitions))
      )
    , ( "facts leaves out a recursive function that does not return Bool"
      , not (Set.member (typeName (applicationName "deeper")) (Induction.facts definitions))
      )
    ]



-- WALKS


countDefinition : Definition
countDefinition =
    let
        items =
            parameter 0 "items" (listOf intType)

        element =
            parameter 1 "element" intType

        rest =
            parameter 2 "rest" (listOf intType)
    in
    makeDefinition "count"
        [ items ]
        (Expr intType
            0
            (Match (localExpr (listOf intType) 0)
                listMatchTree
                [ Branch [] (Expr intType 0 (Constant (Number "0")))
                , Branch [ element, rest ]
                    (callExpr intType
                        (globalExpr (arrows [ listOf intType ] intType) (applicationName "count"))
                        [ localExpr (listOf intType) 2 ]
                    )
                ]
            )
        )


negatedCountDefinition : Definition
negatedCountDefinition =
    let
        items =
            parameter 0 "items" (listOf intType)

        element =
            parameter 1 "element" intType

        rest =
            parameter 2 "rest" (listOf intType)
    in
    makeDefinition "negatedCount"
        [ items ]
        (Expr intType
            0
            (Match (localExpr (listOf intType) 0)
                listMatchTree
                [ Branch [] (Expr intType 0 (Constant (Number "0")))
                , Branch [ element, rest ]
                    (Expr intType
                        0
                        (Negate
                            (callExpr intType
                                (globalExpr (arrows [ listOf intType ] intType) (applicationName "negatedCount"))
                                [ localExpr (listOf intType) 2 ]
                            )
                        )
                    )
                ]
            )
        )


wholeListRecursionDefinition : Definition
wholeListRecursionDefinition =
    let
        items =
            parameter 0 "items" (listOf intType)

        element =
            parameter 1 "element" intType

        rest =
            parameter 2 "rest" (listOf intType)
    in
    makeDefinition "wholeListRecursion"
        [ items ]
        (Expr intType
            0
            (Match (localExpr (listOf intType) 0)
                listMatchTree
                [ Branch [] (Expr intType 0 (Constant (Number "0")))
                , Branch [ element, rest ]
                    (callExpr intType
                        (globalExpr (arrows [ listOf intType ] intType) (applicationName "wholeListRecursion"))
                        [ localExpr (listOf intType) 0 ]
                    )
                ]
            )
        )


twoPartsDefinition : Definition
twoPartsDefinition =
    let
        first =
            parameter 0 "first" (listOf intType)

        second =
            parameter 1 "second" (listOf intType)

        firstElement =
            parameter 2 "firstElement" intType

        firstRest =
            parameter 3 "firstRest" (listOf intType)

        secondElement =
            parameter 4 "secondElement" intType

        secondRest =
            parameter 5 "secondRest" (listOf intType)

        targetCall arguments =
            callExpr boolType
                (globalExpr (arrows [ listOf intType, listOf intType ] boolType) (applicationName "twoParts"))
                arguments
    in
    makeDefinition "twoParts"
        [ first, second ]
        (Expr boolType
            0
            (Match (localExpr (listOf intType) 0)
                listMatchTree
                [ Branch [] (Expr boolType 0 (Constant (Bool False)))
                , Branch [ firstElement, firstRest ]
                    (Expr boolType
                        0
                        (Match (localExpr (listOf intType) 1)
                            listMatchTree
                            [ Branch [] (Expr boolType 0 (Constant (Bool False)))
                            , Branch [ secondElement, secondRest ]
                                (Expr boolType
                                    0
                                    (If (lessOrEqual (localExpr intType 2) (localExpr intType 4))
                                        (targetCall
                                            [ localExpr (listOf intType) 3
                                            , localExpr (listOf intType) 1
                                            ]
                                        )
                                        (targetCall
                                            [ localExpr (listOf intType) 0
                                            , localExpr (listOf intType) 5
                                            ]
                                        )
                                    )
                                )
                            ]
                        )
                    )
                ]
            )
        )


usedAsValueDefinition : Definition
usedAsValueDefinition =
    let
        items =
            parameter 0 "items" (listOf intType)
    in
    makeDefinition "usedAsValue"
        [ items ]
        (Expr boolType
            0
            (If (Expr boolType 0 (Constant (Bool True)))
                (globalExpr (arrows [ listOf intType ] boolType) (applicationName "usedAsValue"))
                (Expr boolType 0 (Constant (Bool False)))
            )
        )


walkOf : Dict TypeName Definition -> String -> Maybe Model.Walk
walkOf definitions nameText =
    Dict.get (typeName (applicationName nameText)) (Induction.walks definitions)


walksTests : List ( String, Bool )
walksTests =
    let
        definitions =
            Dict.fromList
                [ ( typeName (applicationName "count"), countDefinition )
                , ( typeName (applicationName "negatedCount"), negatedCountDefinition )
                , ( typeName (applicationName "wholeListRecursion"), wholeListRecursionDefinition )
                , ( typeName (applicationName "twoParts"), twoPartsDefinition )
                , ( typeName (applicationName "usedAsValue"), usedAsValueDefinition )
                ]
    in
    [ ( "walks finds a total walk down the first argument"
      , walkOf definitions "count" == Just { argument = 0, isTotal = True }
      )
    , ( "walks marks a walk that uses a negation as not total"
      , walkOf definitions "negatedCount" == Just { argument = 0, isTotal = False }
      )
    , ( "walks leaves out a call on the whole argument"
      , walkOf definitions "wholeListRecursion" == Nothing
      )
    , ( "walks leaves out calls that shrink different arguments"
      , walkOf definitions "twoParts" == Nothing
      )
    , ( "walks leaves out a function that uses itself as a value"
      , walkOf definitions "usedAsValue" == Nothing
      )
    ]



-- LEMMAS


positivePredicate : Definition
positivePredicate =
    let
        bound =
            parameter 0 "bound" intType

        value =
            parameter 1 "value" intType

        next =
            parameter 2 "next" intType

        tree =
            Switch SubjectPlace
                [ ( ConstantTest (Number "0"), Leaf 0 [ SubjectPlace ] ) ]
                Nothing

        recursiveCall =
            callExpr boolType
                (globalExpr (arrows [ intType, intType ] boolType) (applicationName "positive"))
                [ localExpr intType 0, localExpr intType 2 ]
    in
    makeDefinition "positive"
        [ bound, value ]
        (Expr boolType
            0
            (Match (localExpr intType 1)
                tree
                [ Branch [ next ] recursiveCall ]
            )
        )


identityTarget : Definition
identityTarget =
    makeDefinition "identity"
        [ parameter 0 "value" intType ]
        (localExpr intType 0)


fixedTarget : Definition
fixedTarget =
    let
        value =
            parameter 5 "value" intType
    in
    makeDefinition "fixedTarget"
        [ value ]
        (localExpr intType 5)


checkDefinition : Definition
checkDefinition =
    let
        input =
            parameter 0 "input" intType

        result =
            Binding 3900000
                "result"
                []
                (callExpr intType
                    (globalExpr (arrows [ intType ] intType) (applicationName "identity"))
                    [ localExpr intType 0 ]
                )

        ensures =
            callExpr boolType
                (globalExpr (arrows [ intType, intType ] boolType) (applicationName "positive"))
                [ Expr intType 0 (Constant (Number "0"))
                , localExpr intType 3900000
                ]

        body =
            Expr boolType
                0
                (If (Expr boolType 0 (Constant (Bool True)))
                    (Expr boolType 0 (Let (Group False [ result ]) ensures))
                    (Expr boolType 0 (Constant (Bool True)))
                )
    in
    makeDefinition "check" [ input ] body


lemmaCheckDefinition : Definition
lemmaCheckDefinition =
    let
        bound =
            parameter 0 "bound" intType

        value =
            parameter 1 "value" intType

        result =
            Binding 3900000
                "result"
                []
                (callExpr intType
                    (globalExpr (arrows [ intType ] intType) (applicationName "fixedTarget"))
                    [ localExpr intType 1 ]
                )

        ensures =
            callExpr boolType
                (globalExpr (arrows [ intType, intType ] boolType) (applicationName "positive"))
                [ localExpr intType 0
                , localExpr intType 3900000
                ]

        body =
            Expr boolType
                0
                (If (Expr boolType 0 (Constant (Bool True)))
                    (Expr boolType 0 (Let (Group False [ result ]) ensures))
                    (Expr boolType 0 (Constant (Bool True)))
                )
    in
    makeDefinition "lemmaCheck" [ bound, value ] body


lemmaWithoutPeel : Definition
lemmaWithoutPeel =
    makeDefinition "lemmaWithoutPeel"
        [ parameter 0 "value" intType ]
        (Expr intType 0 (Constant (Number "0")))


isLambdaExpr : Expr -> Bool
isLambdaExpr item =
    case item of
        Expr _ _ (Lambda _ _) ->
            True

        _ ->
            False


lemmaTests : List ( String, Bool )
lemmaTests =
    let
        definitions =
            Dict.fromList
                [ ( typeName (applicationName "positive"), positivePredicate )
                , ( typeName (applicationName "identity"), identityTarget )
                , ( typeName (applicationName "fixedTarget"), fixedTarget )
                , ( typeName (applicationName "check"), checkDefinition )
                , ( typeName (applicationName "lemmaCheck"), lemmaCheckDefinition )
                ]
    in
    let
        known =
            Induction.facts definitions

        found =
            Induction.lemma definitions known Nothing lemmaCheckDefinition
    in
    [ ( "lemma reads a proved check about a call with a fixed parameter"
      , case found of
            Just ( target, item ) ->
                target
                    == typeName (applicationName "fixedTarget")
                    && item.name
                    == applicationName "lemmaCheck"
                    && item.predicate
                    == applicationName "positive"
                    && item.resultAt
                    == 1
                    && item.fixedAt
                    == [ 0 ]
                    && item.order
                    == [ Model.FixedValue 0, Model.CallArgument 0 ]
                    && isLambdaExpr item.body

            Nothing ->
                False
      )
    , ( "lemma leaves out a check that cannot be peeled or calls the function on all parameters"
      , Induction.lemma definitions known Nothing lemmaWithoutPeel
            == Nothing
            && Induction.lemma definitions known Nothing checkDefinition
            == Nothing
      )
    ]



-- SUGGESTED LEMMAS


suggestTests : List ( String, Bool )
suggestTests =
    let
        definitions =
            Dict.fromList
                [ ( typeName (applicationName "positive"), positivePredicate )
                , ( typeName (applicationName "identity"), identityTarget )
                , ( typeName (applicationName "check"), checkDefinition )
                ]
    in
    let
        expected =
            "State what identity keeps as checks in checks/ (proved checks are used as lemmas), adding to each the "
                ++ "condition under which it holds, for example: "
                ++ "identityKeepsPositive bound value = not (positive bound value) || positive bound (M.identity value)"
    in
    [ ( "suggestLemmas writes the check for a recursive predicate at the result"
      , Induction.suggestLemmas definitions checkDefinition == Just expected
      )
    , ( "suggestLemmas gives nothing for a definition that is not an obligation"
      , Induction.suggestLemmas definitions lemmaWithoutPeel == Nothing
      )
    ]



-- ENTRY POINTS


entryTests : List ( String, Bool )
entryTests =
    let
        answerNothing : Asking (Maybe String) -> Bool
        answerNothing asking =
            case asking of
                Answered Nothing ->
                    True

                _ ->
                    False

        constantTrueDefinition =
            makeDefinition "always"
                [ parameter 0 "value" intType ]
                (Expr boolType 0 (Constant (Bool True)))

        definitions =
            Dict.fromList
                [ ( typeName (applicationName "always"), constantTrueDefinition ) ]

        context =
            Model.contextOf definitions

        effort =
            { milliseconds = 2000, asksTwice = True }
    in
    [ ( "prove gives nothing for a Bool function with no recursive calls"
      , answerNothing (Induction.prove effort context Nothing constantTrueDefinition)
      )
    , ( "proveByCases gives nothing when no argument needs cases"
      , answerNothing (Induction.proveByCases effort context constantTrueDefinition)
      )
    , ( "prove gives nothing for a function that does not return Bool"
      , answerNothing (Induction.prove effort context Nothing identityTarget)
      )
    ]
