module Proof.Scalar exposing
    ( add
    , assume
    , certainly
    , chooseBoolean
    , chooseInteger
    , conjoin
    , disjoin
    , divide
    , equalIntegers
    , exclusiveOr
    , freshBoolean
    , freshInteger
    , inputTerm
    , isTooLarge
    , less
    , maximumTermCharacters
    , maximumTerms
    , modulo
    , multiply
    , negate
    , remainder
    , subtract
    )

{-| Numbers and truths that are not known yet. Each operation gives a term, and keeps the terms small: what is known
already is worked out here, and the same step is written only once.
-}

import Array
import Dict exposing (Dict)
import Proof.Terms exposing (Term(..), Terms, UseKind(..), textOf)
import Set exposing (Set)


maximumTermCharacters : Int
maximumTermCharacters =
    1048576


maximumTerms : Int
maximumTerms =
    20000


sharedKey : Bool -> String -> String
sharedKey isBoolean term =
    (if isBoolean then
        "b"

     else
        "i"
    )
        ++ term


termKey : Term -> String
termKey term =
    case term of
        Name name ->
            name

        Yes ->
            "true"

        No ->
            "false"

        Whole _ ->
            textOf term


{-| A step that is not there yet is given its name and text.
-}
share : Bool -> String -> Terms -> ( Term, Terms )
share isBoolean term terms =
    let
        key =
            sharedKey isBoolean term
    in
    case Dict.get key terms.shared of
        Just name ->
            ( Name name, terms )

        Nothing ->
            let
                characters =
                    terms.characters + String.length term

                counted =
                    { terms | characters = characters }
            in
            if characters > maximumTermCharacters || Array.length terms.steps >= maximumTerms then
                ( Name ("s" ++ String.fromInt (Array.length terms.steps)), counted )

            else
                let
                    name =
                        "s" ++ String.fromInt (Array.length terms.steps)
                in
                ( Name name
                , { counted
                    | steps = Array.push ( isBoolean, term ) terms.steps
                    , shared = Dict.insert key name terms.shared
                  }
                )


{-| Whether the generated script or its step count is over the bound.
-}
isTooLarge : Terms -> Bool
isTooLarge terms =
    terms.characters > maximumTermCharacters || Array.length terms.steps >= maximumTerms


negate : Term -> Terms -> ( Term, Terms )
negate term terms =
    case term of
        Yes ->
            ( No, terms )

        No ->
            ( Yes, terms )

        _ ->
            let
                key =
                    termKey term
            in
            case Dict.get key terms.opposites of
                Just opposite ->
                    ( Name opposite, terms )

                Nothing ->
                    let
                        ( result, shared ) =
                            share True ("(not " ++ textOf term ++ ")") terms

                        resultKey =
                            termKey result
                    in
                    ( result
                    , { shared
                        | opposites =
                            shared.opposites
                                |> Dict.insert resultKey key
                                |> Dict.insert key resultKey
                      }
                    )


conjoin : Term -> Term -> Terms -> ( Term, Terms )
conjoin left right terms =
    case ( left, right ) of
        ( No, _ ) ->
            ( No, terms )

        ( _, No ) ->
            ( No, terms )

        ( Yes, other ) ->
            ( other, terms )

        ( other, Yes ) ->
            ( other, terms )

        _ ->
            if left == right then
                ( left, terms )

            else
                let
                    parts term =
                        case Dict.get (termKey term) terms.conjuncts of
                            Just found ->
                                found

                            Nothing ->
                                Set.singleton (termKey term)

                    items =
                        Set.union (parts left) (parts right)

                    hasContradiction =
                        items
                            |> Set.toList
                            |> List.any
                                (\item ->
                                    case Dict.get item terms.opposites of
                                        Just inverse ->
                                            Set.member inverse items

                                        Nothing ->
                                            False
                                )
                in
                if hasContradiction then
                    ( No, terms )

                else
                    let
                        ( result, shared ) =
                            share True ("(and " ++ textOf left ++ " " ++ textOf right ++ ")") terms
                    in
                    ( result
                    , { shared
                        | conjuncts = Dict.insert (termKey result) items shared.conjuncts
                      }
                    )


disjoin : Term -> Term -> Terms -> ( Term, Terms )
disjoin left right terms =
    case ( left, right ) of
        ( Yes, _ ) ->
            ( Yes, terms )

        ( _, Yes ) ->
            ( Yes, terms )

        ( No, other ) ->
            ( other, terms )

        ( other, No ) ->
            ( other, terms )

        _ ->
            if left == right then
                ( left, terms )

            else
                share True ("(or " ++ textOf left ++ " " ++ textOf right ++ ")") terms


exclusiveOr : Term -> Term -> Terms -> ( Term, Terms )
exclusiveOr left right terms =
    if left == right then
        ( No, terms )

    else
        case ( left, right ) of
            ( Yes, other ) ->
                negate other terms

            ( other, Yes ) ->
                negate other terms

            ( No, other ) ->
                ( other, terms )

            ( other, No ) ->
                ( other, terms )

            _ ->
                share True ("(xor " ++ textOf left ++ " " ++ textOf right ++ ")") terms


chooseBoolean : Term -> Term -> Term -> Terms -> ( Term, Terms )
chooseBoolean condition whenTrue whenFalse terms =
    if whenTrue == whenFalse then
        ( whenTrue, terms )

    else
        case condition of
            Yes ->
                ( whenTrue, terms )

            No ->
                ( whenFalse, terms )

            _ ->
                case ( whenTrue, whenFalse ) of
                    ( Yes, No ) ->
                        ( condition, terms )

                    ( No, Yes ) ->
                        negate condition terms

                    _ ->
                        share True
                            ("(ite "
                                ++ textOf condition
                                ++ " "
                                ++ textOf whenTrue
                                ++ " "
                                ++ textOf whenFalse
                                ++ ")"
                            )
                            terms


chooseInteger : Term -> Term -> Term -> Terms -> ( Term, Terms )
chooseInteger condition whenTrue whenFalse terms =
    if whenTrue == whenFalse then
        ( whenTrue, terms )

    else
        case condition of
            Yes ->
                ( whenTrue, terms )

            No ->
                ( whenFalse, terms )

            _ ->
                share False
                    ("(ite "
                        ++ textOf condition
                        ++ " "
                        ++ textOf whenTrue
                        ++ " "
                        ++ textOf whenFalse
                        ++ ")"
                    )
                    terms


checkedArithmetic : String -> String -> Term -> Term -> Terms -> ( ( Term, Term ), Terms )
checkedArithmetic operation overflow left right terms =
    let
        ( result, sharedResult ) =
            share False ("(" ++ operation ++ " " ++ textOf left ++ " " ++ textOf right ++ ")") terms

        ( overflowTerm, sharedOverflow ) =
            share True ("(" ++ overflow ++ " " ++ textOf left ++ " " ++ textOf right ++ ")") sharedResult

        ( safe, safeTerms ) =
            negate overflowTerm sharedOverflow
    in
    ( ( result, safe ), safeTerms )


add : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
add left right terms =
    case ( left, right ) of
        ( Whole "0", other ) ->
            ( ( other, Yes ), terms )

        ( other, Whole "0" ) ->
            ( ( other, Yes ), terms )

        _ ->
            checkedArithmetic "bvadd" "bvsaddo" left right terms


subtract : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
subtract left right terms =
    if left == right then
        ( ( Whole "0", Yes ), terms )

    else
        case right of
            Whole "0" ->
                ( ( left, Yes ), terms )

            _ ->
                checkedArithmetic "bvsub" "bvssubo" left right terms


slowUse : String -> UseKind -> Term -> Term -> Term -> Terms -> Terms
slowUse name kind left right result terms =
    let
        used =
            { name = name
            , kind = kind
            , left = textOf left
            , right = textOf right
            }

        resultName =
            termKey result
    in
    { terms | slow = Dict.insert resultName used terms.slow }


multiply : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
multiply left right terms =
    case ( left, right ) of
        ( Whole "0", _ ) ->
            ( ( Whole "0", Yes ), terms )

        ( _, Whole "0" ) ->
            ( ( Whole "0", Yes ), terms )

        ( Whole "1", other ) ->
            ( ( other, Yes ), terms )

        ( other, Whole "1" ) ->
            ( ( other, Yes ), terms )

        _ ->
            let
                ( result, sharedResult ) =
                    share False ("(bvmul " ++ textOf left ++ " " ++ textOf right ++ ")") terms

                ( tooLarge, sharedLarge ) =
                    share True ("(bvsmulo " ++ textOf left ++ " " ++ textOf right ++ ")") sharedResult

                slowed =
                    slowUse (termKey result) (Product (textOf tooLarge)) left right result sharedLarge

                ( safe, safeTerms ) =
                    negate tooLarge slowed
            in
            ( ( result, safe ), safeTerms )


divide : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
divide left right terms =
    case ( left, right ) of
        ( _, Whole "0" ) ->
            ( ( Whole "0", Yes ), terms )

        ( other, Whole "1" ) ->
            ( ( other, Yes ), terms )

        ( Whole numberText, Whole divisorText ) ->
            case ( String.toInt numberText, String.toInt divisorText ) of
                ( Just number, Just divisor ) ->
                    if divisor == -1 then
                        symbolicDivide left right terms

                    else
                        ( ( Whole (String.fromInt (number // divisor)), Yes ), terms )

                _ ->
                    symbolicDivide left right terms

        _ ->
            symbolicDivide left right terms


symbolicDivide : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
symbolicDivide left right terms =
    let
        ( quotient, sharedQuotient ) =
            share False ("(bvsdiv " ++ textOf left ++ " " ++ textOf right ++ ")") terms

        ( byZero, termsZero ) =
            equalIntegers right (Whole "0") sharedQuotient

        ( minEq, termsMin ) =
            equalIntegers left (Whole "-9223372036854775808") termsZero

        ( minusOneEq, termsMinus ) =
            equalIntegers right (Whole "-1") termsMin

        ( faults, termsFaults ) =
            conjoin minEq minusOneEq termsMinus

        ( answer, termsAnswer ) =
            chooseInteger byZero (Whole "0") quotient termsFaults

        quotientName =
            termKey quotient

        slowed =
            { termsAnswer
                | slow =
                    Dict.insert quotientName
                        { name = quotientName
                        , kind = Quotient (textOf answer)
                        , left = textOf left
                        , right = textOf right
                        }
                        termsAnswer.slow
            }

        ( safe, safeTerms ) =
            negate faults slowed
    in
    ( ( answer, safe ), safeTerms )


remainderWith : UseKind -> String -> Term -> Term -> Terms -> ( ( Term, Term ), Terms )
remainderWith kind operation divisor numerator terms =
    case divisor of
        Whole "0" ->
            ( ( Whole "0", No ), terms )

        Whole "1" ->
            ( ( Whole "0", Yes ), terms )

        _ ->
            let
                ( isZero, termsZero ) =
                    case divisor of
                        Whole _ ->
                            ( No, terms )

                        _ ->
                            equalIntegers divisor (Whole "0") terms

                ( result, sharedResult ) =
                    share False ("(" ++ operation ++ " " ++ textOf numerator ++ " " ++ textOf divisor ++ ")") termsZero

                slowed =
                    slowUse (termKey result) kind numerator divisor result sharedResult

                ( safe, safeTerms ) =
                    negate isZero slowed
            in
            ( ( result, safe ), safeTerms )


remainder : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
remainder divisor numerator terms =
    remainderWith RemainderUse "bvsrem" divisor numerator terms


modulo : Term -> Term -> Terms -> ( ( Term, Term ), Terms )
modulo divisor numerator terms =
    remainderWith ModuloUse "bvsmod" divisor numerator terms


equalIntegers : Term -> Term -> Terms -> ( Term, Terms )
equalIntegers left right terms =
    if left == right then
        ( Yes, terms )

    else
        share True ("(= " ++ textOf left ++ " " ++ textOf right ++ ")") terms


less : Term -> Term -> Terms -> ( Term, Terms )
less left right terms =
    if left == right then
        ( No, terms )

    else
        share True ("(bvslt " ++ textOf left ++ " " ++ textOf right ++ ")") terms


fresh : String -> Terms -> ( Term, Terms )
fresh prefix terms =
    let
        number =
            terms.unknowns + 1
    in
    ( Name (prefix ++ String.fromInt number), { terms | unknowns = number } )


freshBoolean : Terms -> ( Term, Terms )
freshBoolean terms =
    fresh "q" terms


freshInteger : Terms -> ( Term, Terms )
freshInteger terms =
    fresh "p" terms


inputTerm : Int -> Term
inputTerm slot =
    Name ("v" ++ String.fromInt slot)


certainly : Term -> Term -> Terms -> ( Maybe Bool, Terms )
certainly path condition terms =
    let
        ( withCondition, termsCondition ) =
            conjoin path condition terms
    in
    case withCondition of
        No ->
            ( Just False, termsCondition )

        _ ->
            let
                ( withoutCondition, termsWithout ) =
                    negate condition termsCondition

                ( contradiction, termsContradiction ) =
                    conjoin path withoutCondition termsWithout
            in
            if contradiction == No then
                ( Just True, termsContradiction )

            else
                ( Nothing, termsContradiction )


assume : Term -> Terms -> Terms
assume term terms =
    { terms | assumptions = terms.assumptions ++ [ term ] }
