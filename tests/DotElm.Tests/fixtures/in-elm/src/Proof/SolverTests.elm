module Proof.SolverTests exposing (all)

import Array
import Dict
import Proof.Scalar as Scalar
import Proof.Solver as Solver
import Proof.Terms as Terms exposing (Term(..), Terms, UseKind(..), none)


all : List ( String, Bool )
all =
    [ ( "conjoin with truth and falsehood", conjoinBasics )
    , ( "conjoin is idempotent and catches a contradiction", conjoinContradiction )
    , ( "disjoin simplifies and shares", disjoinBasics )
    , ( "xor simplifies and shares", xorBasics )
    , ( "negate remembers its opposite", negateOpposite )
    , ( "choices simplify booleans and keep integer ites", choiceBasics )
    , ( "add and subtract use zero shortcuts", arithmeticShortcuts )
    , ( "comparisons and equality simplify equal terms", comparisonBasics )
    , ( "multiply records its slow product", multiplySlow )
    , ( "divide truncates whole numbers and guards faults", divideBasics )
    , ( "remainder and modulo record their divisor", remainderBasics )
    , ( "fresh unknowns share one counter", freshBasics )
    , ( "input terms are named by slot", inputBasics )
    , ( "certainly follows path contradictions", certainlyBasics )
    , ( "assume keeps the order added", assumeBasics )
    , ( "isTooLarge follows the character bound", tooLargeBasics )
    , ( "counted work ends a question, and the clock only a solver that hangs", clockIsLast )
    ]


clockIsLast : Bool
clockIsLast =
    Solver.settings { milliseconds = 2000, asksTwice = True }
        == [ "(set-option :rlimit 8000000)", "(set-option :timeout 10000)" ]


steps : Terms -> List ( Bool, String )
steps terms =
    Array.toList terms.steps


conjoinBasics : Bool
conjoinBasics =
    let
        ( withTrue, _ ) =
            Scalar.conjoin Yes (Name "a") Terms.none

        ( withFalse, _ ) =
            Scalar.conjoin (Name "a") No Terms.none

        ( made, madeTerms ) =
            Scalar.conjoin (Name "a") (Name "b") Terms.none

        ( reversed, reversedTerms ) =
            Scalar.conjoin (Name "b") (Name "a") Terms.none
    in
    withTrue
        == Name "a"
        && withFalse
        == No
        && made
        == Name "s0"
        && reversed
        == Name "s0"
        && steps madeTerms
        == [ ( True, "(and a b)" ) ]
        && steps reversedTerms
        == [ ( True, "(and b a)" ) ]


conjoinContradiction : Bool
conjoinContradiction =
    let
        ( same, sameTerms ) =
            Scalar.conjoin (Name "a") (Name "a") Terms.none

        ( notA, notTerms ) =
            Scalar.negate (Name "a") Terms.none

        ( contradiction, contradictionTerms ) =
            Scalar.conjoin (Name "a") notA notTerms

        ( nested, nestedTerms ) =
            Scalar.conjoin (Name "a") (Name "b") Terms.none

        ( notNestedA, nestedNegated ) =
            Scalar.negate (Name "a") nestedTerms

        ( deeper, _ ) =
            Scalar.conjoin nested notNestedA nestedNegated
    in
    same
        == Name "a"
        && steps sameTerms
        == []
        && notA
        == Name "s0"
        && contradiction
        == No
        && steps contradictionTerms
        == [ ( True, "(not a)" ) ]
        && nested
        == Name "s0"
        && deeper
        == No
        && steps nestedNegated
        == [ ( True, "(and a b)" ), ( True, "(not a)" ) ]


disjoinBasics : Bool
disjoinBasics =
    let
        ( withTrue, _ ) =
            Scalar.disjoin Yes (Name "a") Terms.none

        ( withFalse, _ ) =
            Scalar.disjoin No (Name "a") Terms.none

        ( same, sameTerms ) =
            Scalar.disjoin (Name "a") (Name "a") Terms.none

        ( made, madeTerms ) =
            Scalar.disjoin (Name "a") (Name "b") Terms.none
    in
    withTrue
        == Yes
        && withFalse
        == Name "a"
        && same
        == Name "a"
        && steps sameTerms
        == []
        && made
        == Name "s0"
        && steps madeTerms
        == [ ( True, "(or a b)" ) ]


xorBasics : Bool
xorBasics =
    let
        ( same, _ ) =
            Scalar.exclusiveOr (Name "a") (Name "a") Terms.none

        ( withTrue, withTrueTerms ) =
            Scalar.exclusiveOr Yes (Name "a") Terms.none

        ( withFalse, _ ) =
            Scalar.exclusiveOr No (Name "a") Terms.none

        ( made, madeTerms ) =
            Scalar.exclusiveOr (Name "a") (Name "b") Terms.none
    in
    same
        == No
        && withTrue
        == Name "s0"
        && steps withTrueTerms
        == [ ( True, "(not a)" ) ]
        && withFalse
        == Name "a"
        && made
        == Name "s0"
        && steps madeTerms
        == [ ( True, "(xor a b)" ) ]


negateOpposite : Bool
negateOpposite =
    let
        ( notA, terms1 ) =
            Scalar.negate (Name "a") Terms.none

        ( againA, terms2 ) =
            Scalar.negate notA terms1

        ( oppositeText, _ ) =
            Scalar.negate Yes Terms.none
    in
    notA
        == Name "s0"
        && againA
        == Name "a"
        && steps terms2
        == [ ( True, "(not a)" ) ]
        && Dict.get "s0" terms1.opposites
        == Just "a"
        && Dict.get "a" terms1.opposites
        == Just "s0"
        && oppositeText
        == No


choiceBasics : Bool
choiceBasics =
    let
        ( same, sameTerms ) =
            Scalar.chooseBoolean (Name "a") (Name "b") (Name "b") Terms.none

        ( trueChoice, _ ) =
            Scalar.chooseBoolean Yes (Name "a") (Name "b") Terms.none

        ( falseChoice, _ ) =
            Scalar.chooseBoolean No (Name "a") (Name "b") Terms.none

        ( booleanChoice, booleanTerms ) =
            Scalar.chooseBoolean (Name "a") Yes No Terms.none

        ( negatedChoice, negatedTerms ) =
            Scalar.chooseBoolean (Name "a") No Yes Terms.none

        ( integerChoice, integerTerms ) =
            Scalar.chooseInteger (Name "a") Yes No Terms.none
    in
    same
        == Name "b"
        && steps sameTerms
        == []
        && trueChoice
        == Name "a"
        && falseChoice
        == Name "b"
        && booleanChoice
        == Name "a"
        && steps booleanTerms
        == []
        && negatedChoice
        == Name "s0"
        && steps negatedTerms
        == [ ( True, "(not a)" ) ]
        && integerChoice
        == Name "s0"
        && steps integerTerms
        == [ ( False, "(ite a true false)" ) ]


arithmeticShortcuts : Bool
arithmeticShortcuts =
    let
        ( added, addedTerms ) =
            Scalar.add (Whole "0") (Name "a") Terms.none

        ( addedOther, _ ) =
            Scalar.add (Name "a") (Whole "0") Terms.none

        ( subtracted, subtractedTerms ) =
            Scalar.subtract (Name "a") (Name "a") Terms.none

        ( minusZero, _ ) =
            Scalar.subtract (Name "a") (Whole "0") Terms.none

        ( sumPair, sumTerms ) =
            Scalar.add (Name "a") (Name "b") Terms.none

        ( sum, safe ) =
            sumPair

        ( notSafe, _ ) =
            Scalar.negate safe sumTerms
    in
    added
        == ( Name "a", Yes )
        && steps addedTerms
        == []
        && addedOther
        == ( Name "a", Yes )
        && subtracted
        == ( Whole "0", Yes )
        && steps subtractedTerms
        == []
        && minusZero
        == ( Name "a", Yes )
        && sum
        == Name "s0"
        && safe
        == Name "s2"
        && notSafe
        == Name "s1"
        && steps sumTerms
        == [ ( False, "(bvadd a b)" )
           , ( True, "(bvsaddo a b)" )
           , ( True, "(not s1)" )
           ]


comparisonBasics : Bool
comparisonBasics =
    let
        ( equal, equalTerms ) =
            Scalar.equalIntegers (Name "a") (Name "a") Terms.none

        ( equalDifferent, equalDifferentTerms ) =
            Scalar.equalIntegers (Name "a") (Name "b") Terms.none

        ( smaller, smallerTerms ) =
            Scalar.less (Name "a") (Name "a") Terms.none

        ( lessDifferent, lessDifferentTerms ) =
            Scalar.less (Name "a") (Name "b") Terms.none
    in
    equal
        == Yes
        && steps equalTerms
        == []
        && equalDifferent
        == Name "s0"
        && steps equalDifferentTerms
        == [ ( True, "(= a b)" ) ]
        && smaller
        == No
        && steps smallerTerms
        == []
        && lessDifferent
        == Name "s0"
        && steps lessDifferentTerms
        == [ ( True, "(bvslt a b)" ) ]


multiplySlow : Bool
multiplySlow =
    let
        ( zero, zeroTerms ) =
            Scalar.multiply (Whole "0") (Name "a") Terms.none

        ( one, oneTerms ) =
            Scalar.multiply (Name "a") (Whole "1") Terms.none

        ( productPair, productTerms ) =
            Scalar.multiply (Name "a") (Name "b") Terms.none

        ( product, safe ) =
            productPair
    in
    zero
        == ( Whole "0", Yes )
        && steps zeroTerms
        == []
        && one
        == ( Name "a", Yes )
        && steps oneTerms
        == []
        && product
        == Name "s0"
        && safe
        == Name "s2"
        && Dict.get "s0" productTerms.slow
        == Just { name = "s0", kind = Product "s1", left = "a", right = "b" }


divideBasics : Bool
divideBasics =
    let
        ( byZero, byZeroTerms ) =
            Scalar.divide (Name "a") (Whole "0") Terms.none

        ( byOne, byOneTerms ) =
            Scalar.divide (Name "a") (Whole "1") Terms.none

        ( whole, wholeTerms ) =
            Scalar.divide (Whole "-7") (Whole "2") Terms.none

        ( minimum, minimumTerms ) =
            Scalar.divide (Whole "-9223372036854775808") (Whole "-1") Terms.none

        ( quotient, safe ) =
            minimum
    in
    byZero
        == ( Whole "0", Yes )
        && steps byZeroTerms
        == []
        && byOne
        == ( Name "a", Yes )
        && steps byOneTerms
        == []
        && whole
        == ( Whole "-3", Yes )
        && steps wholeTerms
        == []
        && quotient
        == Name "s2"
        && safe
        == No
        && Dict.get "s0" minimumTerms.slow
        == Just
            { name = "s0"
            , kind = Quotient "s2"
            , left = "(bvneg (_ bv9223372036854775808 64))"
            , right = "(bvneg (_ bv1 64))"
            }


remainderBasics : Bool
remainderBasics =
    let
        ( byZero, byZeroTerms ) =
            Scalar.remainder (Whole "0") (Name "a") Terms.none

        ( byOne, oneTerms ) =
            Scalar.modulo (Whole "1") (Name "a") Terms.none

        ( whole, wholeTerms ) =
            Scalar.remainder (Whole "2") (Whole "7") Terms.none

        ( symbolic, symbolicTerms ) =
            Scalar.remainder (Name "d") (Name "n") Terms.none

        ( remainderResult, remainderSafe ) =
            symbolic
    in
    byZero
        == ( Whole "0", No )
        && steps byZeroTerms
        == []
        && byOne
        == ( Whole "0", Yes )
        && steps oneTerms
        == []
        && whole
        == ( Name "s0", Yes )
        && Dict.get "s0" wholeTerms.slow
        == Just
            { name = "s0"
            , kind = RemainderUse
            , left = "(_ bv7 64)"
            , right = "(_ bv2 64)"
            }
        && remainderResult
        == Name "s1"
        && remainderSafe
        == Name "s2"
        && Dict.get "s1" symbolicTerms.slow
        == Just { name = "s1", kind = RemainderUse, left = "n", right = "d" }


freshBasics : Bool
freshBasics =
    let
        ( first, terms1 ) =
            Scalar.freshBoolean Terms.none

        ( second, terms2 ) =
            Scalar.freshInteger terms1
    in
    first
        == Name "q1"
        && terms1.unknowns
        == 1
        && second
        == Name "p2"
        && terms2.unknowns
        == 2


inputBasics : Bool
inputBasics =
    Scalar.inputTerm 3
        == Name "v3"
        && Scalar.inputTerm 0
        == Name "v0"


certainlyBasics : Bool
certainlyBasics =
    let
        ( impossiblePath, impossibleTerms ) =
            Scalar.certainly No (Name "a") Terms.none

        ( knownCondition, _ ) =
            Scalar.certainly (Name "a") (Name "a") Terms.none

        ( unknownCondition, unknownTerms ) =
            Scalar.certainly Yes (Name "a") Terms.none
    in
    impossiblePath
        == Just False
        && steps impossibleTerms
        == []
        && knownCondition
        == Just True
        && unknownCondition
        == Nothing
        && steps unknownTerms
        == [ ( True, "(not a)" ) ]


assumeBasics : Bool
assumeBasics =
    let
        terms =
            Terms.none
                |> Scalar.assume (Name "a")
                |> Scalar.assume (Name "b")
    in
    terms.assumptions
        == [ Name "a", Name "b" ]


tooLargeBasics : Bool
tooLargeBasics =
    let
        atLimit =
            { none | characters = 1048576 }

        overLimit =
            { none | characters = 1048577 }
    in
    not (Scalar.isTooLarge none)
        && not (Scalar.isTooLarge atLimit)
        && Scalar.isTooLarge overLimit
