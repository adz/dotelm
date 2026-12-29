module Proof.Values exposing
    ( ForeignCall
    , LiteralValue(..)
    , State
    , Stop
    , Value(..)
    , Work
    , andThen
    , anyMayFault
    , anyOpened
    , arbitraryForeignValue
    , arbitraryValue
    , areIdentical
    , chooseValue
    , countWork
    , eachWork
    , equalValues
    , freshOpaque
    , freshOpaqueKnown
    , fromConstant
    , gets
    , identical
    , ignoreUnknown
    , impossiblePart
    , initial
    , inputTerm
    , instantiate
    , isStringType
    , isText
    , listAt
    , map
    , mapChoices
    , modify
    , notePathAsImpossible
    , opened
    , patternMatches
    , project
    , proverBug
    , pure
    , readPlace
    , replaceListAt
    , restrictValue
    , solverAdd
    , solverAnd
    , solverAssume
    , solverCertainly
    , solverChooseBoolean
    , solverChooseInteger
    , solverDivide
    , solverEqualIntegers
    , solverExclusiveOr
    , solverFreshBoolean
    , solverFreshInteger
    , solverLess
    , solverModulo
    , solverMultiply
    , solverNegate
    , solverOr
    , solverRemainder
    , solverSubtract
    , under
    , unknown
    , unknownList
    , withFinally
    )

{-| Values that a proof works out, their equality, and the state of one translation.
-}

import Array exposing (Array)
import Checked exposing (GlobalName, Type, TypeName, VariableInfo, typeName)
import Core
import Dict exposing (Dict)
import Proof.Model as Model exposing (Context, Reason(..))
import Proof.Scalar as Scalar
import Proof.Terms as Terms exposing (Term(..), Terms)
import Set exposing (Set)
import TypeText
import Types


maximumWork : Int
maximumWork =
    20000


maximumDepth : Int
maximumDepth =
    128


maximumCompared : Int
maximumCompared =
    2000000


maximumTermCharacters : Int
maximumTermCharacters =
    1048576


maximumTerms : Int
maximumTerms =
    20000


type alias Stop =
    { name : GlobalName, site : Int, reason : Reason }


type alias ForeignCall =
    { view : String, path : Term, arguments : List Value, result : Value }


type alias State =
    { context : Context
    , root : Core.Definition
    , terms : Terms
    , currentPlace : ( GlobalName, Int )
    , workUsed : Int
    , evaluationDepth : Int
    , nextOpaque : Int
    , compared : Int
    , pathCondition : Term
    , contractsBeingOpened : Set TypeName
    , takenAsImpossible : Term
    , notFollowed : Maybe Stop
    , listsOf : Dict Int Type
    , openedLists : Dict Int Value
    , globalValues : Dict ( TypeName, List String ) ( Value, Term )
    , opaqueFaults : Dict Int Bool
    , produced : Dict Int ( GlobalName, List Value )
    , instantiating : Bool
    , evaluatedCalls : Array ( GlobalName, List Value, Value )
    , functionInputs : Int
    , foreignCalls : List ForeignCall
    , texts : Set Int
    , textTests : Dict ( Int, String ) Term
    , sameTexts : Dict ( Int, Int ) Term
    }


type alias Work value =
    State -> Result ( Stop, State ) ( value, State )


type LiteralValue
    = FloatValue String String
    | CharacterValue String
    | TextValue String


type Value
    = Number Term
    | Boolean Term
    | Unit
    | Product (List Value)
    | Record (Dict String Value)
    | Case Core.Case (List Value)
    | List (List Value)
    | Cons Value Value
    | Choice Term Value Value
    | Opaque Int
    | Literal LiteralValue
    | Function Int Bool (List Value -> Work ( Value, Term ))


initial : Context -> Core.Definition -> State
initial context root =
    let
        (Core.Expr _ bodySite _) =
            root.body
    in
    { context = context
    , root = root
    , terms = Terms.none
    , currentPlace = ( root.name, bodySite )
    , workUsed = 0
    , evaluationDepth = 0
    , nextOpaque = 0
    , compared = 0
    , pathCondition = Yes
    , contractsBeingOpened = Set.empty
    , takenAsImpossible = No
    , notFollowed = Nothing
    , listsOf = Dict.empty
    , openedLists = Dict.empty
    , globalValues = Dict.empty
    , opaqueFaults = Dict.empty
    , produced = Dict.empty
    , instantiating = False
    , evaluatedCalls = Array.empty
    , functionInputs = 0
    , foreignCalls = []
    , texts = Set.empty
    , textTests = Dict.empty
    , sameTexts = Dict.empty
    }



-- WORK


pure : value -> Work value
pure value state =
    Ok ( value, state )


andThen : (first -> Work second) -> Work first -> Work second
andThen next work state =
    case work state of
        Ok ( value, after ) ->
            next value after

        Err failure ->
            Err failure


map : (first -> second) -> Work first -> Work second
map change work =
    work |> andThen (\value -> pure (change value))


gets : (State -> value) -> Work value
gets read state =
    Ok ( read state, state )


modify : (State -> State) -> Work ()
modify change state =
    Ok ( (), change state )


atPlace : Reason -> State -> Stop
atPlace reason state =
    let
        ( name, site ) =
            state.currentPlace
    in
    { name = name, site = site, reason = reason }


unknown : String -> Work value
unknown detail state =
    Err ( atPlace (Unsupported detail) state, state )


proverBug : String -> Work value
proverBug detail state =
    Err ( atPlace (ProverBug ("symbolic translation failed: " ++ detail)) state, state )


countWork : Work ()
countWork state =
    let
        used =
            state.workUsed + 1

        after =
            { state | workUsed = used }
    in
    if used > maximumWork then
        Err ( atPlace (Unsupported "symbolic evaluation exceeds the 20000-step bound") after, after )

    else
        Ok ( (), after )


under : Term -> Work value -> Work value
under condition work state =
    let
        previousPath =
            state.pathCondition

        restore after =
            { after | pathCondition = previousPath }
    in
    case work { state | pathCondition = condition } of
        Ok ( value, after ) ->
            Ok ( value, restore after )

        Err ( stop, after ) ->
            Err ( stop, restore after )


withFinally : (State -> State) -> Work value -> Work value
withFinally restore work state =
    case work state of
        Ok ( value, after ) ->
            Ok ( value, restore after )

        Err ( stop, after ) ->
            Err ( stop, restore after )


ignoreUnknown : Work value -> Work (Maybe value)
ignoreUnknown work state =
    case work state of
        Ok ( value, after ) ->
            Ok ( Just value, after )

        Err ( stop, after ) ->
            case stop.reason of
                Unsupported _ ->
                    Ok ( Nothing, after )

                _ ->
                    Err ( stop, after )


eachWork : (item -> Work result) -> List item -> Work (List result)
eachWork step items state =
    case items of
        [] ->
            Ok ( [], state )

        item :: rest ->
            case step item state of
                Err failure ->
                    Err failure

                Ok ( result, after ) ->
                    case eachWork step rest after of
                        Err failure ->
                            Err failure

                        Ok ( results, final ) ->
                            Ok ( result :: results, final )


listAt : Int -> List item -> Maybe item
listAt index items =
    if index < 0 then
        Nothing

    else
        List.drop index items |> List.head


replaceListAt : Int -> item -> List item -> Maybe (List item)
replaceListAt index replacement items =
    if index < 0 then
        Nothing

    else
        case items of
            [] ->
                Nothing

            head :: rest ->
                if index == 0 then
                    Just (replacement :: rest)

                else
                    replaceListAt (index - 1) replacement rest |> Maybe.map ((::) head)



-- SCALAR ALGEBRA WITH TERMS THREADED


withTerms : (Terms -> ( value, Terms )) -> Work value
withTerms step state =
    let
        ( value, terms ) =
            step state.terms

        after =
            { state | terms = terms }
    in
    if Scalar.isTooLarge terms then
        Err ( atPlace (TermBudget maximumTermCharacters maximumTerms) after, after )

    else
        Ok ( value, after )


solverAnd : Term -> Term -> Work Term
solverAnd left right =
    withTerms (Scalar.conjoin left right)


solverOr : Term -> Term -> Work Term
solverOr left right =
    withTerms (Scalar.disjoin left right)


solverNegate : Term -> Work Term
solverNegate term =
    withTerms (Scalar.negate term)


solverExclusiveOr : Term -> Term -> Work Term
solverExclusiveOr left right =
    withTerms (Scalar.exclusiveOr left right)


solverChooseBoolean : Term -> Term -> Term -> Work Term
solverChooseBoolean condition whenTrue whenFalse =
    withTerms (Scalar.chooseBoolean condition whenTrue whenFalse)


solverChooseInteger : Term -> Term -> Term -> Work Term
solverChooseInteger condition whenTrue whenFalse =
    withTerms (Scalar.chooseInteger condition whenTrue whenFalse)


solverAdd : Term -> Term -> Work ( Term, Term )
solverAdd left right =
    withTerms (Scalar.add left right)


solverSubtract : Term -> Term -> Work ( Term, Term )
solverSubtract left right =
    withTerms (Scalar.subtract left right)


solverMultiply : Term -> Term -> Work ( Term, Term )
solverMultiply left right =
    withTerms (Scalar.multiply left right)


solverDivide : Term -> Term -> Work ( Term, Term )
solverDivide left right =
    withTerms (Scalar.divide left right)


solverRemainder : Term -> Term -> Work ( Term, Term )
solverRemainder divisor numerator =
    withTerms (Scalar.remainder divisor numerator)


solverModulo : Term -> Term -> Work ( Term, Term )
solverModulo divisor numerator =
    withTerms (Scalar.modulo divisor numerator)


solverEqualIntegers : Term -> Term -> Work Term
solverEqualIntegers left right =
    withTerms (Scalar.equalIntegers left right)


solverLess : Term -> Term -> Work Term
solverLess left right =
    withTerms (Scalar.less left right)


solverFreshBoolean : Work Term
solverFreshBoolean =
    withTerms Scalar.freshBoolean


solverFreshInteger : Work Term
solverFreshInteger =
    withTerms Scalar.freshInteger


inputTerm : Int -> Term
inputTerm =
    Scalar.inputTerm


solverCertainly : Term -> Term -> Work (Maybe Bool)
solverCertainly path condition =
    withTerms (Scalar.certainly path condition)


solverAssume : Term -> Work ()
solverAssume term =
    withTerms (\terms -> ( (), Scalar.assume term terms ))


freshOpaque : Work Value
freshOpaque state =
    let
        next =
            state.nextOpaque + 1
    in
    Ok ( Opaque next, { state | nextOpaque = next } )


{-| An opaque value made by a reviewed kernel function, with whether holding or running it can fault. A value not made
this way may be one that came in as an argument, of which nothing is known, so it is taken to fault.
-}
freshOpaqueKnown : Bool -> Work Value
freshOpaqueKnown faults state =
    let
        next =
            state.nextOpaque + 1
    in
    Ok ( Opaque next, { state | nextOpaque = next, opaqueFaults = Dict.insert next faults state.opaqueFaults } )


{-| Whether a value can fault when it is held or run. A function that is not total can; an opaque value can when the
function that made it says so, or when it was not made here at all. The parts of a value are looked into, and anything
unrecognised is taken to fault, which is the safe side.
-}
mayFault : Value -> Work Bool
mayFault value =
    case value of
        Function _ total _ ->
            pure (not total)

        Opaque identity ->
            gets
                (\state ->
                    if Dict.member identity state.opaqueFaults then
                        Dict.get identity state.opaqueFaults |> Maybe.withDefault True

                    else if Set.member identity state.texts then
                        False

                    else
                        True
                )

        Product items ->
            anyMayFault items

        Record fields ->
            anyMayFault (Dict.values fields)

        Case _ items ->
            anyMayFault items

        List items ->
            anyMayFault items

        Cons head tail ->
            mayFault head
                |> andThen
                    (\headFault ->
                        if headFault then
                            pure True

                        else
                            mayFault tail
                    )

        Choice _ yes no ->
            mayFault yes
                |> andThen
                    (\yesFault ->
                        if yesFault then
                            pure True

                        else
                            mayFault no
                    )

        Number _ ->
            pure False

        Boolean _ ->
            pure False

        Unit ->
            pure False

        Literal _ ->
            pure False


anyMayFault : List Value -> Work Bool
anyMayFault values =
    case values of
        [] ->
            pure False

        first :: rest ->
            mayFault first
                |> andThen
                    (\firstFault ->
                        if firstFault then
                            pure True

                        else
                            anyMayFault rest
                    )


unknownList : Type -> Work Value
unknownList item state =
    let
        next =
            state.nextOpaque + 1
    in
    Ok
        ( Opaque next
        , { state | nextOpaque = next, listsOf = Dict.insert next item state.listsOf }
        )



-- TYPES


isPrimitiveName : GlobalName -> Bool
isPrimitiveName name =
    TypeText.primitive name


isCoreType : String -> Type -> Bool
isCoreType wanted kind =
    case kind of
        Checked.Named name [] ->
            name.name == wanted && isPrimitiveName name

        _ ->
            False


isListType : GlobalName -> List Type -> Bool
isListType name arguments =
    name.name == "List" && isPrimitiveName name && List.length arguments == 1


isStringType : GlobalName -> Bool
isStringType name =
    name.name == "String" && isPrimitiveName name


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate variables arguments kind =
    if List.isEmpty variables then
        kind

    else
        let
            given =
                List.map2 (\variable argument -> ( variable.id, argument )) variables arguments
                    |> Dict.fromList
        in
        Types.substitute
            (\identity -> Dict.get identity given |> Maybe.withDefault (Checked.Variable identity))
            kind



-- LITERALS


isIntegerText : String -> Bool
isIntegerText text =
    let
        digits =
            if String.startsWith "-" text then
                String.dropLeft 1 text

            else
                text
    in
    digits /= "" && String.all Char.isDigit digits


canonicalInteger : String -> Maybe String
canonicalInteger text =
    let
        negative =
            String.startsWith "-" text

        digits =
            if negative then
                String.dropLeft 1 text

            else
                text

        magnitude =
            stripLeadingZeros digits |> orZero

        limit =
            if negative then
                "9223372036854775808"

            else
                "9223372036854775807"
    in
    if digits == "" || not (String.all Char.isDigit digits) then
        Nothing

    else if String.length magnitude < 19 || (String.length magnitude == 19 && magnitude <= limit) then
        if magnitude == "0" then
            Just "0"

        else
            Just
                ((if negative then
                    "-"

                  else
                    ""
                 )
                    ++ magnitude
                )

    else
        Nothing


stripLeadingZeros : String -> String
stripLeadingZeros digits =
    case String.uncons digits of
        Just ( '0', rest ) ->
            stripLeadingZeros rest

        Just _ ->
            digits

        Nothing ->
            ""


orZero : String -> String
orZero text =
    if text == "" then
        "0"

    else
        text


canonicalSignedDigits : String -> String
canonicalSignedDigits text =
    let
        negative =
            String.startsWith "-" text

        unsigned =
            if negative || String.startsWith "+" text then
                String.dropLeft 1 text

            else
                text

        magnitude =
            stripLeadingZeros unsigned |> orZero
    in
    if negative && magnitude /= "0" then
        "-" ++ magnitude

    else
        magnitude


parseSignedMagnitude : String -> ( Bool, String )
parseSignedMagnitude text =
    let
        negative =
            String.startsWith "-" text

        unsigned =
            if negative || String.startsWith "+" text then
                String.dropLeft 1 text

            else
                text

        magnitude =
            stripLeadingZeros unsigned |> orZero
    in
    ( negative && magnitude /= "0", magnitude )


reverseDigits : String -> List Int
reverseDigits text =
    text
        |> String.toList
        |> List.reverse
        |> List.map (\letter -> Char.toCode letter - 48)


addDigits : String -> String -> String
addDigits left right =
    addLoop (reverseDigits left) (reverseDigits right) 0
        |> List.reverse
        |> List.map String.fromInt
        |> String.concat
        |> stripLeadingZeros
        |> orZero


addLoop : List Int -> List Int -> Int -> List Int
addLoop left right carry =
    case ( left, right ) of
        ( [], [] ) ->
            if carry == 0 then
                []

            else
                [ carry ]

        ( digit :: rest, [] ) ->
            let
                sum =
                    digit + carry
            in
            modBy 10 sum :: addLoop rest [] (sum // 10)

        ( [], digit :: rest ) ->
            let
                sum =
                    digit + carry
            in
            modBy 10 sum :: addLoop [] rest (sum // 10)

        ( first :: rest, second :: others ) ->
            let
                sum =
                    first + second + carry
            in
            modBy 10 sum :: addLoop rest others (sum // 10)


digitsAtLeast : String -> String -> Bool
digitsAtLeast left right =
    String.length left
        > String.length right
        || (String.length left == String.length right && left >= right)


subtractDigits : String -> String -> String
subtractDigits larger smaller =
    subtractLoop (reverseDigits larger) (reverseDigits smaller) 0
        |> List.reverse
        |> List.map String.fromInt
        |> String.concat
        |> stripLeadingZeros
        |> orZero


subtractLoop : List Int -> List Int -> Int -> List Int
subtractLoop larger smaller borrow =
    case ( larger, smaller ) of
        ( [], [] ) ->
            []

        ( digit :: rest, [] ) ->
            let
                difference =
                    digit - borrow
            in
            if difference < 0 then
                difference + 10 :: subtractLoop rest [] 1

            else
                difference :: subtractLoop rest [] 0

        ( digit :: rest, other :: others ) ->
            let
                difference =
                    digit - other - borrow
            in
            if difference < 0 then
                difference + 10 :: subtractLoop rest others 1

            else
                difference :: subtractLoop rest others 0

        ( [], _ :: _ ) ->
            []


subtractPlaces : String -> Int -> String
subtractPlaces exponentText places =
    let
        ( isNegative, magnitude ) =
            parseSignedMagnitude exponentText

        placeDigits =
            String.fromInt places

        result =
            if isNegative then
                ( True, addDigits magnitude placeDigits )

            else if digitsAtLeast magnitude placeDigits then
                ( False, subtractDigits magnitude placeDigits )

            else
                ( True, subtractDigits placeDigits magnitude )
    in
    let
        ( resultNegative, resultMagnitude ) =
            result
    in
    if resultMagnitude == "0" then
        "0"

    else
        (if resultNegative then
            "-"

         else
            ""
        )
            ++ resultMagnitude


canonicalFloat : String -> ( String, String )
canonicalFloat text =
    let
        parts =
            String.split "e" (String.toLower text)

        mantissa =
            List.head parts |> Maybe.withDefault "0"

        exponentText =
            List.drop 1 parts |> List.head |> Maybe.withDefault "0"

        places =
            case List.head (String.indexes "." mantissa) of
                Just index ->
                    String.length mantissa - index - 1

                Nothing ->
                    0

        significand =
            String.replace "." "" mantissa |> canonicalSignedDigits
    in
    ( significand, subtractPlaces exponentText places )


fromConstant : Core.Constant -> Work Value
fromConstant constant =
    case constant of
        Core.Number text ->
            if isIntegerText text then
                case canonicalInteger text of
                    Just whole ->
                        pure (Number (Whole whole))

                    Nothing ->
                        unknown "literal is outside signed 64-bit Int"

            else
                let
                    ( significand, exponent ) =
                        canonicalFloat text
                in
                pure (Literal (FloatValue significand exponent))

        Core.Bool value ->
            pure
                (Boolean
                    (if value then
                        Yes

                     else
                        No
                    )
                )

        Core.Char letter ->
            pure (Literal (CharacterValue letter))

        Core.Text text ->
            pure (Literal (TextValue text))

        Core.Unit ->
            pure Unit



-- EQUALITY AND CHOICE


sameScalar : Term -> Term -> Bool
sameScalar left right =
    left == right


identical : Value -> Value -> Work Bool
identical left right state =
    let
        seen =
            state.compared + 1

        counted =
            { state | compared = seen }
    in
    if seen > maximumCompared then
        Err
            ( atPlace (Unsupported "comparing these values exceeds the 2000000-part bound") counted
            , counted
            )

    else
        compareIdentical left right counted


compareIdentical : Value -> Value -> Work Bool
compareIdentical left right =
    case ( left, right ) of
        ( Number first, Number second ) ->
            pure (sameScalar first second)

        ( Boolean first, Boolean second ) ->
            pure (sameScalar first second)

        ( Unit, Unit ) ->
            pure True

        ( Product first, Product second ) ->
            identicalLists first second

        ( List first, List second ) ->
            identicalLists first second

        ( Cons firstHead firstTail, Cons secondHead secondTail ) ->
            identical firstHead secondHead
                |> andThen
                    (\headsMatch ->
                        if headsMatch then
                            identical firstTail secondTail

                        else
                            pure False
                    )

        ( Record first, Record second ) ->
            if Dict.keys first /= Dict.keys second then
                pure False

            else
                identicalFields (Dict.toList first) second

        ( Case firstConstructor firstFields, Case secondConstructor secondFields ) ->
            if firstConstructor.owner /= secondConstructor.owner then
                pure False

            else if firstConstructor.index /= secondConstructor.index then
                pure False

            else
                identicalLists firstFields secondFields

        ( Choice firstCondition firstTrue firstFalse, Choice secondCondition secondTrue secondFalse ) ->
            if not (sameScalar firstCondition secondCondition) then
                pure False

            else
                identical firstTrue secondTrue
                    |> andThen
                        (\truesMatch ->
                            if truesMatch then
                                identical firstFalse secondFalse

                            else
                                pure False
                        )

        ( Opaque first, Opaque second ) ->
            pure (first == second)

        ( Literal first, Literal second ) ->
            pure (first == second)

        ( _, _ ) ->
            pure False


identicalLists : List Value -> List Value -> Work Bool
identicalLists left right =
    if List.length left /= List.length right then
        pure False

    else
        identicalPairs left right


identicalPairs : List Value -> List Value -> Work Bool
identicalPairs left right =
    case ( left, right ) of
        ( [], [] ) ->
            pure True

        ( first :: rest, second :: others ) ->
            identical first second
                |> andThen
                    (\matches ->
                        if matches then
                            identicalPairs rest others

                        else
                            pure False
                    )

        ( _, _ ) ->
            pure False


identicalFields : List ( String, Value ) -> Dict String Value -> Work Bool
identicalFields fields right =
    case fields of
        [] ->
            pure True

        ( label, value ) :: rest ->
            case Dict.get label right of
                Nothing ->
                    pure False

                Just other ->
                    identical value other
                        |> andThen
                            (\matches ->
                                if matches then
                                    identicalFields rest right

                                else
                                    pure False
                            )


areIdentical : Value -> Value -> Work Bool
areIdentical left right =
    countWork |> andThen (\_ -> identical left right)


chooseValue : Term -> Value -> Value -> Work Value
chooseValue condition whenTrue whenFalse =
    solverCertainly Yes condition
        |> andThen
            (\known ->
                case known of
                    Just True ->
                        pure whenTrue

                    Just False ->
                        pure whenFalse

                    Nothing ->
                        identical whenTrue whenFalse
                            |> andThen
                                (\same ->
                                    if same then
                                        pure whenTrue

                                    else
                                        case ( whenTrue, whenFalse ) of
                                            ( Number first, Number second ) ->
                                                solverChooseInteger condition first second
                                                    |> map Number

                                            ( Boolean first, Boolean second ) ->
                                                solverChooseBoolean condition first second
                                                    |> map Boolean

                                            ( _, _ ) ->
                                                pure (Choice condition whenTrue whenFalse)
                                )
            )


restrictValue : Term -> Value -> Work Value
restrictValue condition value =
    case value of
        Choice choiceCondition whenTrue whenFalse ->
            countWork
                |> andThen
                    (\_ ->
                        solverCertainly condition choiceCondition
                            |> andThen
                                (\known ->
                                    case known of
                                        Just True ->
                                            restrictValue condition whenTrue

                                        Just False ->
                                            restrictValue condition whenFalse

                                        Nothing ->
                                            solverAnd condition choiceCondition
                                                |> andThen
                                                    (\trueCondition ->
                                                        restrictValue trueCondition whenTrue
                                                            |> andThen
                                                                (\restrictedTrue ->
                                                                    solverNegate choiceCondition
                                                                        |> andThen
                                                                            (\notChoice ->
                                                                                solverAnd condition notChoice
                                                                                    |> andThen
                                                                                        (\falseCondition ->
                                                                                            restrictValue falseCondition whenFalse
                                                                                                |> andThen
                                                                                                    (\restrictedFalse ->
                                                                                                        chooseValue choiceCondition restrictedTrue restrictedFalse
                                                                                                    )
                                                                                        )
                                                                            )
                                                                )
                                                    )
                                )
                    )

        _ ->
            pure value


mapChoices : (Value -> Work Value) -> Value -> Work Value
mapChoices transform value =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                restrictValue path value
                    |> andThen
                        (\restricted ->
                            case restricted of
                                Choice condition whenTrue whenFalse ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath (mapChoices transform whenTrue)
                                                    |> andThen
                                                        (\newTrue ->
                                                            solverNegate condition
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath (mapChoices transform whenFalse)
                                                                                        |> andThen
                                                                                            (\newFalse ->
                                                                                                chooseValue condition newTrue newFalse
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )

                                other ->
                                    transform other
                        )
            )


equalDistinctLiterals : LiteralValue -> LiteralValue -> Work Term
equalDistinctLiterals left right =
    case ( left, right ) of
        ( FloatValue _ _, _ ) ->
            unknown "equality of different Float literals is not modelled"

        ( _, FloatValue _ _ ) ->
            unknown "equality of different Float literals is not modelled"

        ( _, _ ) ->
            pure No


equalValues : Value -> Value -> Work Term
equalValues left right =
    countWork
        |> andThen
            (\_ ->
                gets (\state -> state.pathCondition)
                    |> andThen
                        (\path ->
                            restrictValue path left
                                |> andThen
                                    (\restrictedLeft ->
                                        restrictValue path right
                                            |> andThen
                                                (\restrictedRight ->
                                                    areIdentical restrictedLeft restrictedRight
                                                        |> andThen
                                                            (\same ->
                                                                if same then
                                                                    pure Yes

                                                                else
                                                                    equalRestricted path restrictedLeft restrictedRight
                                                            )
                                                )
                                    )
                        )
            )


equalRestricted : Term -> Value -> Value -> Work Term
equalRestricted path left right =
    case ( left, right ) of
        ( Choice condition whenTrue whenFalse, _ ) ->
            solverAnd path condition
                |> andThen
                    (\truePath ->
                        under truePath (equalValues whenTrue right)
                            |> andThen
                                (\whenTrueEqual ->
                                    solverNegate condition
                                        |> andThen
                                            (\notCondition ->
                                                solverAnd path notCondition
                                                    |> andThen
                                                        (\falsePath ->
                                                            under falsePath (equalValues whenFalse right)
                                                                |> andThen
                                                                    (\whenFalseEqual ->
                                                                        solverChooseBoolean condition whenTrueEqual whenFalseEqual
                                                                    )
                                                        )
                                            )
                                )
                    )

        ( _, Choice condition whenTrue whenFalse ) ->
            solverAnd path condition
                |> andThen
                    (\truePath ->
                        under truePath (equalValues left whenTrue)
                            |> andThen
                                (\whenTrueEqual ->
                                    solverNegate condition
                                        |> andThen
                                            (\notCondition ->
                                                solverAnd path notCondition
                                                    |> andThen
                                                        (\falsePath ->
                                                            under falsePath (equalValues left whenFalse)
                                                                |> andThen
                                                                    (\whenFalseEqual ->
                                                                        solverChooseBoolean condition whenTrueEqual whenFalseEqual
                                                                    )
                                                        )
                                            )
                                )
                    )

        ( Number first, Number second ) ->
            solverEqualIntegers first second

        ( Boolean first, Boolean second ) ->
            solverExclusiveOr first second |> andThen solverNegate

        ( Product first, Product second ) ->
            equalLists first second

        ( List first, List second ) ->
            equalLists first second

        ( Cons firstHead firstTail, Cons secondHead secondTail ) ->
            equalValues firstHead secondHead
                |> andThen
                    (\headsEqual ->
                        equalValues firstTail secondTail
                            |> andThen
                                (\tailsEqual ->
                                    solverAnd headsEqual tailsEqual
                                )
                    )

        ( Cons head tail, List (otherHead :: otherTail) ) ->
            equalValues head otherHead
                |> andThen
                    (\headsEqual ->
                        equalValues tail (List otherTail)
                            |> andThen
                                (\tailsEqual ->
                                    solverAnd headsEqual tailsEqual
                                )
                    )

        ( List (otherHead :: otherTail), Cons head tail ) ->
            equalValues head otherHead
                |> andThen
                    (\headsEqual ->
                        equalValues tail (List otherTail)
                            |> andThen
                                (\tailsEqual ->
                                    solverAnd headsEqual tailsEqual
                                )
                    )

        ( Cons _ _, List [] ) ->
            pure No

        ( List [], Cons _ _ ) ->
            pure No

        ( Record first, Record second ) ->
            if Dict.keys first /= Dict.keys second then
                pure No

            else
                equalRecordFields (Dict.toList first) second Yes

        ( Case firstConstructor firstFields, Case secondConstructor secondFields ) ->
            if
                firstConstructor.owner
                    /= secondConstructor.owner
                    || firstConstructor.index
                    /= secondConstructor.index
            then
                pure No

            else if List.length firstFields /= List.length secondFields then
                pure No

            else
                equalValuePairs firstFields secondFields Yes

        ( Opaque identity, (List _) as other ) ->
            equalOpenedList identity other (\openedValue -> equalValues openedValue other)

        ( Opaque identity, (Cons _ _) as other ) ->
            equalOpenedList identity other (\openedValue -> equalValues openedValue other)

        ( (List _) as other, Opaque identity ) ->
            equalOpenedList identity other (\openedValue -> equalValues other openedValue)

        ( (Cons _ _) as other, Opaque identity ) ->
            equalOpenedList identity other (\openedValue -> equalValues other openedValue)

        ( Opaque identity, Literal (TextValue text) ) ->
            equalText identity text

        ( Literal (TextValue text), Opaque identity ) ->
            equalText identity text

        ( Opaque first, Opaque second ) ->
            equalUnknown first second

        ( Literal first, Literal second ) ->
            equalDistinctLiterals first second

        ( Function _ _ _, _ ) ->
            unknown "equality on functions is not modelled"

        ( _, Function _ _ _ ) ->
            unknown "equality on functions is not modelled"

        ( _, _ ) ->
            unknown "equality on these data values is not modelled"


equalLists : List Value -> List Value -> Work Term
equalLists left right =
    if List.length left /= List.length right then
        pure No

    else
        equalValuePairs left right Yes


equalValuePairs : List Value -> List Value -> Term -> Work Term
equalValuePairs left right holds =
    case ( left, right ) of
        ( [], [] ) ->
            pure holds

        ( first :: rest, second :: others ) ->
            equalValues first second
                |> andThen
                    (\equal ->
                        solverAnd holds equal
                            |> andThen (\next -> equalValuePairs rest others next)
                    )

        ( _, _ ) ->
            pure holds


equalRecordFields : List ( String, Value ) -> Dict String Value -> Term -> Work Term
equalRecordFields fields right holds =
    case fields of
        [] ->
            pure holds

        ( label, value ) :: rest ->
            case Dict.get label right of
                Nothing ->
                    pure holds

                Just other ->
                    equalValues value other
                        |> andThen
                            (\equal ->
                                solverAnd holds equal
                                    |> andThen (\next -> equalRecordFields rest right next)
                            )


{-| A text that nothing is known of can be this one or not, and is each time that it is asked. That is enough for a
proof. An example made this way could have a text that is neither, so it is doubted.
-}
equalText : Int -> String -> Work Term
equalText identity text state =
    case Dict.get ( identity, text ) state.textTests of
        Just answer ->
            Ok ( answer, state )

        Nothing ->
            state
                |> doubtfulBoolean
                    (\answer now ->
                        { now | textTests = Dict.insert ( identity, text ) answer now.textTests }
                    )


{-| Two texts that nothing is known of are equal or not, and that too is each time the same. Of other values, a part may
be a function, and comparing those is a fault.
-}
equalUnknown : Int -> Int -> Work Term
equalUnknown first second state =
    let
        pair =
            ( min first second, max first second )
    in
    if not (Set.member first state.texts && Set.member second state.texts) then
        unknown "equality of different opaque evaluations is unknown; compare observable data instead" state

    else
        case Dict.get pair state.sameTexts of
            Just answer ->
                Ok ( answer, state )

            Nothing ->
                state
                    |> doubtfulBoolean (\answer now -> { now | sameTexts = Dict.insert pair answer now.sameTexts })


doubtfulBoolean : (Term -> State -> State) -> Work Term
doubtfulBoolean keep state =
    let
        doubted =
            if state.notFollowed == Nothing then
                Just (atPlace (Unsupported "equality on these data values is not modelled") state)

            else
                state.notFollowed
    in
    (solverFreshBoolean
        |> andThen
            (\answer ->
                modify (\now -> keep answer { now | notFollowed = doubted })
                    |> map (\_ -> answer)
            )
    )
        state


{-| A text that nothing is known of.
-}
freshText : Work Value
freshText =
    freshOpaque
        |> andThen
            (\value ->
                case value of
                    Opaque identity ->
                        isText identity |> map (\_ -> value)

                    _ ->
                        pure value
            )


isText : Int -> Work ()
isText identity =
    modify (\state -> { state | texts = Set.insert identity state.texts })


equalOpenedList : Int -> Value -> (Value -> Work Term) -> Work Term
equalOpenedList identity other compareOpened =
    gets (\state -> Dict.member identity state.listsOf)
        |> andThen
            (\isList ->
                if isList then
                    opened (Opaque identity)
                        |> andThen (\openedValue -> compareOpened openedValue)

                else
                    unknown "equality on these data values is not modelled"
            )



-- OPENING, VALUES AND PROJECTION


opened : Value -> Work Value
opened value =
    case value of
        Opaque identity ->
            gets (\state -> Dict.get identity state.listsOf)
                |> andThen
                    (\item ->
                        case item of
                            Nothing ->
                                pure value

                            Just itemType ->
                                gets (\state -> Dict.get identity state.openedLists)
                                    |> andThen
                                        (\known ->
                                            case known of
                                                Just existing ->
                                                    pure existing

                                                Nothing ->
                                                    arbitraryValue Set.empty itemType
                                                        |> andThen
                                                            (\head ->
                                                                unknownList itemType
                                                                    |> andThen
                                                                        (\tail ->
                                                                            solverFreshBoolean
                                                                                |> andThen
                                                                                    (\condition ->
                                                                                        chooseValue condition (List []) (Cons head tail)
                                                                                            |> andThen
                                                                                                (\made ->
                                                                                                    modify
                                                                                                        (\state ->
                                                                                                            { state
                                                                                                                | openedLists =
                                                                                                                    Dict.insert identity made state.openedLists
                                                                                                            }
                                                                                                        )
                                                                                                        |> andThen (\_ -> pure made)
                                                                                                )
                                                                                    )
                                                                        )
                                                            )
                                        )
                    )

        _ ->
            pure value


anyOpened : Type -> Work Value
anyOpened kind =
    case kind of
        Checked.Named name [ item ] ->
            if isListType name [ item ] then
                unknownList item |> andThen opened

            else
                arbitraryValue Set.empty kind

        _ ->
            arbitraryValue Set.empty kind


notePathAsImpossible : Work ()
notePathAsImpossible =
    gets (\state -> ( state.takenAsImpossible, state.pathCondition ))
        |> andThen
            (\( taken, path ) ->
                solverOr taken path
                    |> andThen
                        (\next ->
                            modify (\state -> { state | takenAsImpossible = next })
                        )
            )


impossiblePart : Type -> Work Value
impossiblePart target =
    case target of
        Checked.Named name _ ->
            if name.name == "List" && isPrimitiveName name then
                notePathAsImpossible |> andThen (\_ -> pure (List []))

            else
                recoverImpossiblePart target

        _ ->
            recoverImpossiblePart target


recoverImpossiblePart : Type -> Work Value
recoverImpossiblePart target =
    ignoreUnknown (arbitraryValue Set.empty target)
        |> andThen
            (\maybe ->
                case maybe of
                    Just value ->
                        pure value

                    Nothing ->
                        freshOpaque
            )


arbitraryForeignValue : String -> List Value -> Type -> Work Value
arbitraryForeignValue view arguments kind =
    arbitraryValue Set.empty kind
        |> andThen
            (\result ->
                modify
                    (\state ->
                        { state
                            | foreignCalls =
                                { view = view, path = state.pathCondition, arguments = arguments, result = result }
                                    :: state.foreignCalls
                        }
                    )
                    |> map (\_ -> result)
            )


arbitraryValue : Set String -> Type -> Work Value
arbitraryValue active kind =
    if isCoreType "Int" kind then
        solverFreshInteger |> map Number

    else if isCoreType "Bool" kind then
        solverFreshBoolean |> map Boolean

    else
        case kind of
            Checked.Unit ->
                pure Unit

            Checked.Tuple items ->
                eachWork (arbitraryValue active) items |> map Product

            Checked.Record fields Nothing ->
                let
                    buildField ( label, fieldKind ) =
                        arbitraryValue active fieldKind
                            |> map (\value -> ( label, value ))
                in
                eachWork buildField (Dict.toList fields)
                    |> map (\pairs -> Record (Dict.fromList pairs))

            Checked.Named name arguments ->
                if isListType name arguments then
                    case arguments of
                        [ item ] ->
                            unknownList item

                        _ ->
                            namedValue active kind name arguments

                else if isStringType name then
                    freshText

                else
                    namedValue active kind name arguments

            _ ->
                unknown "recursive or function-valued abstract results have no established symbolic model"


namedValue : Set String -> Type -> GlobalName -> List Type -> Work Value
namedValue active kind name arguments =
    if Set.member (Model.typeKey kind) active then
        -- A value of this type inside another one. Nothing is known of it, and a proof that looks into it stops there.
        freshOpaque

    else
        gets (\state -> state.context)
            |> andThen
                (\context ->
                    case Dict.get (typeName name) context.types of
                        Just definition ->
                            if List.isEmpty definition.cases then
                                -- Its values are made by .NET, and nothing is known of this one.
                                freshOpaque

                            else
                                arbitraryCases active kind definition arguments
                                    |> andThen selectChoices

                        Nothing ->
                            freshOpaque
                )


arbitraryCases : Set String -> Type -> Core.TypeDefinition -> List Type -> Work (List Value)
arbitraryCases active kind definition arguments =
    let
        nextActive =
            Set.insert (Model.typeKey kind) active

        buildCase ( constructor, fields ) =
            eachWork
                (\field ->
                    instantiate definition.parameters arguments field
                        |> arbitraryValue nextActive
                )
                fields
                |> map (\values -> Case constructor values)
    in
    eachWork buildCase definition.cases


selectChoices : List Value -> Work Value
selectChoices choices =
    case choices of
        [] ->
            unknown "abstract result has no finite constructors"

        [ one ] ->
            pure one

        head :: rest ->
            solverFreshBoolean
                |> andThen
                    (\condition ->
                        selectChoices rest
                            |> andThen (\tailChoice -> chooseValue condition head tailChoice)
                    )


project : Type -> Value -> Core.Step -> Work Value
project target value step =
    projectChoice False target value step


projectChoice : Bool -> Type -> Value -> Core.Step -> Work Value
projectChoice isInsideChoice target value step =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                restrictValue path value
                    |> andThen
                        (\restricted ->
                            case restricted of
                                Choice condition whenTrue whenFalse ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath (projectChoice True target whenTrue step)
                                                    |> andThen
                                                        (\trueProjected ->
                                                            solverNegate condition
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath (projectChoice True target whenFalse step)
                                                                                        |> andThen
                                                                                            (\falseProjected ->
                                                                                                chooseValue condition trueProjected falseProjected
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )

                                _ ->
                                    projectDirect isInsideChoice target restricted step
                        )
            )


projectDirect : Bool -> Type -> Value -> Core.Step -> Work Value
projectDirect isInsideChoice target value step =
    case ( value, step ) of
        ( Product fields, Core.Item index ) ->
            fieldAt "projection has no such field" index fields

        ( Record fields, Core.Label label ) ->
            case Dict.get label fields of
                Just field ->
                    pure field

                Nothing ->
                    unknown "projection has no such label"

        ( Case constructor fields, Core.Argument expected index ) ->
            if constructor.owner == expected.owner && constructor.index == expected.index then
                fieldAt "projection has no such field" index fields

            else
                projectionFallback isInsideChoice target

        ( List (head :: _), Core.Head ) ->
            pure head

        ( Cons head _, Core.Head ) ->
            pure head

        ( List (_ :: tail), Core.Tail ) ->
            pure (List tail)

        ( Cons _ tail, Core.Tail ) ->
            pure tail

        ( Opaque identity, Core.Head ) ->
            projectListStep isInsideChoice target identity value step

        ( Opaque identity, Core.Tail ) ->
            projectListStep isInsideChoice target identity value step

        ( _, _ ) ->
            projectionFallback isInsideChoice target


fieldAt : String -> Int -> List Value -> Work Value
fieldAt detail index fields =
    case listAt index fields of
        Just field ->
            pure field

        Nothing ->
            unknown detail


projectListStep : Bool -> Type -> Int -> Value -> Core.Step -> Work Value
projectListStep isInsideChoice target identity value step =
    gets (\state -> Dict.member identity state.listsOf)
        |> andThen
            (\isList ->
                if isList then
                    opened value
                        |> andThen (\openedValue -> projectChoice isInsideChoice target openedValue step)

                else
                    projectionFallback isInsideChoice target
            )


projectionFallback : Bool -> Type -> Work Value
projectionFallback isInsideChoice target =
    if isInsideChoice then
        impossiblePart target

    else
        unknown "projection is not established on this path"


readPlace : Value -> Core.Place -> Work Value
readPlace subject place =
    case place of
        Core.SubjectPlace ->
            pure subject

        Core.PartPlace parent step kind ->
            readPlace subject parent
                |> andThen (\parentValue -> project kind parentValue step)


patternMatches : Core.Test -> Value -> Work Term
patternMatches test value =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                restrictValue path value
                    |> andThen
                        (\restricted ->
                            case restricted of
                                Choice condition whenTrue whenFalse ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath (patternMatches test whenTrue)
                                                    |> andThen
                                                        (\trueTerm ->
                                                            solverAnd condition trueTerm
                                                                |> andThen
                                                                    (\leftTerm ->
                                                                        solverNegate condition
                                                                            |> andThen
                                                                                (\notConditionOuter ->
                                                                                    solverNegate condition
                                                                                        |> andThen
                                                                                            (\notConditionInner ->
                                                                                                solverAnd path notConditionInner
                                                                                                    |> andThen
                                                                                                        (\falsePath ->
                                                                                                            under falsePath (patternMatches test whenFalse)
                                                                                                                |> andThen
                                                                                                                    (\falseTerm ->
                                                                                                                        solverAnd notConditionOuter falseTerm
                                                                                                                            |> andThen
                                                                                                                                (\rightTerm ->
                                                                                                                                    solverOr leftTerm rightTerm
                                                                                                                                )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )

                                Case constructor _ ->
                                    case test of
                                        Core.CaseTest expected ->
                                            pure
                                                (if
                                                    constructor.owner
                                                        == expected.owner
                                                        && constructor.index
                                                        == expected.index
                                                 then
                                                    Yes

                                                 else
                                                    No
                                                )

                                        _ ->
                                            pure No

                                List items ->
                                    case test of
                                        Core.NilTest ->
                                            pure
                                                (if List.isEmpty items then
                                                    Yes

                                                 else
                                                    No
                                                )

                                        Core.ConsTest ->
                                            pure
                                                (if List.isEmpty items then
                                                    No

                                                 else
                                                    Yes
                                                )

                                        _ ->
                                            pure No

                                Cons _ _ ->
                                    case test of
                                        Core.ConsTest ->
                                            pure Yes

                                        _ ->
                                            pure No

                                (Opaque identity) as opaqueValue ->
                                    gets (\state -> Dict.member identity state.listsOf)
                                        |> andThen
                                            (\isList ->
                                                if isList then
                                                    opened opaqueValue
                                                        |> andThen (patternMatches test)

                                                else
                                                    patternConstant test opaqueValue
                                            )

                                _ ->
                                    patternConstant test restricted
                        )
            )


patternConstant : Core.Test -> Value -> Work Term
patternConstant test value =
    case test of
        Core.ConstantTest constant ->
            fromConstant constant
                |> andThen (\constantValue -> equalValues constantValue value)

        _ ->
            unknown "pattern test is not modelled"
