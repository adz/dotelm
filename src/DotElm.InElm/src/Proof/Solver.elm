module Proof.Solver exposing (Effort, settings, solve)

{-| Asks the solver whether a rule can fail. When slow operations are in it, a second question is asked at the same
time,
where they are whole numbers of which only some facts are known. A proof there is a proof.
-}

import Array
import Char
import Core exposing (Definition, Expr(..), Form(..))
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.Explained as Explained
import Proof.ForeignModel as ForeignModel
import Proof.Inputs as Inputs
import Proof.Model exposing (Context, Outcome(..), Plan, Reason(..))
import Proof.Readable as Readable
import Proof.Scalar as Scalar exposing (conjoin, isTooLarge)
import Proof.Terms exposing (Term(..), Terms, Use, UseKind(..), textOf)
import Proof.Translate as Translate
import Proof.Values exposing (Stop)
import Proof.Wording as Wording
import Set exposing (Set)


{-| The time and retry allowance of one solver question.
-}
type alias Effort =
    { milliseconds : Int, asksTwice : Bool }


workPerMillisecond : Int
workPerMillisecond =
    4000


{-| The settings lines that begin every solver script. The work it may take is counted, and is the same on every
computer. The clock is only for a solver that hangs: were it as short, a busy computer would prove less.
-}
settings : Effort -> List String
settings effort =
    [ "(set-option :rlimit " ++ String.fromInt (effort.milliseconds * workPerMillisecond) ++ ")"
    , "(set-option :timeout " ++ String.fromInt (5 * effort.milliseconds) ++ ")"
    ]


sortText : Bool -> String
sortText isBoolean =
    if isBoolean then
        "Bool"

    else
        "(_ BitVec 64)"


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site



-- THE WHOLE-NUMBER QUESTION


{-| The line of an input or unknown declaration, with whether it is a Boolean.
-}
declared : Plan -> Terms -> List ( String, Bool )
declared plan terms =
    let
        inputs =
            plan.bits
                |> List.indexedMap (\slot isBit -> ( "v" ++ String.fromInt slot, isBit ))

        unknowns =
            List.range 1 terms.unknowns
                |> List.concatMap
                    (\slot ->
                        [ ( "p" ++ String.fromInt slot, False )
                        , ( "q" ++ String.fromInt slot, True )
                        ]
                    )
    in
    inputs ++ unknowns


bindingLine : Int -> ( Bool, String ) -> String
bindingLine index ( isBoolean, term ) =
    "(define-fun s"
        ++ String.fromInt index
        ++ " () "
        ++ sortText isBoolean
        ++ " "
        ++ term
        ++ ")"


scriptPrefix : Effort -> Plan -> Terms -> Term -> String
scriptPrefix effort plan terms violation =
    String.join "\n"
        (settings effort
            ++ [ "(set-logic QF_BV)" ]
            ++ List.map
                (\( name, isBoolean ) ->
                    "(declare-const " ++ name ++ " " ++ sortText isBoolean ++ ")"
                )
                (declared plan terms)
            ++ (terms.steps |> Array.toList |> List.indexedMap bindingLine)
            ++ [ "(assert " ++ textOf violation ++ ")" ]
        )


{-| A number written as SMT-LIB writes a negative integer: `(- 5)`.
-}
negative : String -> String
negative magnitude =
    if magnitude == "0" then
        "0"

    else
        "(- " ++ magnitude ++ ")"


high : String
high =
    "9223372036854775807"


lowest : String
lowest =
    "(- 9223372036854775808)"


size : String
size =
    "18446744073709551616"


zero : String
zero =
    "0"


one : String
one =
    "1"


least : String
least =
    lowest


all : List String -> String
all parts =
    case parts of
        [ only ] ->
            only

        _ ->
            "(and " ++ String.join " " parts ++ ")"


whenThen : List String -> List String -> String
whenThen conditions consequences =
    "(=> " ++ all conditions ++ " " ++ all consequences ++ ")"


lessText : String -> String -> String
lessText first second =
    "(< " ++ first ++ " " ++ second ++ ")"


upTo : String -> String -> String
upTo first second =
    "(<= " ++ first ++ " " ++ second ++ ")"


same : String -> String -> String
same first second =
    "(= " ++ first ++ " " ++ second ++ ")"


no : String -> String
no term =
    "(not " ++ term ++ ")"


minus : String -> String
minus term =
    "(- " ++ term ++ ")"


around : String -> String
around value =
    "(ite "
        ++ lessText high value
        ++ " (- "
        ++ value
        ++ " "
        ++ size
        ++ ") (ite "
        ++ lessText value lowest
        ++ " (+ "
        ++ value
        ++ " "
        ++ size
        ++ ") "
        ++ value
        ++ "))"


isOutside : String -> String
isOutside value =
    "(or " ++ lessText high value ++ " " ++ lessText value lowest ++ ")"


inRange : String -> String
inRange name =
    all [ upTo lowest name, upTo name high ]


{-| A decimal digit string without leading zeros.
-}
stripLeadingZeros : String -> String
stripLeadingZeros digits =
    case String.uncons digits of
        Just ( '0', rest ) ->
            if String.isEmpty rest then
                "0"

            else
                stripLeadingZeros rest

        _ ->
            if String.isEmpty digits then
                "0"

            else
                digits


decimalDigits : String -> List Int
decimalDigits digits =
    digits
        |> String.toList
        |> List.filterMap
            (\letter ->
                if Char.isDigit letter then
                    Just (Char.toCode letter - 48)

                else
                    Nothing
            )
        |> List.reverse


compareDecimal : String -> String -> Order
compareDecimal first second =
    let
        left =
            stripLeadingZeros first

        right =
            stripLeadingZeros second
    in
    if String.length left < String.length right then
        LT

    else if String.length left > String.length right then
        GT

    else
        compare left right


subtractDigits : List Int -> List Int -> List Int -> Int -> List Int
subtractDigits left right acc borrowed =
    case ( left, right ) of
        ( leftDigit :: leftRest, rightDigit :: rightRest ) ->
            let
                difference =
                    leftDigit - rightDigit - borrowed
            in
            if difference < 0 then
                subtractDigits leftRest rightRest ((difference + 10) :: acc) 1

            else
                subtractDigits leftRest rightRest (difference :: acc) 0

        ( leftDigit :: leftRest, [] ) ->
            let
                difference =
                    leftDigit - borrowed
            in
            if difference < 0 then
                subtractDigits leftRest [] ((difference + 10) :: acc) 1

            else
                subtractDigits leftRest [] (difference :: acc) 0

        ( [], _ ) ->
            List.reverse acc


decimalFromDigits : List Int -> String
decimalFromDigits littleEndian =
    littleEndian
        |> List.reverse
        |> List.map (\digit -> Char.fromCode (48 + digit))
        |> String.fromList
        |> stripLeadingZeros


subtractDecimal : String -> String -> String
subtractDecimal first second =
    decimalFromDigits (subtractDigits (decimalDigits first) (decimalDigits second) [] 0)


{-| A bit-vector literal's digits, or the same in a `bvneg` wrapper, as signed decimal text.
-}
signedLiteral : String -> Maybe String
signedLiteral token =
    if String.startsWith "(bvneg (_ bv" token && String.endsWith "))" token then
        let
            inside =
                token |> String.dropLeft 12 |> String.dropRight 2

            parts =
                String.words inside
        in
        case parts of
            [ digits, width ] ->
                if String.all Char.isDigit digits && String.all Char.isDigit width then
                    let
                        normalized =
                            stripLeadingZeros digits
                    in
                    if compareDecimal normalized "9223372036854775808" /= GT then
                        Just (negative normalized)

                    else
                        Just (subtractDecimal size normalized)

                else
                    Nothing

            _ ->
                Nothing

    else if String.startsWith "(_ bv" token && String.endsWith ")" token then
        let
            inside =
                token |> String.dropLeft 5 |> String.dropRight 1

            parts =
                String.words inside
        in
        case parts of
            [ digits, width ] ->
                if String.all Char.isDigit digits && String.all Char.isDigit width then
                    let
                        normalized =
                            stripLeadingZeros digits
                    in
                    if compareDecimal normalized high /= GT then
                        Just normalized

                    else
                        Just (negative (subtractDecimal size normalized))

                else
                    Nothing

            _ ->
                Nothing

    else
        Nothing


signed : String -> String
signed text =
    case signedLiteral text of
        Just value ->
            value

        Nothing ->
            text


isSpace : Char -> Bool
isSpace letter =
    letter == ' ' || letter == '\n' || letter == '\u{000D}' || letter == '\t'


takeBalanced : String -> ( String, String )
takeBalanced text =
    let
        loop remaining collected depth =
            case String.uncons remaining of
                Just ( letter, rest ) ->
                    let
                        nextDepth =
                            if letter == '(' then
                                depth + 1

                            else if letter == ')' then
                                depth - 1

                            else
                                depth

                        nextCollected =
                            letter :: collected
                    in
                    if nextDepth == 0 && letter == ')' then
                        ( String.fromList (List.reverse nextCollected), rest )

                    else
                        loop rest nextCollected nextDepth

                Nothing ->
                    ( String.fromList (List.reverse collected), "" )
    in
    loop text [] 0


takeWord : String -> ( String, String )
takeWord text =
    let
        loop remaining collected =
            case String.uncons remaining of
                Just ( letter, rest ) ->
                    if isSpace letter || letter == '(' || letter == ')' then
                        ( String.fromList (List.reverse collected), remaining )

                    else
                        loop rest (letter :: collected)

                Nothing ->
                    ( String.fromList (List.reverse collected), "" )
    in
    loop text []


tokensOf : String -> List String
tokensOf text =
    let
        loop remaining found =
            case String.uncons remaining of
                Nothing ->
                    List.reverse found

                Just ( letter, rest ) ->
                    if letter == '(' && String.startsWith "(_ bv" remaining then
                        let
                            ( token, after ) =
                                takeBalanced remaining
                        in
                        loop after (token :: found)

                    else if letter == '(' && String.startsWith "(bvneg (_ bv" remaining then
                        let
                            ( token, after ) =
                                takeBalanced remaining
                        in
                        loop after (token :: found)

                    else if letter == '(' || letter == ')' || isSpace letter then
                        loop rest found

                    else
                        let
                            ( word, after ) =
                                takeWord remaining
                        in
                        loop after (word :: found)
    in
    loop text []


productFacts : String -> String -> String -> String -> List String
productFacts left right result tooLarge =
    let
        fits =
            no tooLarge

        positive value =
            lessText zero value

        negativeValue value =
            lessText value zero

        small value =
            all [ upTo "(- 2147483648)" value, upTo value "2147483648" ]
    in
    [ whenThen
        [ "(or " ++ same left zero ++ " " ++ same right zero ++ ")" ]
        [ same result zero, fits ]
    , whenThen [ same left one ] [ same result right, fits ]
    , whenThen [ same right one ] [ same result left, fits ]
    , whenThen [ small left, small right ] [ fits ]
    , whenThen [ fits, positive left, positive right ] [ upTo left result, upTo right result ]
    , whenThen [ fits, negativeValue left, negativeValue right ] [ positive result ]
    , whenThen [ fits, positive left, negativeValue right ] [ upTo result right, upTo result (minus left) ]
    , whenThen [ fits, negativeValue left, positive right ] [ upTo result left, upTo result (minus right) ]
    ]


exactly : String -> String -> String -> List String
exactly number quotient divisor =
    let
        times =
            "(* " ++ divisor ++ " " ++ quotient ++ ")"
    in
    [ whenThen
        [ upTo zero number ]
        [ upTo zero times, upTo times number, lessText ("(- " ++ number ++ " " ++ times ++ ")") divisor ]
    , whenThen
        [ upTo number zero ]
        [ upTo number times, upTo times zero, lessText ("(- " ++ times ++ " " ++ number ++ ")") divisor ]
    ]


quotientFacts : String -> String -> String -> List String
quotientFacts number divisor quotient =
    let
        positive value =
            lessText zero value

        negativeValue value =
            lessText value zero

        atLeastZero value =
            upTo zero value

        atMostZero value =
            upTo value zero
    in
    [ whenThen [ positive divisor, atLeastZero number ] [ atLeastZero quotient, upTo quotient number ]
    , whenThen [ positive divisor, atMostZero number ] [ upTo number quotient, atMostZero quotient ]
    , whenThen [ lessText one divisor, positive number ] [ lessText quotient number ]
    , whenThen [ lessText one divisor, negativeValue number ] [ lessText number quotient ]
    , whenThen [ atLeastZero number, lessText number divisor ] [ same quotient zero ]
    , whenThen [ positive divisor, upTo divisor number ] [ positive quotient ]
    , whenThen [ same divisor one ] [ same quotient number ]
    , whenThen [ negativeValue divisor, atLeastZero number ] [ upTo (minus number) quotient, atMostZero quotient ]
    , whenThen
        [ negativeValue divisor, atMostZero number, no (same number least) ]
        [ atLeastZero quotient, upTo quotient (minus number) ]
    ]


moduloFacts : String -> String -> String -> List String
moduloFacts number divisor result =
    let
        positive value =
            lessText zero value

        negativeValue value =
            lessText value zero

        atLeastZero value =
            upTo zero value

        atMostZero value =
            upTo value zero
    in
    [ whenThen [ positive divisor ] [ atLeastZero result, lessText result divisor ]
    , whenThen [ negativeValue divisor ] [ lessText divisor result, atMostZero result ]
    , whenThen [ atLeastZero number, lessText number divisor ] [ same result number ]
    , whenThen [ positive divisor, atLeastZero number ] [ upTo result number ]
    ]


remainderFacts : String -> String -> String -> List String
remainderFacts number divisor result =
    let
        positive value =
            lessText zero value

        negativeValue value =
            lessText value zero

        atLeastZero value =
            upTo zero value

        atMostZero value =
            upTo value zero
    in
    [ whenThen [ positive divisor ] [ lessText (minus divisor) result, lessText result divisor ]
    , whenThen [ negativeValue divisor ] [ lessText divisor result ]
    , whenThen [ negativeValue divisor, no (same divisor least) ] [ lessText result (minus divisor) ]
    , whenThen [ no (same divisor zero), atLeastZero number ] [ atLeastZero result, upTo result number ]
    , whenThen [ no (same divisor zero), atMostZero number ] [ upTo number result, atMostZero result ]
    , whenThen [ atLeastZero number, lessText number divisor ] [ same result number ]
    ]


isWritten : String -> Bool
isWritten text =
    case String.uncons text of
        Just ( first, _ ) ->
            not (Char.isAlpha first)

        Nothing ->
            True


positiveDivided : String -> Maybe String
positiveDivided divisor =
    let
        normalized =
            stripLeadingZeros divisor
    in
    if String.isEmpty normalized || not (String.all Char.isDigit normalized) then
        Nothing

    else if normalized == zero || normalized == one then
        Nothing

    else
        Just normalized


wholeStep : String -> Maybe String
wholeStep step =
    let
        parts =
            tokensOf step |> List.map signed
    in
    case parts of
        [ "bvadd", first, second ] ->
            Just (around ("(+ " ++ first ++ " " ++ second ++ ")"))

        [ "bvsub", first, second ] ->
            Just (around ("(- " ++ first ++ " " ++ second ++ ")"))

        [ "bvsaddo", first, second ] ->
            Just (isOutside ("(+ " ++ first ++ " " ++ second ++ ")"))

        [ "bvssubo", first, second ] ->
            Just (isOutside ("(- " ++ first ++ " " ++ second ++ ")"))

        [ "bvslt", first, second ] ->
            Just (lessText first second)

        name :: rest ->
            if List.member name [ "and", "or", "xor", "not", "ite", "=" ] then
                Just ("(" ++ String.join " " (name :: rest) ++ ")")

            else
                Nothing

        [] ->
            Nothing


factsOf : Use -> List String
factsOf use =
    let
        left =
            signed use.left

        right =
            signed use.right
    in
    case use.kind of
        Product tooLarge ->
            if isWritten left || isWritten right then
                let
                    result =
                        "(* " ++ left ++ " " ++ right ++ ")"
                in
                [ same tooLarge (isOutside result)
                , whenThen [ no tooLarge ] [ same use.name result ]
                ]

            else
                productFacts left right use.name tooLarge

        Quotient _ ->
            quotientFacts left right use.name
                ++ (case positiveDivided right of
                        Just divisor ->
                            exactly left use.name divisor

                        Nothing ->
                            []
                   )

        ModuloUse ->
            moduloFacts left right use.name

        RemainderUse ->
            remainderFacts left right use.name


bothProducts :
    String
    -> ( String, String, String )
    -> ( String, String, String )
    -> List String
bothProducts factor ( first, firstResult, firstLarge ) ( second, secondResult, secondLarge ) =
    [ whenThen
        [ upTo zero factor, upTo first second, no firstLarge, no secondLarge ]
        [ upTo firstResult secondResult ]
    , whenThen
        [ upTo zero factor, upTo zero first, upTo first second, no secondLarge ]
        [ no firstLarge ]
    ]


productOfQuotient : String -> String -> ( String, String ) -> List String
productOfQuotient number divisor ( result, tooLarge ) =
    let
        positive value =
            lessText zero value
    in
    [ whenThen [ no (same divisor zero), no (same number least) ] [ no tooLarge ]
    , whenThen
        [ no (same divisor zero), upTo zero number ]
        [ upTo zero result, upTo result number ]
    , whenThen
        [ no (same divisor zero), no (same number least), upTo number zero ]
        [ upTo number result, upTo result zero ]
    , whenThen
        [ positive divisor, upTo zero number ]
        [ lessText ("(- " ++ number ++ " " ++ result ++ ")") divisor ]
    ]


productBetween : Use -> Use -> String -> String -> List String
productBetween first second firstLarge secondLarge =
    [ ( first.left, first.right ), ( first.right, first.left ) ]
        |> List.concatMap
            (\( factor, firstOther ) ->
                [ ( second.left, second.right ), ( second.right, second.left ) ]
                    |> List.concatMap
                        (\( other, two ) ->
                            if factor == other then
                                bothProducts factor
                                    ( firstOther, first.name, firstLarge )
                                    ( two, second.name, secondLarge )

                            else
                                []
                        )
            )


quotientBetween : Use -> Use -> List String
quotientBetween first second =
    let
        sameDivisor =
            if first.right == second.right then
                [ whenThen
                    [ lessText zero first.right, upTo first.left second.left ]
                    [ upTo first.name second.name ]
                ]

            else
                []

        sameDividend =
            if first.left == second.left then
                [ whenThen
                    [ upTo zero first.left
                    , lessText zero first.right
                    , upTo first.right second.right
                    ]
                    [ upTo second.name first.name ]
                ]

            else
                []
    in
    sameDivisor ++ sameDividend


quotientProductBetween : Use -> Use -> String -> String -> List String
quotientProductBetween first second answer tooLarge =
    let
        derived =
            if
                List.member ( second.left, second.right )
                    [ ( answer, first.right ), ( first.right, answer ) ]
            then
                productOfQuotient first.left first.right ( second.name, tooLarge )

            else
                []

        undone =
            [ ( second.left, second.right ), ( second.right, second.left ) ]
                |> List.concatMap
                    (\( factor, other ) ->
                        if first.left == second.name && first.right == factor then
                            [ whenThen
                                [ no tooLarge, no (same factor zero) ]
                                [ same first.name other ]
                            ]

                        else
                            []
                    )
    in
    derived ++ undone


betweenUses : Use -> Use -> List String
betweenUses first originalSecond =
    let
        withSigned use =
            { use | left = signed use.left, right = signed use.right }

        second =
            withSigned originalSecond

        firstUse =
            withSigned first
    in
    case ( firstUse.kind, second.kind ) of
        ( Product firstLarge, Product secondLarge ) ->
            productBetween firstUse second firstLarge secondLarge

        ( Quotient _, Quotient _ ) ->
            quotientBetween firstUse second

        ( Quotient answer, Product tooLarge ) ->
            quotientProductBetween firstUse second answer tooLarge

        ( Product _, _ ) ->
            []

        ( Quotient _, ModuloUse ) ->
            []

        ( Quotient _, RemainderUse ) ->
            []

        ( ModuloUse, _ ) ->
            []

        ( RemainderUse, _ ) ->
            []


mostUses : Int
mostUses =
    24


between : List Use -> List String
between uses =
    if List.length uses > mostUses then
        []

    else
        uses
            |> List.concatMap
                (\first ->
                    uses
                        |> List.concatMap
                            (\second ->
                                if first.name /= second.name then
                                    betweenUses first second

                                else
                                    []
                            )
                )


declareFact : String -> Bool -> List String
declareFact name isBoolean =
    if isBoolean then
        [ "(declare-const " ++ name ++ " Bool)" ]

    else
        [ "(declare-const " ++ name ++ " Int)"
        , "(assert " ++ inRange name ++ ")"
        ]


factStepLines : Terms -> List String
factStepLines terms =
    terms.steps
        |> Array.toList
        |> List.indexedMap
            (\index ( isBoolean, step ) ->
                let
                    name =
                        "s" ++ String.fromInt index
                in
                case wholeStep step of
                    Just whole ->
                        [ "(define-fun "
                            ++ name
                            ++ " () "
                            ++ (if isBoolean then
                                    "Bool"

                                else
                                    "Int"
                               )
                            ++ " "
                            ++ whole
                            ++ ")"
                        ]

                    Nothing ->
                        declareFact name isBoolean
            )
        |> List.concat


withFactsScript : Effort -> Plan -> Term -> Terms -> String
withFactsScript effort plan violation terms =
    let
        uses =
            Dict.values terms.slow

        said =
            List.concatMap factsOf uses ++ between uses
    in
    String.join "\n"
        (settings effort
            ++ [ "(set-logic QF_LIA)" ]
            ++ List.concatMap (\( name, isBoolean ) -> declareFact name isBoolean) (declared plan terms)
            ++ factStepLines terms
            ++ List.map (\fact -> "(assert " ++ fact ++ ")") said
            ++ [ "(assert " ++ textOf violation ++ ")"
               , "(check-sat)"
               , ""
               ]
        )



-- ANSWERS


type Status
    = Satisfiable
    | Unsatisfiable
    | Undecided


status : String -> Status
status reply =
    let
        lines =
            String.lines reply |> List.map String.trim
    in
    if List.any (\line -> line == "unsat") lines then
        Unsatisfiable

    else if List.any (\line -> line == "sat") lines then
        Satisfiable

    else
        Undecided


answerResult : String -> Result Reason String
answerResult reply =
    if reply == "timeout" then
        Err SolverTimeout

    else if String.startsWith "failed " reply then
        Err (SolverFailure (String.dropLeft 7 reply))

    else
        -- After a mistake in the question the solver goes on without that part, so what it says then means nothing.
        case String.lines reply |> List.filter isMistake of
            mistake :: _ ->
                Err (SolverFailure mistake)

            [] ->
                Ok reply


{-| The values are asked for in any case, and there are none when nothing can fail.
-}
isMistake : String -> Bool
isMistake line =
    String.contains "(error" line && not (String.contains "model is not available" line)


isUndecidedAnswer : String -> Bool
isUndecidedAnswer reply =
    case answerResult reply of
        Err SolverTimeout ->
            True

        Err _ ->
            False

        Ok output ->
            status output == Undecided


hexValue : Char -> Maybe Int
hexValue letter =
    let
        code =
            Char.toCode (Char.toLower letter)
    in
    if code >= 48 && code <= 57 then
        Just (code - 48)

    else if code >= 97 && code <= 102 then
        Just (code - 87)

    else
        Nothing


isHexDigit : Char -> Bool
isHexDigit letter =
    case hexValue letter of
        Just _ ->
            True

        Nothing ->
            False


multiplyAdd : Int -> List Int -> List Int
multiplyAdd nibble digits =
    let
        step digit ( found, incoming ) =
            let
                total =
                    digit * 16 + incoming
            in
            ( found ++ [ modBy 10 total ], total // 10 )

        ( afterDigits, leftover ) =
            List.foldl step ( [], nibble ) digits

        flush remaining acc =
            if remaining == 0 then
                acc

            else
                flush (remaining // 10) (acc ++ [ modBy 10 remaining ])
    in
    flush leftover afterDigits


hexToDecimal : String -> Maybe String
hexToDecimal hexDigits =
    if String.isEmpty hexDigits || not (String.all isHexDigit hexDigits) then
        Nothing

    else
        let
            little =
                hexDigits
                    |> String.toList
                    |> List.foldl
                        (\letter found ->
                            case hexValue letter of
                                Just nibble ->
                                    multiplyAdd nibble found

                                Nothing ->
                                    found
                        )
                        [ 0 ]
        in
        Just (decimalFromDigits little)


unsignedToSigned : String -> String
unsignedToSigned unsigned =
    if compareDecimal unsigned high /= GT then
        unsigned

    else
        "-" ++ subtractDecimal size unsigned


answerPair : String -> Maybe ( String, String )
answerPair text =
    case String.uncons text of
        Just ( '(', afterOpen ) ->
            let
                ( name, afterName ) =
                    takeWord afterOpen
            in
            if String.isEmpty name then
                Nothing

            else
                let
                    trimmed =
                        String.trimLeft afterName
                in
                if String.length trimmed == String.length afterName then
                    Nothing

                else
                    let
                        ( value, _ ) =
                            takeWord trimmed
                    in
                    if String.isEmpty value then
                        Nothing

                    else
                        Just ( name, value )

        _ ->
            Nothing


assignmentsInReply : String -> Dict String String
assignmentsInReply reply =
    String.indexes "(" reply
        |> List.foldl
            (\index found ->
                case answerPair (String.dropLeft index reply) of
                    Just ( name, value ) ->
                        Dict.insert name value found

                    Nothing ->
                        found
            )
            Dict.empty


modelInputs : Plan -> Dict String String -> Result Reason (List String)
modelInputs plan found =
    let
        valueOf slot isBit =
            let
                name =
                    "v" ++ String.fromInt slot
            in
            case Dict.get name found of
                Nothing ->
                    Err (Unsupported "z3 returned no value for an input")

                Just raw ->
                    if isBit then
                        Ok
                            (if raw == "true" then
                                "1"

                             else
                                "0"
                            )

                    else if String.startsWith "#x" raw then
                        case hexToDecimal (String.dropLeft 2 raw) of
                            Just unsigned ->
                                Ok (unsignedToSigned unsigned)

                            Nothing ->
                                Err (ProverBug ("z3 query failed: invalid model value " ++ raw))

                    else
                        Err (ProverBug ("z3 query failed: invalid model value " ++ raw))

        collect results =
            List.foldr
                (\item done ->
                    case ( item, done ) of
                        ( Err reason, _ ) ->
                            Err reason

                        ( Ok value, Ok values ) ->
                            Ok (value :: values)

                        ( Ok _, Err reason ) ->
                            Err reason
                )
                (Ok [])
                results
    in
    plan.bits
        |> List.indexedMap valueOf
        |> collect


modelValue : Dict String String -> String -> Maybe String
modelValue assignments name =
    Dict.get name assignments
        |> Maybe.andThen
            (\raw ->
                if raw == "true" || raw == "false" then
                    Just raw

                else if String.startsWith "#x" raw then
                    hexToDecimal (String.dropLeft 2 raw) |> Maybe.map unsignedToSigned

                else
                    Nothing
            )


outcomeOfReply : Definition -> Plan -> Translate.Question -> String -> Outcome
outcomeOfReply root plan question reply =
    case answerResult reply of
        Err reason ->
            Incomplete root.name (siteOf root.body) reason

        Ok output ->
            case status output of
                Unsatisfiable ->
                    Valid

                Satisfiable ->
                    if question.hasFunctionInputs then
                        Incomplete root.name (siteOf root.body) FunctionModelUnconfirmed

                    else
                        let
                            assignments =
                                assignmentsInReply output
                        in
                        case modelInputs plan assignments of
                            Ok values ->
                                Counterexample values (ForeignModel.example (modelValue assignments) question.foreign)

                            Err reason ->
                                Incomplete root.name (siteOf root.body) reason

                Undecided ->
                    Incomplete root.name (siteOf root.body) SolverUndecided


valueRequest : Plan -> ForeignModel.Request -> String
valueRequest plan foreign =
    let
        inputs =
            List.indexedMap (\slot _ -> "v" ++ String.fromInt slot) plan.bits

        names =
            inputs ++ List.filter (not << String.startsWith "v") (ForeignModel.names foreign)
    in
    if List.isEmpty names then
        ""

    else
        "(get-value (" ++ String.join " " names ++ "))\n"


exactAsking : Effort -> Definition -> Plan -> Translate.Question -> String -> Asking Outcome
exactAsking effort root plan question prefix =
    let
        script check =
            prefix ++ "\n" ++ check ++ "\n" ++ valueRequest plan question.foreign
    in
    Asking.ask (Asking.Solve effort.milliseconds (script "(check-sat-using smt)"))
        |> Asking.andThen
            (\firstReply ->
                if isUndecidedAnswer firstReply && effort.asksTwice then
                    Asking.ask (Asking.Solve effort.milliseconds (script "(check-sat)"))
                        |> Asking.map (outcomeOfReply root plan question)

                else
                    Asking.answered (outcomeOfReply root plan question firstReply)
            )


factsAsking : Effort -> Plan -> Term -> Terms -> Asking (Maybe Outcome)
factsAsking effort plan violation terms =
    Asking.ask (Asking.Solve effort.milliseconds (withFactsScript effort plan violation terms))
        |> Asking.map
            (\reply ->
                case answerResult reply of
                    Ok output ->
                        if status output == Unsatisfiable then
                            Just Valid

                        else
                            Nothing

                    Err _ ->
                        Nothing
            )


firstDecided : List (Maybe Outcome) -> Outcome -> Outcome
firstDecided answers otherwise =
    case List.filterMap identity answers of
        first :: _ ->
            first

        [] ->
            otherwise


{-| What is not proved when some path was not followed is unknown because of that path.
-}
withDoubt : Maybe Stop -> Outcome -> Outcome
withDoubt notFollowed outcome =
    case ( notFollowed, outcome ) of
        ( Just { name, site, reason }, Counterexample values _ ) ->
            Doubtful values name site reason

        ( Just { name, site, reason }, Incomplete _ _ _ ) ->
            Incomplete name site reason

        _ ->
            outcome


{-| Asks the solver whether the property can fail.
-}
solve : Effort -> Context -> Definition -> Plan -> Asking Outcome
solve effort context root plan =
    let
        how =
            if plan.isBounded then
                "writing the calls out in place, for small lists and trees"

            else
                "writing the calls out in place"

        names =
            case root.body of
                Expr _ _ (Lambda parameters _) ->
                    Readable.namesOf parameters

                _ ->
                    []

        given values name shape =
            name ++ " = " ++ Inputs.show { plan | arguments = [ shape ] } values

        outcomeText outcome =
            case outcome of
                Valid ->
                    "proved"

                Counterexample values _ ->
                    case List.map2 (given values) names plan.arguments of
                        [] ->
                            "z3 found it false"

                        shown ->
                            "z3 found it false for " ++ String.join ", " shown

                Doubtful _ _ _ reason ->
                    "not proved: " ++ Wording.reasonText reason

                Incomplete _ _ SolverUndecided ->
                    "z3 found neither a proof nor an example"

                Incomplete _ _ reason ->
                    "not asked: " ++ Wording.reasonText reason

        asking =
            solving effort context root plan
    in
    -- The steps of an induction are many, and none of them says what the user wrote.
    if context.isStep then
        asking

    else
        Explained.attempt context.explaining context.definitions root how outcomeText asking


solving : Effort -> Context -> Definition -> Plan -> Asking Outcome
solving effort context root plan =
    case Translate.question context root plan of
        Err ( name, site, reason ) ->
            Asking.answered (Incomplete name site reason)

        Ok question ->
            if isTooLarge question.terms then
                Asking.answered
                    (Incomplete root.name (siteOf root.body) (TermBudget Scalar.maximumTermCharacters Scalar.maximumTerms))

            else
                let
                    ( assumed, termsAssumed ) =
                        List.foldl
                            (\assumption ( current, currentTerms ) ->
                                let
                                    ( next, nextTerms ) =
                                        conjoin current assumption currentTerms
                                in
                                ( next, nextTerms )
                            )
                            ( Yes, question.terms )
                            question.terms.assumptions

                    ( violation, termsFinal ) =
                        conjoin question.violation assumed termsAssumed
                in
                if violation == No then
                    Asking.answered Valid

                else if isTooLarge termsFinal then
                    Asking.answered
                        (Incomplete root.name (siteOf root.body) (TermBudget Scalar.maximumTermCharacters Scalar.maximumTerms))

                else
                    let
                        prefix =
                            scriptPrefix effort plan termsFinal violation

                        exact =
                            exactAsking effort root plan question prefix

                        fallback =
                            Incomplete root.name (siteOf root.body) SolverUndecided
                    in
                    if Dict.isEmpty termsFinal.slow then
                        exact |> Asking.map (withDoubt question.notFollowed)

                    else
                        Asking.all
                            [ factsAsking effort plan violation termsFinal
                            , exact |> Asking.map Just
                            ]
                            |> Asking.map (\answers -> firstDecided answers fallback)
                            |> Asking.map (withDoubt question.notFollowed)
