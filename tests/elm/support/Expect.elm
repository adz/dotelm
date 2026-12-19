module Expect exposing (Expectation, FloatingPointTolerance(..), equal, fail, lessThan, notEqual, pass, problem, within)


type Expectation
    = Pass
    | Fail String


type FloatingPointTolerance
    = Absolute Float
    | Relative Float
    | AbsoluteOrRelative Float Float


pass : Expectation
pass =
    Pass


fail : String -> Expectation
fail =
    Fail


problem : Expectation -> Maybe String
problem expectation =
    case expectation of
        Pass ->
            Nothing

        Fail text ->
            Just text


when : Bool -> String -> a -> a -> Expectation
when holds wanted expected actual =
    if holds then
        Pass

    else
        Fail ("expected " ++ wanted ++ Debug.toString expected ++ "; found " ++ Debug.toString actual)


equal : a -> a -> Expectation
equal expected actual =
    when (expected == actual) "" expected actual


notEqual : a -> a -> Expectation
notEqual expected actual =
    when (expected /= actual) "something other than " expected actual


lessThan : comparable -> comparable -> Expectation
lessThan limit actual =
    when (actual < limit) "less than " limit actual


within : FloatingPointTolerance -> Float -> Float -> Expectation
within tolerance expected actual =
    let
        absolute by =
            abs (expected - actual) <= by

        relative by =
            abs (expected - actual) <= by * max (abs expected) (abs actual)

        near =
            case tolerance of
                Absolute by ->
                    absolute by

                Relative by ->
                    relative by

                AbsoluteOrRelative first second ->
                    absolute first || relative second
    in
    when near "about " expected actual
