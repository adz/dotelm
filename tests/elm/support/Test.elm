module Test exposing (Report, Test, describe, fuzz, fuzz2, reports, test)

{-| As much of elm-test as elm/core's own tests use.
-}

import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer)


type Test
    = Group String (List Test)
    | Case String (() -> Expectation)


{-| A test's full name, and what was wrong.
-}
type alias Report =
    { name : String, problem : Maybe String }


describe : String -> List Test -> Test
describe =
    Group


test : String -> (() -> Expectation) -> Test
test =
    Case


fuzz : Fuzzer a -> String -> (a -> Expectation) -> Test
fuzz fuzzer name check =
    Case name (\_ -> firstProblem check (Fuzz.examples fuzzer))


fuzz2 : Fuzzer a -> Fuzzer b -> String -> (a -> b -> Expectation) -> Test
fuzz2 first second name check =
    fuzz (Fuzz.pair first second) name (\( a, b ) -> check a b)


firstProblem : (a -> Expectation) -> List ( Int, a ) -> Expectation
firstProblem check examples =
    case examples of
        [] ->
            Expect.pass

        ( seed, example ) :: rest ->
            case Expect.problem (check example) of
                Nothing ->
                    firstProblem check rest

                Just text ->
                    Expect.fail (text ++ " (for " ++ Debug.toString example ++ ", example " ++ String.fromInt seed ++ ")")


reports : Test -> List Report
reports whole =
    gather "" whole


gather : String -> Test -> List Report
gather around one =
    case one of
        Group name inside ->
            List.concatMap (gather (around ++ name ++ " / ")) inside

        Case name check ->
            [ { name = around ++ name, problem = Expect.problem (check ()) } ]
