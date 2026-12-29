module Simulate exposing (test, check, powerCutDuring)

{-| Tests of tasks in a simulated computer. Its clock skips the waiting, its disk is empty at first, and a number, the
seed, decides which of the things that are ready goes first and what goes wrong. The same seed gives the same run again.

    suite : Test
    suite =
        Simulate.test "a confirmed order survives a power cut" <| do
            confirmed <- Simulate.powerCutDuring [ save "tea", save "coffee" ]
            saved <- Orders.all
            Simulate.check "nothing confirmed is lost"
                (List.all (\name -> List.member name saved) confirmed)

    save : String -> Task String String
    save name =
        Orders.add name |> Task.map (\_ -> name)

@docs test, check, powerCutDuring

-}

import Expect
import Simulate.Run as Run
import Task exposing (Task)
import Test exposing (Test)


{-| Runs the task with 200 seeds, each time in a new computer. The test fails when the task fails for one of them, and
shows what happened in that run. A failure that you expect has to be handled in the task, as with `Task.onError`.
-}
test : String -> Task String () -> Test
test name work =
    Test.test name <|
        \_ ->
            case Run.run work of
                "" ->
                    Expect.pass

                problem ->
                    Expect.fail problem


{-| Fails with this text unless it is true.
-}
check : String -> Bool -> Task String ()
check what isTrue =
    if isTrue then
        Task.succeed ()

    else
        Task.fail what


{-| Does these one after another until the power goes off at a moment that the seed picks. Then the computer starts
again, with what was safe on its disk. The result is what those gave that were done before that.

The test also fails when they never change anything, as then the power could not go off in the middle.

-}
powerCutDuring : List (Task x a) -> Task x (List a)
powerCutDuring works =
    needs Simulate
    Run.powerCutDuring works
