module Spec exposing (suite)

import Control
import Expect
import Tank
import Test exposing (Test, describe, test)


type alias Machine =
    { level : Int, temperature : Int }


simulate : Int -> Machine -> List ( Tank.Inputs, Tank.Outputs )
simulate =
    Control.simulate
        { react = react
        , sense = \machine -> { level = machine.level, temperature = machine.temperature, stopPressed = False }
        , scan = Tank.scan
        , start = Tank.start
        }


react : Tank.Outputs -> Machine -> Machine
react outputs machine =
    { level = change outputs.inlet 2 machine.level
    , temperature = change outputs.heater 3 machine.temperature
    }


change : Bool -> Int -> Int -> Int
change on by value =
    if on then
        value + by

    else
        value - 1


suite : Test
suite =
    describe "an empty, cold tank"
        [ test "fills and gets warm" <|
            \_ ->
                simulate 200 { level = 0, temperature = 10 }
                    |> List.drop 100
                    |> List.all (\( inputs, _ ) -> inputs.level >= 55 && inputs.temperature >= 50)
                    |> Expect.equal True
        , test "is not heated before there is water" <|
            \_ ->
                simulate 10 { level = 0, temperature = 10 }
                    |> List.any (\( _, outputs ) -> outputs.heater)
                    |> Expect.equal False
        , test "is not filled again before the level is below 60" <|
            \_ ->
                let
                    ( _, outputs ) =
                        Tank.start |> Tank.scan { level = 70, temperature = 60, stopPressed = False }
                in
                outputs.inlet |> Expect.equal False
        ]
