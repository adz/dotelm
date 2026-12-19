module Test.Runner.Node exposing (TestProgram, run)

{-| elm/core's tests import this and do not use it. -}


type TestProgram
    = TestProgram


run : a -> TestProgram
run _ =
    TestProgram
