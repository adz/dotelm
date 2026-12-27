module Proof.SamplingTests exposing (all)

import Proof.Sampling as Sampling exposing (Trouble(..))


all : List ( String, Bool )
all =
    [ ( "a case that is false is a counterexample", falseCase )
    , ( "another fault is a counterexample", faultyCase )
    , ( "calls that go too deep are no counterexample", deepCase )
    , ( "what ran before the time was over counts", slowCase )
    ]


falseCase : Bool
falseCase =
    Sampling.replayOf "3 2 failed returned False in compiled code"
        == { ran = 3, met = 2, trouble = Failed "returned False in compiled code" }


faultyCase : Bool
faultyCase =
    Sampling.replayOf "1 1 failed F001: overflow in + at Main:3:5"
        == { ran = 1, met = 1, trouble = Failed "F001: overflow in + at Main:3:5" }


deepCase : Bool
deepCase =
    Sampling.replayOf "3 2 failed F007: calls that did not end at Main:3:5"
        == { ran = 2
           , met = 1
           , trouble = Unavailable "a case needs calls that go too deep; recursion needs a bound"
           }


slowCase : Bool
slowCase =
    Sampling.replayOf "2 2 unavailable it took too long"
        == { ran = 2, met = 2, trouble = Unavailable "it took too long" }
