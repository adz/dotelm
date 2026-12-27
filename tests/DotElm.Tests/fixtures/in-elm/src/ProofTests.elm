module ProofTests exposing (failing)

{-| What the prover's parts do, each by itself.
-}

import MissingTests
import Proof.ContractsTests
import Proof.EmptinessTests
import Proof.InductionTests
import Proof.InputsTests
import Proof.NarrowedTests
import Proof.OpenedTests
import Proof.PromisesTests
import Proof.RulesTests
import Proof.SamplingTests
import Proof.SolverTests
import Proof.TranslateTests
import Proof.TypeRulesTests
import WatchedTests


{-| The names of the tests that fail, each on a line.
-}
failing : String -> String
failing _ =
    let
        failingIn ( part, tests ) =
            tests |> List.filter (Tuple.second >> not) |> List.map (\( name, _ ) -> part ++ ": " ++ name)
    in
    [ ( "Contracts", Proof.ContractsTests.all )
    , ( "Emptiness", Proof.EmptinessTests.all )
    , ( "Induction", Proof.InductionTests.all )
    , ( "Inputs", Proof.InputsTests.all )
    , ( "Narrowed", Proof.NarrowedTests.all )
    , ( "Opened", Proof.OpenedTests.all )
    , ( "Promises", Proof.PromisesTests.all )
    , ( "Rules", Proof.RulesTests.all )
    , ( "Sampling", Proof.SamplingTests.all )
    , ( "Solver", Proof.SolverTests.all )
    , ( "Translate", Proof.TranslateTests.all )
    , ( "TypeRules", Proof.TypeRulesTests.all )
    , ( "Missing", MissingTests.all )
    , ( "Watched", WatchedTests.all )
    ]
        |> List.concatMap failingIn
        |> String.join "\n"
