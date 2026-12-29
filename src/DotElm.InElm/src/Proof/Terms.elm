module Proof.Terms exposing (Term(..), Terms, Use, UseKind(..), none, textOf)

{-| What is asked of the solver, in the order it has to be read. Terms that are the same are written once.
-}

import Array exposing (Array)
import Dict exposing (Dict)
import Set exposing (Set)


{-| A whole number is in decimal. A `Name` is an input, an unknown, or a step.
-}
type Term
    = Yes
    | No
    | Whole String
    | Name String


{-| A multiplication or division that takes the solver long to work out exactly.
-}
type alias Use =
    { name : String, kind : UseKind, left : String, right : String }


type UseKind
    = {- The name of whether it is too large. -} Product String {- The name of the answer, which is 0 when the divisor is. -}
    | Quotient String
    | RemainderUse
    | ModuloUse


{-| `steps` has for each step whether it is a Bool, and its text; step 3 is called `s3`. `shared` has the step of a text
that was seen before, with `b` or `i` before it for its type. `opposites` and `conjuncts` are by the name of a term.
-}
type alias Terms =
    { steps : Array ( Bool, String )
    , shared : Dict String String
    , opposites : Dict String String
    , conjuncts : Dict String (Set String)
    , choices : Dict String ( Term, Term, Term )
    , slow : Dict String Use
    , assumptions : List Term
    , characters : Int
    , unknowns : Int
    }


none : Terms
none =
    { steps = Array.empty
    , shared = Dict.empty
    , opposites = Dict.empty
    , conjuncts = Dict.empty
    , choices = Dict.empty
    , slow = Dict.empty
    , assumptions = []
    , characters = 0
    , unknowns = 0
    }


{-| As the solver reads it, for numbers of 64 bits.
-}
textOf : Term -> String
textOf term =
    case term of
        Yes ->
            "true"

        No ->
            "false"

        Whole number ->
            if String.startsWith "-" number then
                "(bvneg (_ bv" ++ String.dropLeft 1 number ++ " 64))"

            else
                "(_ bv" ++ number ++ " 64)"

        Name name ->
            name
