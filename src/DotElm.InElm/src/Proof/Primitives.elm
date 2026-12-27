module Proof.Primitives exposing (Operation(..), byView, describe, views)

{-| The reviewed primitive vocabulary that proof evaluation, dependency checks and the rule audit share.
-}

import Dict exposing (Dict)
import Set exposing (Set)


type Operation
    = Add
    | Subtract
    | Multiply
    | Divide
    | Remainder
    | Modulo
    | Not
    | And
    | Or
    | Xor
    | Equal
    | NotEqual
    | Compare Bool Bool
    | Cons
    | AnyResult
    | SamplingOnly


entries : List ( String, Operation )
entries =
    [ ( "Elm.Kernel.Basics.add", Add )
    , ( "Elm.Kernel.Basics.sub", Subtract )
    , ( "Elm.Kernel.Basics.mul", Multiply )
    , ( "Elm.Kernel.Basics.idiv", Divide )
    , ( "Elm.Kernel.Basics.modBy", Modulo )
    , ( "Elm.Kernel.Basics.remainderBy", Remainder )
    , ( "Elm.Kernel.Basics.pow", SamplingOnly )
    , ( "Elm.Kernel.Basics.not", Not )
    , ( "Elm.Kernel.Basics.and", And )
    , ( "Elm.Kernel.Basics.or", Or )
    , ( "Elm.Kernel.Basics.xor", Xor )
    , ( "Elm.Kernel.Utils.equal", Equal )
    , ( "Elm.Kernel.Utils.notEqual", NotEqual )
    , ( "Elm.Kernel.Utils.lt", Compare False False )
    , ( "Elm.Kernel.Utils.gt", Compare True False )
    , ( "Elm.Kernel.Utils.le", Compare True True )
    , ( "Elm.Kernel.Utils.ge", Compare False True )
    , ( "Elm.Kernel.List.cons", Cons )
    , ( "Elm.Kernel.String.toInt", AnyResult )
    , ( "Elm.Kernel.String.length", AnyResult )
    , ( "Elm.Kernel.String.contains", AnyResult )
    , ( "Elm.Kernel.String.startsWith", AnyResult )
    , ( "Elm.Kernel.String.endsWith", AnyResult )
    ]


byView : Dict String Operation
byView =
    Dict.fromList entries


views : Set String
views =
    entries |> List.map Tuple.first |> Set.fromList


describe : Operation -> String
describe operation =
    case operation of
        Add ->
            "exact on 64-bit Int; a result outside the Int range is a fault"

        Subtract ->
            "exact on 64-bit Int; a result outside the Int range is a fault"

        Multiply ->
            "exact on 64-bit Int, through a 128-bit product; a result outside the Int range is a fault"

        Divide ->
            "exact: by 0 gives 0, by -1 negates (a fault on the smallest Int), otherwise truncates toward 0"

        Remainder ->
            "exact: the sign of the number; a fault by 0"

        Modulo ->
            "exact: the sign of the divisor; a fault by 0"

        Not ->
            "exact"

        And ->
            "exact"

        Or ->
            "exact"

        Xor ->
            "exact"

        Equal ->
            "exact on the values a proof models"

        NotEqual ->
            "exact on the values a proof models"

        Compare _ _ ->
            "exact on Int, signed"

        Cons ->
            "exact"

        AnyResult ->
            "any value of the result's type, the same one for the same arguments; never a fault"

        SamplingOnly ->
            "not modelled: a property that uses it is tested by running it, never proved"
