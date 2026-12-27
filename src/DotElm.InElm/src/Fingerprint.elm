module Fingerprint exposing (fingerprint)

{-| Tells texts apart, for what the tool remembers between two checks. It is quick, and no protection against somebody
who wants two texts with the same one: 54 bits, so that two of a million texts share one less than once in 10,000 times.
-}


fingerprint : String -> String
fingerprint text =
    text
        |> String.foldl (\letter sum -> modBy largePrime (sum * 131 + Char.toCode letter)) (String.length text)
        |> String.fromInt


{-| 2^54 - 33. The sum times 131 still fits in an Int.
-}
largePrime : Int
largePrime =
    18014398509481951
