module Fuzz exposing (Fuzzer, examples, intRange, pair)

{-| The same examples every time: the ends of the range, then 100 scattered over it. -}


type Fuzzer a
    = Fuzzer (List a) (Int -> a)


intRange : Int -> Int -> Fuzzer Int
intRange low high =
    Fuzzer [ low, high ] (\seed -> low + modBy (high - low + 1) (scatter seed))


pair : Fuzzer a -> Fuzzer b -> Fuzzer ( a, b )
pair (Fuzzer firstEnds first) (Fuzzer secondEnds second) =
    Fuzzer
        (List.concatMap (\a -> List.map (\b -> ( a, b )) secondEnds) firstEnds)
        (\seed -> ( first seed, second (scatter seed) ))


scatter : Int -> Int
scatter seed =
    modBy 2147483647 (modBy 2147483647 (seed * 48271 + 11) * 48271)


examples : Fuzzer a -> List ( Int, a )
examples (Fuzzer ends make) =
    List.indexedMap (\index end -> ( -index - 1, end )) ends
        ++ List.map (\seed -> ( seed, make seed )) (List.range 1 100)
