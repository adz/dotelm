module Sly exposing
    ( Even
    , badBranch
    , badCase
    , badCompose
    , badDown
    , badLambda
    , badLet
    , badMake
    , badPair
    , badPick
    , badPipe
    , badRec
    , badStep
    , badSum
    , goodSame
    , goodStep
    )


small : Int -> Int
small n =
    requires n >= 0 && n < 10
    ensures result == n + 1
    n + 1


add : Int -> Int -> Int
add a b =
    requires a < b
    ensures result == a + b
    a + b


type Even =
    invariant (Even n) -> modBy 2 n == 0
    | Even Int


{-| BROKEN in the first branch's inner call.
-}
badBranch : Int -> Int
badBranch n =
    requires n >= 0 && n < 10
    if n > 5 then
        small (small n)

    else
        small n


{-| BROKEN: same line, same arguments but one order is wrong.
-}
badPair : ( Int, Int )
badPair =
    ( add 1 2, add 2 1 )


{-| BROKEN: the pipe fills b, so this is add 5 3.
-}
badPipe : Int
badPipe =
    3 |> add 5


{-| BROKEN: composition ends at 10.
-}
badCompose : Int
badCompose =
    (small >> small) 9


{-| BROKEN: in a let under a shadow-free name.
-}
badLet : Int -> Int
badLet n =
    let
        k =
            small n
    in
    k - 1


{-| BROKEN: the lambda receives 12.
-}
badLambda : List Int
badLambda =
    List.map (\x -> small x) [ 1, 12 ]


{-| BROKEN: the constructor handed on as a value.
-}
badMake : List Int -> List Even
badMake numbers =
    List.map Even numbers


{-| BROKEN: odd after the update.
-}
badStep : Even -> Even
badStep (Even n) =
    Even (n + 1)


{-| Fine, except that the largest even Int plus 2 overflows.
-}
goodStep : Even -> Even
goodStep (Even n) =
    Even (n + 2)


{-| BROKEN: false for 0; recursion must not assume its own claim there.
-}
badRec : Int -> Int
badRec n =
    requires n >= 0
    ensures result > 0
    if n == 0 then
        0

    else
        badRec (n - 1)


{-| BROKEN: the recursive call goes to -1.
-}
badDown : Int -> Int
badDown n =
    requires n >= 0
    ensures result == 0
    if n == 0 then
        badDown (n - 1)

    else
        0


{-| BROKEN: only true for non-empty lists.
-}
badSum : List Int -> Int
badSum items =
    ensures result >= List.length items
    List.length items - 1


{-| Fine.
-}
goodSame : a -> a
goodSame value =
    ensures result == value
    value


{-| BROKEN: plainly the wrong one.
-}
badPick : a -> a -> a
badPick left right =
    ensures result == left
    right


{-| BROKEN: case hides the bad call.
-}
badCase : Maybe Int -> Int
badCase m =
    case m of
        Just x ->
            small x

        Nothing ->
            small 0
