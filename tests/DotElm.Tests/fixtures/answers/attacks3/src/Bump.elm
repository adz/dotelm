module Bump exposing
    ( Contract(..)
    , Even
    , Rule
    , bump
    , chained
    , halves
    , later
    , make
    , nested
    , partial
    , plain
    , requiresOnly
    , twice
    , weak
    , wrongFirst
    )

{-| An app's own names, nothing to do with proofs.
-}


type Contract
    = Signed Int
    | Draft


type alias Rule a =
    a -> Bool


bump : Int -> Int
bump n =
    requires n >= 0
    requires n < 10
    ensures result == n + 1
    n + 1


{-| BROKEN: the second call gets 10. Both calls start at the same place.
-}
twice : Int
twice =
    bump 9 |> bump


{-| BROKEN in the last call only.
-}
chained : Int -> Int
chained n =
    requires n == 7
    n |> bump |> bump |> bump |> bump


{-| BROKEN: the outer call gets 10.
-}
nested : Int
nested =
    bump (bump 9)


{-| BROKEN: handed on as a value, so any number can arrive.
-}
partial : List Int -> List Int
partial numbers =
    List.map bump numbers


{-| Fine: the branch guarantees it.
-}
plain : Int -> Int
plain n =
    if n >= 0 && n < 10 then
        bump n

    else
        0


{-| BROKEN: the first ensures is true, the second is not.
-}
weak : Int -> Int
weak n =
    requires n > 0 && n < 100
    ensures result > 0
    ensures result > 1
    n


{-| BROKEN: polymorphic and plainly false.
-}
wrongFirst : a -> a -> Bool
wrongFirst left right =
    ensures result
    left == right


requiresOnly : Int -> Int
requiresOnly n =
    requires n > 5
    n


{-| BROKEN: the call inside ensures breaks requiresOnly's condition.
-}
later : Int -> Int
later n =
    requires n > 0 && n < 100
    ensures result == requiresOnly n
    n


type Even =
    invariant (Even n) -> n /= 3
    invariant (Even n) -> n >= 0
    | Even Int


{-| BROKEN: negative numbers.
-}
make : Int -> Even
make n =
    if n == 3 then
        Even 4

    else
        Even n


{-| BROKEN for 1: conditions that no input can meet must not prove everything.
-}
halves : Int -> Int
halves n =
    requires n > 5
    requires n < 3
    ensures result == 42
    n
