module FlatArray exposing
    ( FlatArray
    , empty, initialize, repeat, fromList
    , length, isEmpty, get, toList
    , set, push, append, slice
    , map, indexedMap, foldl, foldr
    )

{-| An array in one block of memory, for programs that change many items one after another: a grid, a buffer, a table of
counts. The functions have the names and meanings of those in `Array`.

A change writes into the block when nothing else has the array any more, as when each step hands the new array to the
next. When something still has the old one, a change copies the whole block. `Array` copies only a small part, so use
that when old versions are kept.

@docs FlatArray
@docs empty, initialize, repeat, fromList
@docs length, isEmpty, get, toList
@docs set, push, append, slice
@docs map, indexedMap, foldl, foldr

-}

import Elm.JsArray as Block exposing (JsArray)


{-| An array in one block of memory.
-}
type FlatArray a
    = FlatArray (JsArray a)


{-| An array without items.
-}
empty : FlatArray a
empty =
    FlatArray Block.empty


{-| An array of a length, with an item made from each index. A length below zero counts as zero.

    initialize 4 (\n -> n * n) |> toList
    --> [ 0, 1, 4, 9 ]

-}
initialize : Int -> (Int -> a) -> FlatArray a
initialize size make =
    FlatArray (Block.initialize (max 0 size) 0 make)


{-| An array with the same item in each place.
-}
repeat : Int -> a -> FlatArray a
repeat size item =
    initialize size (\_ -> item)


{-| An array of the items of a list.
-}
fromList : List a -> FlatArray a
fromList items =
    FlatArray (Tuple.first (Block.initializeFromList (List.length items) items))


{-| The number of items.
-}
length : FlatArray a -> Int
length (FlatArray block) =
    Block.length block


{-| Whether there are no items.
-}
isEmpty : FlatArray a -> Bool
isEmpty array =
    length array == 0


{-| The item at an index, or `Nothing` when the index is out of range.

    fromList [ "a", "b" ] |> get 1
    --> Just "b"

    fromList [ "a", "b" ] |> get 2
    --> Nothing

-}
get : Int -> FlatArray a -> Maybe a
get index (FlatArray block) =
    if index >= 0 && index < Block.length block then
        Just (Block.unsafeGet index block)

    else
        Nothing


{-| The items as a list.
-}
toList : FlatArray a -> List a
toList array =
    foldr (::) [] array


{-| The array with another item at an index. With an index that is out of range it stays the same.

    fromList [ 1, 2, 3 ] |> set 1 9 |> toList
    --> [ 1, 9, 3 ]

-}
set : Int -> a -> FlatArray a -> FlatArray a
set index item (FlatArray block) =
    if index >= 0 && index < Block.length block then
        FlatArray (Block.unsafeSet index item block)

    else
        FlatArray block


{-| The array with one more item at its end.
-}
push : a -> FlatArray a -> FlatArray a
push item (FlatArray block) =
    FlatArray (Block.push item block)


{-| The items of the first array and then those of the second.

    append (fromList [ 1, 2 ]) (fromList [ 3 ]) |> toList
    --> [ 1, 2, 3 ]

-}
append : FlatArray a -> FlatArray a -> FlatArray a
append first second =
    foldl push first second


{-| The items from one index up to but not including another. An index below zero counts from the end.

    fromList [ 0, 1, 2, 3, 4 ] |> slice 1 -1 |> toList
    --> [ 1, 2, 3 ]

-}
slice : Int -> Int -> FlatArray a -> FlatArray a
slice from to (FlatArray block) =
    let
        size =
            Block.length block

        place index =
            clamp 0
                size
                (if index < 0 then
                    size + index

                 else
                    index
                )

        start =
            place from
    in
    FlatArray (Block.initialize (max 0 (place to - start)) start (\index -> Block.unsafeGet index block))


{-| The array with a function applied to each item.
-}
map : (a -> b) -> FlatArray a -> FlatArray b
map change (FlatArray block) =
    FlatArray (Block.map change block)


{-| The same, with the index of each item.
-}
indexedMap : (Int -> a -> b) -> FlatArray a -> FlatArray b
indexedMap change (FlatArray block) =
    FlatArray (Block.indexedMap change 0 block)


{-| Goes through the items from the first to the last with a state.
-}
foldl : (a -> b -> b) -> b -> FlatArray a -> b
foldl step state (FlatArray block) =
    Block.foldl step state block


{-| Goes through the items from the last to the first with a state.
-}
foldr : (a -> b -> b) -> b -> FlatArray a -> b
foldr step state (FlatArray block) =
    Block.foldr step state block
