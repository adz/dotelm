# FlatArray

In the package dotelm/flat-array. To use it: `dotelm install dotelm/flat-array`

An array in one block of memory, for programs that change many items one after another: a grid, a buffer, a table of
counts. The functions have the names and meanings of those in `Array`.

A change writes into the block when nothing else has the array any more, as when each step hands the new array to the
next. When something still has the old one, a change copies the whole block. `Array` copies only a small part, so use
that when old versions are kept.

## FlatArray

```elm
type FlatArray a
```

An array in one block of memory.

## empty

```elm
empty : FlatArray a
```

An array without items.

## initialize

```elm
initialize : Int -> (Int -> a) -> FlatArray a
```

An array of a length, with an item made from each index. A length below zero counts as zero.

    initialize 4 (\n -> n * n) |> toList
    --> [ 0, 1, 4, 9 ]

## repeat

```elm
repeat : Int -> a -> FlatArray a
```

An array with the same item in each place.

## fromList

```elm
fromList : List a -> FlatArray a
```

An array of the items of a list.

## length

```elm
length : FlatArray a -> Int
```

The number of items.

## isEmpty

```elm
isEmpty : FlatArray a -> Bool
```

Whether there are no items.

## get

```elm
get : Int -> FlatArray a -> Maybe a
```

The item at an index, or `Nothing` when the index is out of range.

    fromList [ "a", "b" ] |> get 1
    --> Just "b"

    fromList [ "a", "b" ] |> get 2
    --> Nothing

## toList

```elm
toList : FlatArray a -> List a
```

The items as a list.

## set

```elm
set : Int -> a -> FlatArray a -> FlatArray a
```

The array with another item at an index. With an index that is out of range it stays the same.

    fromList [ 1, 2, 3 ] |> set 1 9 |> toList
    --> [ 1, 9, 3 ]

## push

```elm
push : a -> FlatArray a -> FlatArray a
```

The array with one more item at its end.

## append

```elm
append : FlatArray a -> FlatArray a -> FlatArray a
```

The items of the first array and then those of the second.

    append (fromList [ 1, 2 ]) (fromList [ 3 ]) |> toList
    --> [ 1, 2, 3 ]

## slice

```elm
slice : Int -> Int -> FlatArray a -> FlatArray a
```

The items from one index up to but not including another. An index below zero counts from the end.

    fromList [ 0, 1, 2, 3, 4 ] |> slice 1 -1 |> toList
    --> [ 1, 2, 3 ]

## map

```elm
map : (a -> b) -> FlatArray a -> FlatArray b
```

The array with a function applied to each item.

## indexedMap

```elm
indexedMap : (Int -> a -> b) -> FlatArray a -> FlatArray b
```

The same, with the index of each item.

## foldl

```elm
foldl : (a -> b -> b) -> b -> FlatArray a -> b
```

Goes through the items from the first to the last with a state.

## foldr

```elm
foldr : (a -> b -> b) -> b -> FlatArray a -> b
```

Goes through the items from the last to the first with a state.
