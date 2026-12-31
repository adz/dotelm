module Table exposing
    ( Table
    , anyMarked
    , areHalves
    , blank
    , isMarked
    , isWithin
    , mark
    , markAddsNumber
    , markAddsToAll
    , sizeOf
    )

{-| Which of the numbers from 0 up to a size are marked. A program in Dafny has an array for this, which it changes in
place. Here marking a number gives a new table that shares all but one path with the old one.

A table has two halves, for the low and the high numbers, down to one number. `sizes` has its size and those of its
halves: `[ 8, 4, 2 ]` for the numbers from 0 to 7.

-}


type Table
    = Blank
    | Marked
    | Halves Table Table


blank : Table
blank =
    Blank


sizeOf : List Int -> Int
sizeOf sizes =
    case sizes of
        [] ->
            1

        size :: _ ->
            size


areHalves : List Int -> Bool
areHalves sizes =
    case sizes of
        [] ->
            True

        size :: smaller ->
            size >= 2 && size // 2 == sizeOf smaller && size - size // 2 == sizeOf smaller && areHalves smaller


isWithin : Int -> Int -> Bool
isWithin size number =
    0 <= number && number < size


isMarked : List Int -> Int -> Table -> Bool
isMarked sizes number table =
    requires areHalves sizes && isWithin (sizeOf sizes) number
    ensures table /= Blank || not result
    case sizes of
        [] ->
            table == Marked

        size :: smaller ->
            isMarked smaller (placeInHalf size number) (halfWith size number table)


mark : List Int -> Int -> Table -> Table
mark sizes number table =
    requires areHalves sizes && isWithin (sizeOf sizes) number
    ensures isMarked sizes number result
    case sizes of
        [] ->
            Marked

        size :: smaller ->
            let
                marked =
                    mark smaller (placeInHalf size number) (halfWith size number table)
            in
            if number < size // 2 then
                Halves marked (high table)

            else
                Halves (low table) marked


placeInHalf : Int -> Int -> Int
placeInHalf size number =
    requires size >= 2
    if number < size // 2 then
        number

    else
        number - size // 2


halfWith : Int -> Int -> Table -> Table
halfWith size number table =
    if number < size // 2 then
        low table

    else
        high table


low : Table -> Table
low table =
    case table of
        Halves half _ ->
            half

        _ ->
            Blank


high : Table -> Table
high table =
    case table of
        Halves _ half ->
            half

        _ ->
            Blank



-- FOR PROOFS
-- No program calls these. Each is a lemma: its `ensures` is what it says, and its calls are the steps of the proof.
-- A condition that needs one calls it.


markAddsNumber : List Int -> Int -> Int -> Table -> Bool
markAddsNumber sizes number other table =
    requires areHalves sizes && isWithin (sizeOf sizes) number && isWithin (sizeOf sizes) other
    ensures result && isMarked sizes other (mark sizes number table) == (other == number || isMarked sizes other table)
    case sizes of
        [] ->
            True

        size :: smaller ->
            markAddsNumber smaller (placeInHalf size number) (placeInHalf size other) (halfWith size number table)


anyMarked : List Int -> Table -> List Int -> Bool
anyMarked sizes table values =
    requires areHalves sizes && List.all (isWithin (sizeOf sizes)) values
    ensures table /= Blank || not result
    case values of
        [] ->
            False

        value :: later ->
            isMarked sizes value table || anyMarked sizes table later


markAddsToAll : List Int -> Int -> Table -> List Int -> Bool
markAddsToAll sizes number table values =
    requires areHalves sizes && isWithin (sizeOf sizes) number && List.all (isWithin (sizeOf sizes)) values
    ensures
        result
            && anyMarked sizes (mark sizes number table) values
            == (List.member number values || anyMarked sizes table values)
    case values of
        [] ->
            True

        value :: later ->
            markAddsNumber sizes number value table && markAddsToAll sizes number table later
