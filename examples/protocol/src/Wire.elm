module Wire exposing
    ( Problem
    , Reader
    , andThen
    , exactly
    , fail
    , map
    , map2
    , range
    , read
    , repeat
    , succeed
    , u16
    , u8
    , write16
    , write8
    )

{-| Reading and writing numbers. The same for every grammar.
-}

import Bitwise


{-| What is wrong with a message: the field, which byte, and what was there.
-}
type alias Problem =
    { field : String, at : Int, found : String }


type alias Reader value =
    Cursor -> Result Problem ( value, Cursor )


type alias Cursor =
    { at : Int, left : List Int }


read : Reader value -> List Int -> Result Problem value
read reader bytes =
    case reader { at = 0, left = bytes } of
        Err problem ->
            Err problem

        Ok ( value, cursor ) ->
            if List.isEmpty cursor.left then
                Ok value

            else
                Err
                    { field = "end"
                    , at = cursor.at
                    , found = String.fromInt (List.length cursor.left) ++ " bytes too many"
                    }


u8 : String -> Reader Int
u8 field cursor =
    case cursor.left of
        byte :: left ->
            Ok ( byte, { at = cursor.at + 1, left = left } )

        [] ->
            Err { field = field, at = cursor.at, found = "the end" }


u16 : String -> Reader Int
u16 field =
    map2 (\high low -> high * 256 + low) (u8 field) (u8 field)


range : String -> Int -> Int -> Reader Int -> Reader Int
range field low high reader cursor =
    case reader cursor of
        Ok ( value, next ) ->
            if value >= low && value <= high then
                Ok ( value, next )

            else
                Err { field = field, at = cursor.at, found = String.fromInt value }

        Err problem ->
            Err problem


exactly : String -> Int -> Reader Int -> Reader Int
exactly field value =
    range field value value


repeat : Int -> Reader value -> Reader (List value)
repeat count reader =
    if count <= 0 then
        succeed []

    else
        map2 (::) reader (\cursor -> repeat (count - 1) reader cursor)


succeed : value -> Reader value
succeed value cursor =
    Ok ( value, cursor )


fail : String -> Int -> Reader value
fail field found cursor =
    Err { field = field, at = cursor.at - 1, found = String.fromInt found }


map : (a -> b) -> Reader a -> Reader b
map change reader =
    reader |> andThen (change >> succeed)


map2 : (a -> b -> c) -> Reader a -> Reader b -> Reader c
map2 combine first second =
    first |> andThen (\a -> second |> map (combine a))


andThen : (a -> Reader b) -> Reader a -> Reader b
andThen continue reader cursor =
    case reader cursor of
        Ok ( value, next ) ->
            continue value next

        Err problem ->
            Err problem


write8 : Int -> List Int
write8 value =
    [ value ]


write16 : Int -> List Int
write16 value =
    [ Bitwise.shiftRightZfBy 8 value, Bitwise.and 0xFF value ]
