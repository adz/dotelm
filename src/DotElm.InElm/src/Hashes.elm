module Hashes exposing (hash, quick)

{-| A short fingerprint of text: the low and high 32 bits of a 64-bit FNV-1a hash, in sixteen hex digits.
-}

import Bitwise


{-| A fingerprint that takes less time, for names inside one program. It is no known kind of hash. The number that
multiplies is larger than any character, so two texts of two characters never get the same one.
-}
quick : String -> String
quick text =
    [ remainder 2199023255531 text, remainder 2199023254529 text ] |> List.map inLetters |> String.concat


inLetters : Int -> String
inLetters number =
    if number < 62 then
        letterOf number

    else
        inLetters (number // 62) ++ letterOf (modBy 62 number)


letterOf : Int -> String
letterOf number =
    "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ" |> String.slice number (number + 1)


remainder : Int -> String -> Int
remainder size text =
    text |> String.foldl (\letter before -> modBy size (before * 2097169 + Char.toCode letter)) 1


offsetLow : Int
offsetLow =
    0x84222325


offsetHigh : Int
offsetHigh =
    0xCBF29CE4


primeLow : Int
primeLow =
    0x01B3


primeHigh : Int
primeHigh =
    0x0100


modulus : Int
modulus =
    4294967296


hash : String -> String
hash text =
    let
        ( low, high ) =
            text |> utf8Bytes |> List.foldl mix ( offsetLow, offsetHigh )
    in
    wordHex high ++ wordHex low


mix : Int -> ( Int, Int ) -> ( Int, Int )
mix byte ( low, high ) =
    let
        mixed =
            low |> Bitwise.xor byte |> normalized

        product =
            mixed * primeLow

        nextLow =
            modBy modulus product

        carry =
            product // modulus

        nextHigh =
            modBy modulus (high * primeLow + mixed * primeHigh + carry)
    in
    ( nextLow, nextHigh )


normalized : Int -> Int
normalized value =
    let
        low =
            Bitwise.and 0xFFFFFFFF value
    in
    if low < 0 then
        low + modulus

    else
        low


wordHex : Int -> String
wordHex word =
    List.range 0 7
        |> List.map
            (\position ->
                let
                    nibble =
                        modBy 16 (word // powerOfSixteen (7 - position))
                in
                nibbleHex nibble
            )
        |> String.concat


powerOfSixteen : Int -> Int
powerOfSixteen exponent =
    List.range 1 exponent |> List.foldl (\_ total -> total * 16) 1


nibbleHex : Int -> String
nibbleHex value =
    if value < 10 then
        String.fromInt value

    else
        String.fromChar (Char.fromCode (55 + value))


utf8Bytes : String -> List Int
utf8Bytes text =
    text |> String.toList |> List.concatMap encodeCharacter


encodeCharacter : Char -> List Int
encodeCharacter letter =
    let
        code =
            Char.toCode letter
    in
    if code < 0x80 then
        [ code ]

    else if code < 0x0800 then
        [ 0xC0 + code // 64
        , 0x80 + modBy 64 code
        ]

    else if code < 0x00010000 then
        [ 0xE0 + code // 4096
        , 0x80 + modBy 64 (code // 64)
        , 0x80 + modBy 64 code
        ]

    else
        [ 0xF0 + code // 262144
        , 0x80 + modBy 64 (code // 4096)
        , 0x80 + modBy 64 (code // 64)
        , 0x80 + modBy 64 code
        ]
