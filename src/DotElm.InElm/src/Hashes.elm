module Hashes exposing (hash)

{-| A short fingerprint of text: the low and high 32 bits of a 64-bit FNV-1a hash, in sixteen hex digits.
-}

import Bitwise


offsetLow : Int
offsetLow =
    0x84222325


offsetHigh : Int
offsetHigh =
    0xCBF29CE4


primeLow : Int
primeLow =
    0x000001B3


primeHigh : Int
primeHigh =
    0x00000100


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
