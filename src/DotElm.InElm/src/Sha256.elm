module Sha256 exposing (sha256Prefix)

import Array exposing (Array)
import Bitwise


{-| The first 128 bits of the SHA-256 of a text, in hex digits.
-}
sha256Prefix : String -> String
sha256Prefix text =
    text
        |> utf8Bytes
        |> digest
        |> List.take 4
        |> List.map wordHex
        |> String.concat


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


digest : List Int -> List Int
digest bytes =
    let
        initial =
            { first = 0x6A09E667
            , second = 0xBB67AE85
            , third = 0x3C6EF372
            , fourth = 0xA54FF53A
            , fifth = 0x510E527F
            , sixth = 0x9B05688C
            , seventh = 0x1F83D9AB
            , eighth = 0x5BE0CD19
            }

        final =
            paddedBytes bytes |> chunks |> List.foldl (\chunk working -> compress working chunk) initial
    in
    [ final.first
    , final.second
    , final.third
    , final.fourth
    , final.fifth
    , final.sixth
    , final.seventh
    , final.eighth
    ]


type alias Working =
    { first : Int
    , second : Int
    , third : Int
    , fourth : Int
    , fifth : Int
    , sixth : Int
    , seventh : Int
    , eighth : Int
    }


paddedBytes : List Int -> List Int
paddedBytes bytes =
    let
        count =
            List.length bytes

        bits =
            count * 8

        high =
            bits // 4294967296

        low =
            modBy 4294967296 bits

        zeros =
            modBy 64 (55 - modBy 64 count)
    in
    bytes
        ++ [ 128 ]
        ++ List.repeat zeros 0
        ++ fourBytes high
        ++ fourBytes low


fourBytes : Int -> List Int
fourBytes value =
    [ modBy 256 (value // 16777216)
    , modBy 256 (value // 65536)
    , modBy 256 (value // 256)
    , modBy 256 value
    ]


chunks : List Int -> List (List Int)
chunks bytes =
    if List.isEmpty bytes then
        []

    else
        List.take 64 bytes :: chunks (List.drop 64 bytes)


compress : Working -> List Int -> Working
compress start chunk =
    let
        schedule =
            buildSchedule (wordsOf chunk)

        step index working =
            round schedule index working
    in
    List.range 0 63 |> List.foldl step start


wordsOf : List Int -> List Int
wordsOf bytes =
    if List.isEmpty bytes then
        []

    else
        wordOf (List.take 4 bytes) :: wordsOf (List.drop 4 bytes)


wordOf : List Int -> Int
wordOf bytes =
    bytes |> List.foldl (\byte value -> modBy 4294967296 (value * 256 + byte)) 0


buildSchedule : List Int -> Array Int
buildSchedule words =
    List.range 0 63
        |> List.foldl
            (\index schedule ->
                if index < 16 then
                    schedule

                else
                    let
                        wordAt offset =
                            Array.get (index - offset) schedule |> Maybe.withDefault 0

                        value =
                            addMany
                                [ smallSigma1 (wordAt 2)
                                , wordAt 7
                                , smallSigma0 (wordAt 15)
                                , wordAt 16
                                ]
                    in
                    Array.push value schedule
            )
            (Array.fromList words)


round : Array Int -> Int -> Working -> Working
round schedule index working =
    let
        scheduleWord =
            Array.get index schedule |> Maybe.withDefault 0

        constant =
            shaConstants |> List.drop index |> List.head |> Maybe.withDefault 0

        sigmaOne =
            bigSigma1 working.fifth

        choice =
            choose working.fifth working.sixth working.seventh

        tempOne =
            addMany
                [ working.eighth
                , sigmaOne
                , choice
                , constant
                , scheduleWord
                ]

        sigmaZero =
            bigSigma0 working.first

        majority =
            majorityOf working.first working.second working.third

        tempTwo =
            add32 sigmaZero majority
    in
    { first = add32 tempOne tempTwo
    , second = working.first
    , third = working.second
    , fourth = working.third
    , fifth = add32 working.fourth tempOne
    , sixth = working.fifth
    , seventh = working.sixth
    , eighth = working.seventh
    }


add32 : Int -> Int -> Int
add32 first second =
    modBy 4294967296 (first + second)


addMany : List Int -> Int
addMany values =
    values |> List.foldl add32 0


normalize : Int -> Int
normalize value =
    let
        low =
            Bitwise.and 0xFFFFFFFF value
    in
    if low < 0 then
        low + 0x0000000100000000

    else
        low


xor32 : Int -> Int -> Int
xor32 first second =
    normalize (Bitwise.xor first second)


and32 : Int -> Int -> Int
and32 first second =
    normalize (Bitwise.and first second)


not32 : Int -> Int
not32 value =
    normalize (Bitwise.complement value)


rotateRight : Int -> Int -> Int
rotateRight count value =
    normalize
        (Bitwise.or
            (Bitwise.shiftRightZfBy count value)
            (Bitwise.shiftLeftBy (32 - count) value)
        )


shiftRight : Int -> Int -> Int
shiftRight count value =
    normalize (Bitwise.shiftRightZfBy count value)


choose : Int -> Int -> Int -> Int
choose first second third =
    xor32 (and32 first second) (and32 (not32 first) third)


majorityOf : Int -> Int -> Int -> Int
majorityOf first second third =
    xor32 (xor32 (and32 first second) (and32 first third)) (and32 second third)


smallSigma0 : Int -> Int
smallSigma0 value =
    xor32 (rotateRight 7 value)
        (xor32 (rotateRight 18 value) (shiftRight 3 value))


smallSigma1 : Int -> Int
smallSigma1 value =
    xor32 (rotateRight 17 value)
        (xor32 (rotateRight 19 value) (shiftRight 10 value))


bigSigma0 : Int -> Int
bigSigma0 value =
    xor32 (rotateRight 2 value)
        (xor32 (rotateRight 13 value) (rotateRight 22 value))


bigSigma1 : Int -> Int
bigSigma1 value =
    xor32 (rotateRight 6 value)
        (xor32 (rotateRight 11 value) (rotateRight 25 value))


wordHex : Int -> String
wordHex word =
    List.range 0 7
        |> List.map
            (\position ->
                modBy 16 (Bitwise.shiftRightZfBy (28 - 4 * position) word)
                    |> hexNibble
            )
        |> String.concat


hexNibble : Int -> String
hexNibble value =
    if value < 10 then
        String.fromInt value

    else
        String.fromChar (Char.fromCode (55 + value))


shaConstants : List Int
shaConstants =
    [ 0x428A2F98
    , 0x71374491
    , 0xB5C0FBCF
    , 0xE9B5DBA5
    , 0x3956C25B
    , 0x59F111F1
    , 0x923F82A4
    , 0xAB1C5ED5
    , 0xD807AA98
    , 0x12835B01
    , 0x243185BE
    , 0x550C7DC3
    , 0x72BE5D74
    , 0x80DEB1FE
    , 0x9BDC06A7
    , 0xC19BF174
    , 0xE49B69C1
    , 0xEFBE4786
    , 0x0FC19DC6
    , 0x240CA1CC
    , 0x2DE92C6F
    , 0x4A7484AA
    , 0x5CB0A9DC
    , 0x76F988DA
    , 0x983E5152
    , 0xA831C66D
    , 0xB00327C8
    , 0xBF597FC7
    , 0xC6E00BF3
    , 0xD5A79147
    , 0x06CA6351
    , 0x14292967
    , 0x27B70A85
    , 0x2E1B2138
    , 0x4D2C6DFC
    , 0x53380D13
    , 0x650A7354
    , 0x766A0ABB
    , 0x81C2C92E
    , 0x92722C85
    , 0xA2BFE8A1
    , 0xA81A664B
    , 0xC24B8B70
    , 0xC76C51A3
    , 0xD192E819
    , 0xD6990624
    , 0xF40E3585
    , 0x106AA070
    , 0x19A4C116
    , 0x1E376C08
    , 0x2748774C
    , 0x34B0BCB5
    , 0x391C0CB3
    , 0x4ED8AA4A
    , 0x5B9CCA4F
    , 0x682E6FF3
    , 0x748F82EE
    , 0x78A5636F
    , 0x84C87814
    , 0x8CC70208
    , 0x90BEFFFA
    , 0xA4506CEB
    , 0xBEF9A3F7
    , 0xC67178F2
    ]
