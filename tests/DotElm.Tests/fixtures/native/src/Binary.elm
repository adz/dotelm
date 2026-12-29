module Binary exposing (kept, said, textIn)

{-| What bytes do, as lines. .NET and C must say the same.
-}

import Bytes exposing (Bytes, Endianness(..))
import Bytes.Decode as Decode exposing (Decoder, Step(..))
import Bytes.Encode as Encode exposing (Encoder)


{-| Bytes that hold a text, for a value that waits.
-}
kept : String -> Bytes
kept text =
    Encode.encode (Encode.string text)


textIn : Bytes -> String
textIn bytes =
    Decode.decode (Decode.string (Bytes.width bytes)) bytes |> Maybe.withDefault "no text"


said : Int -> List String
said seven =
    List.concat [ numbers seven, fractions, texts, parts, failures, large ]


all : List Encoder -> Bytes
all encoders =
    Encode.encode (Encode.sequence encoders)


{-| Each byte as a number.
-}
listed : Bytes -> Maybe (List Int)
listed bytes =
    Decode.decode (many (Bytes.width bytes) Decode.unsignedInt8) bytes


many : Int -> Decoder a -> Decoder (List a)
many count one =
    Decode.loop ( count, [] )
        (\( left, found ) ->
            if left <= 0 then
                Decode.succeed (Done (List.reverse found))

            else
                Decode.map (\item -> Loop ( left - 1, item :: found )) one
        )


there : Encoder -> Decoder a -> Maybe a
there encoder decoder =
    Decode.decode decoder (Encode.encode encoder)


numbers : Int -> List String
numbers seven =
    let
        samples =
            [ 0, 1, seven, 127, 128, 255, 256, 32768, 65535, 65537, 2147483648, 4294967295, 4294967296 ]
                |> List.concatMap (\number -> [ number, -number ])

        each write read =
            Debug.toString (List.map (\number -> there (write number) read) samples)

        both write read =
            [ each (write BE) (read BE), each (write LE) (read LE), each (write BE) (read LE) ]
    in
    [ each Encode.signedInt8 Decode.signedInt8
    , each Encode.unsignedInt8 Decode.unsignedInt8
    , Debug.toString (listed (all [ Encode.unsignedInt16 BE 258, Encode.unsignedInt16 LE 258 ]))
    , Debug.toString (listed (all [ Encode.signedInt32 BE -2, Encode.unsignedInt32 LE 16909060 ]))
    ]
        ++ both Encode.signedInt16 Decode.signedInt16
        ++ both Encode.unsignedInt16 Decode.unsignedInt16
        ++ both Encode.signedInt32 Decode.signedInt32
        ++ both Encode.unsignedInt32 Decode.unsignedInt32


fractions : List String
fractions =
    [ 0, -0.0, 0.1, -1.5, 1.0e300, 1.0e-300, 3.0e-42, 16777217, 1 / 0, -1 / 0, 0 / 0 ]
        |> List.concatMap
            (\number ->
                [ Debug.toString (there (Encode.float32 BE number) (Decode.float32 BE))
                , Debug.toString (there (Encode.float32 LE number) (Decode.float32 LE))
                , Debug.toString (there (Encode.float64 BE number) (Decode.float64 BE))
                , Debug.toString (there (Encode.float64 LE number) (Decode.float64 LE))
                , Debug.toString (listed (all [ Encode.float32 BE number, Encode.float64 BE -number ]))
                ]
            )


texts : List String
texts =
    let
        letters =
            "aé€😀\u{0000}z"

        halves =
            [ String.left 1 "😀", String.dropLeft 1 "😀", "a" ++ String.left 1 "😀" ++ "b" ]
    in
    [ Debug.toString ( Encode.getStringWidth letters, listed (kept letters) )
    , Debug.toString (List.range 0 13 |> List.map (\count -> there (Encode.string letters) (Decode.string count)))
    , Debug.toString (halves |> List.map (\half -> ( Encode.getStringWidth half, listed (kept half) )))

    -- What is no UTF-8 at all.
    , Debug.toString
        ([ [ 128 ], [ 191, 65, 66, 67 ], [ 255, 255, 255, 255 ], [ 192, 128 ], [ 237, 160, 128 ], [ 245, 1, 2, 3, 65 ] ]
            |> List.map
                (\bytes ->
                    Decode.decode (Decode.string (List.length bytes)) (all (List.map Encode.unsignedInt8 bytes))
                        |> Maybe.map (String.toList >> List.map Char.toCode)
                )
        )
    ]


parts : List String
parts =
    let
        hello =
            kept "hello"

        taken part =
            ( Decode.decode (Decode.string 2) part, Decode.decode (Decode.string 4) part, listed part )
    in
    [ Debug.toString hello
    , Debug.toString ( Just hello, [ all [] ], { inside = hello } )
    , Debug.toString (Decode.decode (Decode.bytes 3) hello |> Maybe.map taken)
    , Debug.toString [ hello == kept "hello", hello == kept "hellO", hello == kept "hell", all [] == all [] ]
    , Debug.toString ( Just [ hello ] == Just [ kept "hello" ], Just [ hello ] == Just [ kept "jello" ] )
    , Debug.toString (listed (all [ Encode.bytes hello, Encode.unsignedInt8 0, Encode.bytes hello ]))
    ]


failures : List String
failures =
    [ Debug.toString (there (Encode.unsignedInt8 1) (Decode.unsignedInt16 BE))
    , Debug.toString (there (Encode.unsignedInt8 1) (Decode.bytes -1))
    , Debug.toString (there (Encode.unsignedInt8 1) (Decode.string -1))
    , Debug.toString
        (there (Encode.string "ab")
            (Decode.map2 Tuple.pair Decode.unsignedInt8 (Decode.string 9223372036854775807))
        )
    , Debug.toString (there (Encode.unsignedInt8 1) (Decode.map negate Decode.fail))

    -- One decoder inside another: only the inner one ends.
    , Debug.toString
        (there (Encode.string "ab")
            (Decode.map2 (\first second -> ( first, there (Encode.unsignedInt8 second) (Decode.float64 BE), second ))
                Decode.unsignedInt8
                Decode.unsignedInt8
            )
        )
    ]


{-| Enough to leave work areas while decoding, and lists that all cores work on.
-}
large : List String
large =
    let
        rows =
            List.range 1 300 |> List.map (\row -> List.range row (row + 200))

        written row =
            all (List.map (Encode.unsignedInt16 LE) row)

        whole bytes =
            Decode.decode (many 201 (Decode.unsignedInt16 LE)) bytes

        short bytes =
            Decode.decode (many 202 (Decode.unsignedInt16 LE)) bytes
    in
    [ Debug.toString (List.filterMap (written >> whole) rows == rows)
    , Debug.toString (List.filterMap (written >> short) rows)
    , Debug.toString (there (Encode.sequence (List.map (written >> Encode.bytes) rows)) (Decode.bytes 120600))
    ]
