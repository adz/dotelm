module Modbus.Messages exposing (..)

{-| Made by `dotelm messages` from modbus.messages. Change that file, and not this one.
-}

import Message exposing (Order(..), Reader, Writer)


type alias Tcp body =
    { transaction : Int, unit : Int, body : body }


readTcp : Reader body -> Reader (Tcp body)
readTcp readBody =
    Message.unsigned "transaction" 2 BigEndian
        |> Message.andThen
            (\transaction ->
                Message.unsigned "protocol" 2 BigEndian
                    |> Message.exactly "protocol" 0
                    |> Message.andThen
                        (\_ ->
                            Message.unsigned "length" 2 BigEndian
                                |> Message.range "length" 2 254
                                |> Message.andThen
                                    (\length ->
                                        Message.unsigned "unit" 1 BigEndian
                                            |> Message.andThen
                                                (\unit ->
                                                    readBody
                                                        |> Message.sized "body" (length - 1)
                                                        |> Message.andThen
                                                            (\body ->
                                                                Message.succeed { transaction = transaction, unit = unit, body = body }
                                                            )
                                                )
                                    )
                        )
            )


writeTcp : (body -> Writer) -> Tcp body -> Writer
writeTcp writeBody value =
    writeBody value.body
        |> Message.writeAround 7
            (\inside ->
                Message.writeAll
                    [ Message.writeUnsigned "transaction" 2 BigEndian (always True) value.transaction
                    , Message.writeUnsigned "protocol" 2 BigEndian (always True) 0
                    , Message.writeUnsigned "length" 2 BigEndian (\it -> it >= 2 && it <= 254) (List.length inside + 1)
                    , Message.writeUnsigned "unit" 1 BigEndian (always True) value.unit
                    , Ok inside
                    ]
            )


type alias ReadCoils =
    { address : Int, count : Int }


readReadCoils : Reader ReadCoils
readReadCoils =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 1
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 2000
                                |> Message.andThen
                                    (\count ->
                                        Message.succeed { address = address, count = count }
                                    )
                        )
            )


writeReadCoils : ReadCoils -> Writer
writeReadCoils value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 1
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 2000) value.count
        ]


{-| Reads the reply to this message.
-}
readReplyToReadCoils : ReadCoils -> Reader ReadCoilsReply
readReplyToReadCoils asked =
    readReadCoilsReply asked.count


type ReadCoilsReply
    = ReadCoilsReplyBits Bits
    | ReadCoilsReplyRefused Refused


readReadCoilsReply : Int -> Reader ReadCoilsReply
readReadCoilsReply count =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    1 ->
                        Just (readBits count |> Message.map ReadCoilsReplyBits)

                    129 ->
                        Just (readRefused |> Message.map ReadCoilsReplyRefused)

                    _ ->
                        Nothing
            )


writeReadCoilsReply : Int -> ReadCoilsReply -> Writer
writeReadCoilsReply count value =
    case value of
        ReadCoilsReplyBits body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 1
                , writeBits count body
                ]

        ReadCoilsReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 129
                , writeRefused body
                ]


type alias ReadInputs =
    { address : Int, count : Int }


readReadInputs : Reader ReadInputs
readReadInputs =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 2
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 2000
                                |> Message.andThen
                                    (\count ->
                                        Message.succeed { address = address, count = count }
                                    )
                        )
            )


writeReadInputs : ReadInputs -> Writer
writeReadInputs value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 2
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 2000) value.count
        ]


{-| Reads the reply to this message.
-}
readReplyToReadInputs : ReadInputs -> Reader ReadInputsReply
readReplyToReadInputs asked =
    readReadInputsReply asked.count


type ReadInputsReply
    = ReadInputsReplyBits Bits
    | ReadInputsReplyRefused Refused


readReadInputsReply : Int -> Reader ReadInputsReply
readReadInputsReply count =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    2 ->
                        Just (readBits count |> Message.map ReadInputsReplyBits)

                    130 ->
                        Just (readRefused |> Message.map ReadInputsReplyRefused)

                    _ ->
                        Nothing
            )


writeReadInputsReply : Int -> ReadInputsReply -> Writer
writeReadInputsReply count value =
    case value of
        ReadInputsReplyBits body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 2
                , writeBits count body
                ]

        ReadInputsReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 130
                , writeRefused body
                ]


type alias ReadRegisters =
    { address : Int, count : Int }


readReadRegisters : Reader ReadRegisters
readReadRegisters =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 3
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 125
                                |> Message.andThen
                                    (\count ->
                                        Message.succeed { address = address, count = count }
                                    )
                        )
            )


writeReadRegisters : ReadRegisters -> Writer
writeReadRegisters value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 3
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 125) value.count
        ]


{-| Reads the reply to this message.
-}
readReplyToReadRegisters : ReadRegisters -> Reader ReadRegistersReply
readReplyToReadRegisters asked =
    readReadRegistersReply asked.count


type ReadRegistersReply
    = ReadRegistersReplyRegisters Registers
    | ReadRegistersReplyRefused Refused


readReadRegistersReply : Int -> Reader ReadRegistersReply
readReadRegistersReply count =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    3 ->
                        Just (readRegisters count |> Message.map ReadRegistersReplyRegisters)

                    131 ->
                        Just (readRefused |> Message.map ReadRegistersReplyRefused)

                    _ ->
                        Nothing
            )


writeReadRegistersReply : Int -> ReadRegistersReply -> Writer
writeReadRegistersReply count value =
    case value of
        ReadRegistersReplyRegisters body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 3
                , writeRegisters count body
                ]

        ReadRegistersReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 131
                , writeRefused body
                ]


type alias ReadInputRegisters =
    { address : Int, count : Int }


readReadInputRegisters : Reader ReadInputRegisters
readReadInputRegisters =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 4
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 125
                                |> Message.andThen
                                    (\count ->
                                        Message.succeed { address = address, count = count }
                                    )
                        )
            )


writeReadInputRegisters : ReadInputRegisters -> Writer
writeReadInputRegisters value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 4
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 125) value.count
        ]


{-| Reads the reply to this message.
-}
readReplyToReadInputRegisters : ReadInputRegisters -> Reader ReadInputRegistersReply
readReplyToReadInputRegisters asked =
    readReadInputRegistersReply asked.count


type ReadInputRegistersReply
    = ReadInputRegistersReplyRegisters Registers
    | ReadInputRegistersReplyRefused Refused


readReadInputRegistersReply : Int -> Reader ReadInputRegistersReply
readReadInputRegistersReply count =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    4 ->
                        Just (readRegisters count |> Message.map ReadInputRegistersReplyRegisters)

                    132 ->
                        Just (readRefused |> Message.map ReadInputRegistersReplyRefused)

                    _ ->
                        Nothing
            )


writeReadInputRegistersReply : Int -> ReadInputRegistersReply -> Writer
writeReadInputRegistersReply count value =
    case value of
        ReadInputRegistersReplyRegisters body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 4
                , writeRegisters count body
                ]

        ReadInputRegistersReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 132
                , writeRefused body
                ]


type alias WriteCoils =
    { address : Int, count : Int, packed : List Int }


readWriteCoils : Reader WriteCoils
readWriteCoils =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 15
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 1968
                                |> Message.andThen
                                    (\count ->
                                        Message.unsigned "bytes" 1 BigEndian
                                            |> Message.exactly "bytes" ((count + 7) // 8)
                                            |> Message.andThen
                                                (\bytes ->
                                                    Message.unsigned "packed" 1 BigEndian
                                                        |> Message.repeat "packed" bytes
                                                        |> Message.andThen
                                                            (\packed ->
                                                                Message.succeed { address = address, count = count, packed = packed }
                                                            )
                                                )
                                    )
                        )
            )


writeWriteCoils : WriteCoils -> Writer
writeWriteCoils value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 15
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 1968) value.count
        , Message.writeUnsigned "bytes" 1 BigEndian (always True) ((value.count + 7) // 8)
        , value.packed |> List.map (\item -> Message.writeUnsigned "packed" 1 BigEndian (always True) item) |> Message.writeAll
        , Message.write "packed" (List.length value.packed == ((value.count + 7) // 8)) (List.length value.packed) []
        ]


{-| Reads the reply to this message.
-}
readReplyToWriteCoils : WriteCoils -> Reader WriteCoilsReply
readReplyToWriteCoils asked =
    readWriteCoilsReply asked.address asked.count


type WriteCoilsReply
    = WriteCoilsReplyWritten Written
    | WriteCoilsReplyRefused Refused


readWriteCoilsReply : Int -> Int -> Reader WriteCoilsReply
readWriteCoilsReply sentAddress sentCount =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    15 ->
                        Just (readWritten sentAddress sentCount |> Message.map WriteCoilsReplyWritten)

                    143 ->
                        Just (readRefused |> Message.map WriteCoilsReplyRefused)

                    _ ->
                        Nothing
            )


writeWriteCoilsReply : Int -> Int -> WriteCoilsReply -> Writer
writeWriteCoilsReply sentAddress sentCount value =
    case value of
        WriteCoilsReplyWritten body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 15
                , writeWritten sentAddress sentCount body
                ]

        WriteCoilsReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 143
                , writeRefused body
                ]


type alias WriteRegisters =
    { address : Int, values : List Int }


readWriteRegisters : Reader WriteRegisters
readWriteRegisters =
    Message.unsigned "function" 1 BigEndian
        |> Message.exactly "function" 16
        |> Message.andThen
            (\_ ->
                Message.unsigned "address" 2 BigEndian
                    |> Message.andThen
                        (\address ->
                            Message.unsigned "count" 2 BigEndian
                                |> Message.range "count" 1 123
                                |> Message.andThen
                                    (\count ->
                                        Message.unsigned "bytes" 1 BigEndian
                                            |> Message.exactly "bytes" (count * 2)
                                            |> Message.andThen
                                                (\_ ->
                                                    Message.unsigned "values" 2 BigEndian
                                                        |> Message.repeat "values" count
                                                        |> Message.andThen
                                                            (\values ->
                                                                Message.succeed { address = address, values = values }
                                                            )
                                                )
                                    )
                        )
            )


writeWriteRegisters : WriteRegisters -> Writer
writeWriteRegisters value =
    Message.writeAll
        [ Message.writeUnsigned "function" 1 BigEndian (always True) 16
        , Message.writeUnsigned "address" 2 BigEndian (always True) value.address
        , Message.writeUnsigned "count" 2 BigEndian (\it -> it >= 1 && it <= 123) (List.length value.values)
        , Message.writeUnsigned "bytes" 1 BigEndian (always True) (List.length value.values * 2)
        , value.values |> List.map (\item -> Message.writeUnsigned "values" 2 BigEndian (always True) item) |> Message.writeAll
        ]


{-| Reads the reply to this message.
-}
readReplyToWriteRegisters : WriteRegisters -> Reader WriteRegistersReply
readReplyToWriteRegisters asked =
    readWriteRegistersReply asked.address (List.length asked.values)


type WriteRegistersReply
    = WriteRegistersReplyWritten Written
    | WriteRegistersReplyRefused Refused


readWriteRegistersReply : Int -> Int -> Reader WriteRegistersReply
readWriteRegistersReply sentAddress sentCount =
    Message.unsigned "function" 1 BigEndian
        |> Message.choose "function"
            (\function ->
                case function of
                    16 ->
                        Just (readWritten sentAddress sentCount |> Message.map WriteRegistersReplyWritten)

                    144 ->
                        Just (readRefused |> Message.map WriteRegistersReplyRefused)

                    _ ->
                        Nothing
            )


writeWriteRegistersReply : Int -> Int -> WriteRegistersReply -> Writer
writeWriteRegistersReply sentAddress sentCount value =
    case value of
        WriteRegistersReplyWritten body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 16
                , writeWritten sentAddress sentCount body
                ]

        WriteRegistersReplyRefused body ->
            Message.writeAll
                [ Message.writeUnsigned "function" 1 BigEndian (always True) 144
                , writeRefused body
                ]


type alias Bits =
    { packed : List Int }


readBits : Int -> Reader Bits
readBits count =
    Message.unsigned "bytes" 1 BigEndian
        |> Message.exactly "bytes" ((count + 7) // 8)
        |> Message.andThen
            (\bytes ->
                Message.unsigned "packed" 1 BigEndian
                    |> Message.repeat "packed" bytes
                    |> Message.andThen
                        (\packed ->
                            Message.succeed { packed = packed }
                        )
            )


writeBits : Int -> Bits -> Writer
writeBits count value =
    Message.writeAll
        [ Message.writeUnsigned "bytes" 1 BigEndian (always True) ((count + 7) // 8)
        , value.packed |> List.map (\item -> Message.writeUnsigned "packed" 1 BigEndian (always True) item) |> Message.writeAll
        , Message.write "packed" (List.length value.packed == ((count + 7) // 8)) (List.length value.packed) []
        ]


type alias Registers =
    { values : List Int }


readRegisters : Int -> Reader Registers
readRegisters count =
    Message.unsigned "bytes" 1 BigEndian
        |> Message.exactly "bytes" (count * 2)
        |> Message.andThen
            (\_ ->
                Message.unsigned "values" 2 BigEndian
                    |> Message.repeat "values" count
                    |> Message.andThen
                        (\values ->
                            Message.succeed { values = values }
                        )
            )


writeRegisters : Int -> Registers -> Writer
writeRegisters count value =
    Message.writeAll
        [ Message.writeUnsigned "bytes" 1 BigEndian (always True) (count * 2)
        , value.values |> List.map (\item -> Message.writeUnsigned "values" 2 BigEndian (always True) item) |> Message.writeAll
        ]


type alias Written =
    {}


readWritten : Int -> Int -> Reader Written
readWritten sentAddress sentCount =
    Message.unsigned "address" 2 BigEndian
        |> Message.exactly "address" sentAddress
        |> Message.andThen
            (\_ ->
                Message.unsigned "count" 2 BigEndian
                    |> Message.exactly "count" sentCount
                    |> Message.andThen
                        (\_ ->
                            Message.succeed {}
                        )
            )


writeWritten : Int -> Int -> Written -> Writer
writeWritten sentAddress sentCount value =
    Message.writeAll
        [ Message.writeUnsigned "address" 2 BigEndian (always True) sentAddress
        , Message.writeUnsigned "count" 2 BigEndian (always True) sentCount
        ]


type alias Refused =
    { reason : Reason }


readRefused : Reader Refused
readRefused =
    Message.unsigned "reason" 1 BigEndian
        |> Message.map reasonFromInt
        |> Message.andThen
            (\reason ->
                Message.succeed { reason = reason }
            )


writeRefused : Refused -> Writer
writeRefused value =
    Message.writeAll
        [ Message.writeUnsigned "reason" 1 BigEndian (\it -> reasonFromInt it == value.reason) (reasonToInt value.reason)
        ]


type Reason
    = NoSuchFunction
    | NoSuchAddress
    | NoSuchValue
    | Failed
    | Busy
    | NoWay
    | NoAnswer
    | OtherReason Int


reasonFromInt : Int -> Reason
reasonFromInt number =
    case number of
        1 ->
            NoSuchFunction

        2 ->
            NoSuchAddress

        3 ->
            NoSuchValue

        4 ->
            Failed

        6 ->
            Busy

        10 ->
            NoWay

        11 ->
            NoAnswer

        _ ->
            OtherReason number


reasonToInt : Reason -> Int
reasonToInt value =
    case value of
        NoSuchFunction ->
            1

        NoSuchAddress ->
            2

        NoSuchValue ->
            3

        Failed ->
            4

        Busy ->
            6

        NoWay ->
            10

        NoAnswer ->
            11

        OtherReason number ->
            number
