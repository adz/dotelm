/// `dotelm messages`: an Elm module that reads and writes the messages of a grammar.
module DotElm.Tests.MessageTests

open System
open System.IO
open System.Reflection
open DotElm
open DotElm.Cli
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

let private modbus = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/messages/modbus.messages"))

let private moduleOf text =
    match Messages.made "modbus.messages" text |> Host.run with
    | Ok made -> made.Text
    | Error problem -> failwith problem

/// The line of the mistake in a grammar, and what is said about it.
let private problemOf text =
    match Messages.made "a.messages" text |> Host.run with
    | Ok _ -> failwith "This grammar has a mistake."
    | Error problem ->
        let line = problem.Substring(0, problem.IndexOf ':')
        int line, problem.Substring(line.Length + 2)

let private user =
    """module Use exposing (answer, framed, framedRequest, part, request, serial, serialRequest)

import Message
import Modbus exposing (..)


asked : ReadHoldingRegisters
asked =
    { address = 107, count = 3 }


{-| What is read from the bytes, and those bytes again.
-}
answer : List Int -> String
answer bytes =
    case Message.whole (readReplyToReadHoldingRegisters asked) bytes of
        Ok reply ->
            Debug.toString reply
                ++ (if writeReply asked.count reply == Ok bytes then
                        ""

                    else
                        " is written as " ++ Debug.toString (writeReply asked.count reply)
                   )

        Err problem ->
            Message.explain problem


framed : List Int -> String
framed bytes =
    Message.arriving (readTcp (readReplyToReadHoldingRegisters asked)) bytes |> Debug.toString


framedRequest : Int -> String
framedRequest count =
    { transaction = 1, unit = 17, body = { asked | count = count } }
        |> writeTcp writeReadHoldingRegisters
        |> Debug.toString


serial : List Int -> String
serial bytes =
    Message.arriving (readSerial (readReplyToReadHoldingRegisters asked)) bytes |> Debug.toString


serialRequest : Int -> String
serialRequest count =
    { unit = 17, body = { asked | count = count } } |> writeSerial writeReadHoldingRegisters |> Debug.toString


part : List Int -> String
part bytes =
    Message.arriving (readReplyToReadHoldingRegisters asked) bytes |> Debug.toString


request : Int -> String
request count =
    Debug.toString
        ( writeReadHoldingRegisters { asked | count = count }
        , writeReadHoldingRegisters { asked | count = count } |> Result.andThen (Message.whole readReadHoldingRegisters)
        , writeRefused { reason = Other count } |> Result.mapError .found
        )
"""

let private program =
    lazy
        (let sources = [ source "Modbus" (moduleOf modbus); source "Use" user ]
         Generated.Running(Generated.image sources))

let private call (name: string) (given: obj) =
    (program.Value.Assembly
        .GetType("Use")
        .GetMethod(name)
        .Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| given |], null))
    :?> string

let private bytes (text: string) =
    text.Split(' ', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun item -> Convert.ToInt64(item, 16))
    |> fun numbers -> DotElm.ElmList<int64>.Of numbers

/// The first is the answer in the Modbus specification, section 6.3.
[<Theory>]
[<InlineData("03 06 02 2B 00 00 00 64", "ReplyRegisters { values = [555,0,100] }")>]
[<InlineData("83 02", "ReplyRefused { reason = IllegalAddress }")>]
[<InlineData("83 0B", "ReplyRefused { reason = Other 11 }")>]
[<InlineData("03 04 02 2B 00 00", "At byte 1, in `bytes`: 4 can't be there.")>]
[<InlineData("04 06", "At byte 0, in `function`: 4 can't be there.")>]
[<InlineData("03 06 02", "At byte 3, in `values`: the end can't be there.")>]
[<InlineData("83 02 00", "At byte 2, in `end`: 1 bytes too many can't be there.")>]
let ``a reply is read as the grammar says, and written the same`` (given: string, expected: string) =
    Assert.Equal(expected, call "answer" (bytes given))

[<Theory>]
[<InlineData("", "Nothing")>]
[<InlineData("03 06 02 2B 00", "Nothing")>]
[<InlineData("83 02", "Just (Ok (ReplyRefused { reason = IllegalAddress }))")>]
[<InlineData("04", "Just (Err \"At byte 0, in `function`: 4 can't be there.\")")>]
let ``a reply that is still arriving is waited for`` (given: string, expected: string) =
    Assert.Equal(expected, call "part" (bytes given))

[<Theory>]
[<InlineData(6L, "(Ok [3,0,107,0,6],Ok { address = 107, count = 6 },Err \"6\")")>]
[<InlineData(125L, "(Ok [3,0,107,0,125],Ok { address = 107, count = 125 },Ok [125])")>]
let ``a request reads back as it was written`` (count: int64, expected: string) =
    Assert.Equal(expected, call "request" count)

/// The length says when a message is over, also for one that says something else inside.
[<Theory>]
[<InlineData("00 01 00 00 00 09 11 03 06 02 2B 00 00 00", "Nothing")>]
[<InlineData("00 01 00 00 00 03 11 83 02",
             "Just (Ok { body = ReplyRefused { reason = IllegalAddress }, transaction = 1, unit = 17 })")>]
[<InlineData("00 01 00 00 00 04 11 83 02 00", "Just (Err \"At byte 9, in `body`: 1 bytes too many can't be there.\")")>]
[<InlineData("00 01 00 00 00 03 11 03 06", "Just (Err \"At byte 9, in `values`: the end can't be there.\")")>]
[<InlineData("00 01 00 00 00 01", "Just (Err \"At byte 4, in `length`: 1 can't be there.\")")>]
[<InlineData("00 01 00 01", "Just (Err \"At byte 2, in `protocol`: 1 can't be there.\")")>]
let ``a frame is read around a message`` (given: string, expected: string) =
    Assert.Equal(expected, call "framed" (bytes given))

[<Theory>]
[<InlineData(3L, "Ok [0,1,0,0,0,6,17,3,0,107,0,3]")>]
[<InlineData(126L, "Err { at = 10, field = \"count\", found = \"126\" }")>]
let ``a frame works out the length of what is in it`` (count: int64, expected: string) =
    Assert.Equal(expected, call "framedRequest" count)

/// The checksums are those that examples/protocol has, which was written by hand.
[<Theory>]
[<InlineData("11 83 02 C1 34", "Just (Ok { body = ReplyRefused { reason = IllegalAddress }, unit = 17 })")>]
[<InlineData("11 83 03 C1 34", "Just (Err \"At byte 3, in `crc`: another checksum can't be there.\")")>]
[<InlineData("11 83 02 C1", "Nothing")>]
[<InlineData("11 83 02 C1 34 00", "Just (Err \"At byte 5, in `end`: 1 bytes too many can't be there.\")")>]
let ``a checksum is over the bytes of the fields it names`` (given: string, expected: string) =
    Assert.Equal(expected, call "serial" (bytes given))

[<Theory>]
[<InlineData(3L, "Ok [17,3,0,107,0,3,118,135]")>]
[<InlineData(126L, "Err { at = 4, field = \"count\", found = \"126\" }")>]
let ``a checksum is worked out when writing`` (count: int64, expected: string) =
    Assert.Equal(expected, call "serialRequest" count)

[<Theory>]
[<InlineData(0L)>]
[<InlineData(126L)>]
let ``what would not read back is not written`` (count: int64) =
    Assert.Contains($"at = 3, field = \"count\", found = \"{count}\"", call "request" count)

/// The line of the mistake, and a part of what is said about it.
[<Theory>]
[<InlineData("grammar A\nmessage B\n    c : u16", 3, "bigEndian")>]
[<InlineData("grammar A\nmessage B\n    c : u8 repeat(d)\n    d : u8", 3, "`d` is not known here yet")>]
[<InlineData("grammar A\nmessage B\n    c : C", 3, "there is no message `C`")>]
[<InlineData("grammar A\nmessage B\n    b : B", 3, "has no end")>]
[<InlineData("grammar A\nmessage B\n    c : u8\n    c : u8", 4, "two fields called `c`")>]
[<InlineData("grammar A\nmessage B\n    c : u8 untilEnd max(5)\n    d : u8", 4, "nothing can follow")>]
[<InlineData("grammar A\nmessage B\n    c : u8 untilEnd", 3, "max")>]
[<InlineData("grammar A\nmessage B\n    c : u8\n    switch(c)\n        1 D\n        1 D\nmessage D\n    e : u8",
             6,
             "`1`")>]
[<InlineData("grammar A\nmessage B\n    c : u8 range(5..3)", 3, "5 is more than 3")>]
[<InlineData("grammar A\nmessage B\n    c ; u8", 3, "expected `:`, and found `;`")>]
[<InlineData("message B", 1, "`grammar`")>]
[<InlineData("grammar A\nmessage B\n    a : u8\n    c : u8\n    switch(c)\n        1 D\nmessage D\n    e : u8",
             2,
             "only the number")>]
[<InlineData("grammar A\nmessage M\n    a : u8\n    b : u8\n    c : u8 = Sum.of8(a)", 5, "right before it")>]
[<InlineData("grammar A\nmessage M\n    a : u8\n    c : s8 = Sum.of8(a)", 4, "without a sign")>]
[<InlineData("grammar A\nframe F(In)\n    a : u8", 2, "one field")>]
[<InlineData("grammar A\nframe F(In)\n    a : u8\n    b : In size(a * 2)", 4, "a number more or less")>]
[<InlineData("grammar A\nframe F(In)\n    a : u8\n    b : In size(c)", 4, "`c` is not known")>]
[<InlineData("grammar A\nframe F(In)\n    a : u8\n    b : In size(a)\nmessage M\n    f : F", 6, "is a frame")>]
[<InlineData("grammar A\nmessage B\n    c : u8\n    d : u8\n    switch(c)\n        1 D\nmessage D\n    e : u8",
             6,
             "line before")>]
[<InlineData("grammar A\nmessage B\n    c : u8 = 256", 3, "256 does not fit")>]
[<InlineData("grammar A\nmessage B\n    c : u8 range(0..300)", 3, "300 does not fit")>]
[<InlineData("grammar A\nmessage B\n    c : u8\n    switch(c)\n        300 D\nmessage D\n    e : u8",
             5,
             "300 does not fit")>]
[<InlineData("grammar A\nmessage B\n    c : C range(1..2)\nvalues C : u8\n    1 One\n    else Other", 3, "limit")>]
[<InlineData("grammar A\nmessage B\n    c : C\n    d : u8 repeat(c)\nvalues C : u8\n    1 A1\n    else C1", 4, "`c`")>]
[<InlineData("grammar A\nmessage B\n    c : D\n    e : u8\nmessage D\n    f : u8 untilEnd max(5)",
             4,
             "nothing can follow")>]
[<InlineData("grammar A\nmessage B\n    c : D repeat(2)\nmessage D\n    f : u8 untilEnd max(5)", 3, "goes on to")>]
let ``a grammar with a mistake says where it is`` (text: string, line: int, words: string) =
    let found, problem = problemOf text
    Assert.Contains(words, problem)
    Assert.Equal(line, found)

/// These would make a module that Elm refuses, with an error in a file that nobody wrote.
[<Theory>]
[<InlineData("grammar A\nmessage B\n    type : u8", 3, "`type`")>]
[<InlineData("grammar A\nmessage B input(value : u8)\n    c : u8 = value", 2, "`value`")>]
[<InlineData("grammar A\nmessage Int\n    c : u8", 2, "`Int`")>]
let ``a name that Elm needs for itself is refused`` (text: string, line: int, name: string) =
    let found, problem = problemOf text
    Assert.Contains(name, problem)
    Assert.Equal(line, found)

let private others =
    """grammar Others littleEndian

message Item
    kind : u8
    switch(kind)
        1    Pair
        2    Pair
        3    Single
        4    Wide
        else Rest

message Own
    code : u8
    switch(code)
        1 Twice(code + 1)
        5 Twice(code)

message Twice input(count : u8)
    items : u8 repeat(count)

message Told reply(Heard(count))
    count : u8
    bytes : u8 = count * 2
    pairs : u16 repeat(count)
    twice : u8 repeat(bytes)

message Heard input(sent : u8)
    count : u8 = sent

message Pair
    left  : s16
    right : s16 range(-5..5)

message Wide
    big   : u32
    small : s32

message Single
    size  : u8
    items : u8 repeat(size - 2)

message Rest
    bytes : u8 untilEnd max(3)
"""

let private usesOthers =
    """module UseOthers exposing (item, own, told, wrong)

import Message
import Others exposing (..)


item : List Int -> String
item bytes =
    case Message.whole readItem bytes of
        Ok found ->
            Debug.toString found
                ++ (if writeItem found == Ok bytes then
                        ""

                    else
                        " is written as " ++ Debug.toString (writeItem found)
                   )

        Err problem ->
            Message.explain problem


{-| The count is worked out from the pairs, and the reply has to repeat it.
-}
told : Int -> String
told item_ =
    let
        asked =
            { pairs = [ item_, item_ ], twice = [ 1, 2, 3, 4 ] }
    in
    Debug.toString
        ( writeTold asked
        , writeTold { asked | twice = [ 1 ] } |> Result.mapError .field
        , List.map (Message.whole (readReplyToTold asked) >> Result.mapError .field) [ [ 2 ], [ 3 ] ]
        )


own : Int -> String
own code =
    Debug.toString ( writeOwn (OwnTwice code { items = [ 7, 8 ] }), Message.whole readOwn [ code, 7, 8 ] )


{-| How many of these values are refused, as they should be: each would read back as another.
-}
wrong : Int -> Int
wrong left =
    [ ItemPair 3 { left = left, right = 0 }
    , ItemPair 1 { left = 40000, right = 0 }
    , ItemPair 1 { left = left, right = 6 }
    , ItemRest 2 { bytes = [] }
    , ItemRest 256 { bytes = [] }
    , ItemRest 9 { bytes = [ 1, 2, 3, 4 ] }
    , ItemSingle { size = 2, items = [ 1 ] }
    , ItemSingle { size = 1, items = [] }
    ]
        |> List.filter
            (\value ->
                case writeItem value of
                    Ok _ ->
                        False

                    Err _ ->
                        True
            )
        |> List.length
"""

let private otherProgram =
    lazy
        (let sources = [ source "Others" (moduleOf others); source "UseOthers" usesOthers ]
         Generated.Running(Generated.image sources))

let private callOther (name: string) (given: obj) =
    otherProgram.Value.Assembly
        .GetType("UseOthers")
        .GetMethod(name)
        .Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| given |], null)

[<Theory>]
[<InlineData("01 FE FF 05 00", "ItemPair 1 { left = -2, right = 5 }")>]
[<InlineData("02 00 01 FB FF", "ItemPair 2 { left = 256, right = -5 }")>]
[<InlineData("01 00 00 06 00", "At byte 3, in `right`: 6 can't be there.")>]
[<InlineData("03 04 07 08", "ItemSingle { items = [7,8], size = 4 }")>]
[<InlineData("03 01", "At byte 2, in `items`: -1 of them can't be there.")>]
[<InlineData("04 02 01 00 80 FE FF FF FF", "ItemWide { big = 2147483906, small = -2 }")>]
[<InlineData("04 02 01 00", "At byte 4, in `big`: the end can't be there.")>]
[<InlineData("09 05 06", "ItemRest 9 { bytes = [5,6] }")>]
[<InlineData("09 05 06 07 08", "At byte 4, in `bytes`: more than fits can't be there.")>]
let ``branches may share a message, or take what no other does`` (given: string, expected: string) =
    Assert.Equal(expected, callOther "item" (bytes given) :?> string)

[<Fact>]
let ``no value is written that would read back as another`` () = Assert.Equal(8L, callOther "wrong" 5L :?> int64)

[<Theory>]
[<InlineData(1L, "(Ok [1,7,8],Ok (OwnTwice 1 { items = [7,8] }))")>]
let ``a branch may pass on the number that chose it`` (code: int64, expected: string) =
    Assert.Equal(expected, callOther "own" code :?> string)

[<Theory>]
[<InlineData(7L, "(Ok [2,4,7,0,7,0,1,2,3,4],Err \"twice\",[Ok {},Err \"count\"])")>]
let ``a count is worked out from a list, and used in a reply`` (item: int64, expected: string) =
    Assert.Equal(expected, callOther "told" item :?> string)

let private pump = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/messages/pump.messages"))

let private usesPump =
    """module UsePump exposing (between, reply, request, wrong)

import Message
import Pump exposing (..)


{-| What is read, and whether it is written the same.
-}
told : (value -> Message.Writer) -> List Int -> Maybe (Result String value) -> String
told write bytes found =
    case found of
        Just (Ok value) ->
            Debug.toString value
                ++ (if write value == Ok bytes then
                        ""

                    else
                        " is written as " ++ Debug.toString (write value)
                   )

        Just (Err problem) ->
            problem

        Nothing ->
            "more has to come"


reply : List Int -> String
reply bytes =
    Message.arriving (readLine readReply) bytes |> told (writeLine writeReply) bytes


request : List Int -> String
request bytes =
    Message.arriving (readLine readRequest) bytes |> told (writeLine writeRequest) bytes


between : String -> List Int -> String
between frame bytes =
    case frame of
        "changed" ->
            Message.arriving (readChanged readBytes) bytes |> told (writeChanged writeBytes) bytes

        "kept" ->
            Message.arriving (readKept readBytes) bytes |> told (writeKept writeBytes) bytes

        _ ->
            Message.arriving (readPlain readBytes) bytes |> told (writePlain writeBytes) bytes


authorise : Maybe Int -> Int -> Message.Writer
authorise nozzle amount =
    writeRequest (RequestExtended (ExtendedAuthorise { nozzle = nozzle, by = Volume, amount = amount, price = 1 }))


{-| None of these can be written: they do not fit, or would read back as something else.
-}
wrong : Int -> String
wrong zero =
    [ writeRequest (RequestClose { transaction = 100 + zero })
    , writeRequest (RequestClose { transaction = zero - 1 })
    , authorise (Just 100) 1
    , authorise Nothing 500001
    , writePlain writeBytes { body = { first = 13, second = 10 + zero } }
    ]
        |> List.map (Result.mapError Message.explain)
        |> Debug.toString
"""

let private pumpProgram =
    lazy
        (let sources = [ source "Pump" (moduleOf pump); source "UsePump" usesPump ]
         Generated.Running(Generated.image sources))

let private callPump (name: string) (given: obj array) =
    pumpProgram.Value.Assembly
        .GetType("UsePump")
        .GetMethod(name)
        .Invoke(null, BindingFlags.DoNotWrapExceptions, null, given, null)
    :?> string

/// Another program worked out the bytes, from how such a pump controller is spoken to. In three of them, 10 is in the
/// checksum, in front of 03, which is not the end.
[<Theory>]
[<InlineData("10 02 31 53 31 33 41 E9 8F 10 03",
             "{ address = 49, body = ReplyStatus 83 { last = 65, nozzle = 49, state = NozzleUp } }")>]
[<InlineData("10 02 31 41 30 37 31 30 30 30 30 31 32 33 34 64 CE 10 03",
             "{ address = 49, body = ReplyAmount { nozzle = 49, transaction = 7, volume = 1234 } }")>]
[<InlineData("10 02 33 53 31 33 AF 10 10 03 10 03",
             "{ address = 51, body = ReplyStatus 83 { last = 175, nozzle = 49, state = NozzleUp } }")>]
[<InlineData("10 02 33 53 31 33 AF 10 10 03", "more has to come")>]
[<InlineData("10 02 33 53 31 33 AF 10", "more has to come")>]
[<InlineData("10", "more has to come")>]
[<InlineData("11", "At byte 0, in `start`: 17 can't be there.")>]
[<InlineData("10 02 31 53 31 33 42 E9 8F 10 03", "At byte 7, in `crc`: another checksum can't be there.")>]
[<InlineData("10 02 31 53 10 04", "At byte 5, in `escape`: 4 can't be there.")>]
[<InlineData("10 02 31 53 31 33 10 03", "At byte 6, in `last`: the end can't be there.")>]
[<InlineData("10 02 31 41 30 41 31 30 30 30 30 31 32 33 34 64 CE 10 03",
             "At byte 5, in `transaction`: `A` can't be there.")>]
let ``a frame ends at its mark, and what is escaped inside is no mark`` (given: string, expected: string) =
    Assert.Equal(expected, callPump "reply" [| bytes given |])

[<Theory>]
[<InlineData("10 02 31 43 30 37 AA FE 10 03", "{ address = 49, body = RequestClose { transaction = 7 } }")>]
[<InlineData("10 02 31 45 53 23 62 10 03", "{ address = 49, body = RequestExtended (ExtendedAskStatus {}) }")>]
[<InlineData("10 02 31 45 41 31 3B 4C 3B 36 30 30 30 3B 31 30 30 30 3B 32 E8 10 03",
             "{ address = 49, body = RequestExtended (ExtendedAuthorise "
             + "{ amount = 6000, by = Volume, nozzle = Just 1, price = 1000 }) }")>]
[<InlineData("10 02 31 45 41 3B 4C 3B 36 30 30 30 3B 31 30 30 30 3B 25 E3 10 03",
             "{ address = 49, body = RequestExtended (ExtendedAuthorise "
             + "{ amount = 6000, by = Volume, nozzle = Nothing, price = 1000 }) }")>]
let ``numbers can be written as digits, with a mark behind them`` (given: string, expected: string) =
    Assert.Equal(expected, callPump "request" [| bytes given |])

[<Theory>]
[<InlineData("changed", "7E 7D 5E 7D 5D 7E", "{ body = { first = 126, second = 125 } }")>]
[<InlineData("changed", "7E 01 7D 5D 7E", "{ body = { first = 1, second = 125 } }")>]
[<InlineData("changed", "7E 01 7D 7E", "At byte 3, in `escape`: `~` can't be there.")>]
[<InlineData("changed", "7E 01 7D", "more has to come")>]
[<InlineData("changed", "7E 7D 5E 01 02 7E", "At byte 4, in `end`: 1 bytes too many can't be there.")>]
[<InlineData("kept", "1B 7E 1B 1B 7E", "{ body = { first = 126, second = 27 } }")>]
[<InlineData("plain", "3C 41 0D 0D 0A", "{ body = { first = 65, second = 13 } }")>]
[<InlineData("plain",
             "3C 01 02 03 04 05 06 07 08 09 0A 0B 0C 0D 0E 0F 10 11 12 13 14 15",
             "At byte 21, in `end`: more than fits can't be there.")>]
let ``a byte can be escaped in the ways that devices do`` (frame: string, given: string, expected: string) =
    Assert.Equal(expected, callPump "between" [| frame; bytes given |])

[<Fact>]
let ``digits and marks that would not read back are not written`` () =
    let expected =
        [
            "At byte 1, in `transaction`: 100 can't be there."
            "At byte 1, in `transaction`: -1 can't be there."
            "At byte 2, in `nozzle`: 100 can't be there."
            "At byte 5, in `amount`: 500001 can't be there."
            "At byte 1, in `end`: the end mark inside can't be there."
        ]
        |> List.map (fun problem -> $"Err \"{problem}\"")
        |> String.concat ","
    Assert.Equal($"[{expected}]", callPump "wrong" [| 0L |])

[<Theory>]
[<InlineData("frame F(In) starts(2)", "ends(")>]
[<InlineData("frame F(In) ends(3)", "max(")>]
[<InlineData("frame F(In) ends(3) max(9) with(4)", "need `escape`")>]
[<InlineData("frame F(In) ends(3) max(9) escape(3) xor(4)", "needs `with`")>]
[<InlineData("frame F(In) ends(3) max(9) escape(3) with(4)", "has to be escaped itself")>]
[<InlineData("frame F(In) ends(3) max(9) escape(4)", "the end can't be told")>]
[<InlineData("frame F(In) ends(3) max(9) escape(3)", "the end can't be told")>]
[<InlineData("frame F(In) ends(3, 3) max(9) escape(3)", "the end can't be told")>]
[<InlineData("frame F(In) ends(300) max(9)", "300 is no byte")>]
[<InlineData("frame F(In) ends(\"\\q\") max(9)", "means nothing")>]
[<InlineData("frame F(In) stops(3)", "expected `starts`")>]
let ``marks that a reader could not follow are refused`` (heading: string, words: string) =
    let line, problem = problemOf $"grammar A\n{heading}\n    a : In"
    Assert.Contains(words, problem)
    Assert.Equal(2, line)

[<Theory>]
[<InlineData("digits(0)", "from 1 to 18")>]
[<InlineData("digits(2) range(0..100)", "100 does not fit")>]
[<InlineData("digits max(2)", "say what does")>]
[<InlineData("digits max(2) then(\"1\")", "say what does")>]
[<InlineData("digits(2) optional", "can be optional")>]
[<InlineData("digits max(2) then()", "a number")>]
[<InlineData("digits max(2) then(\"\")", "at least one byte")>]
[<InlineData("digits max(2) then(\"é\")", "more than one byte")>]
[<InlineData("digits max(2) then(\";", "no closing quote")>]
[<InlineData("u8 = \"ab\"", "a number")>]
[<InlineData("u8 repeat(2) then(\";\")", "by itself where it ends")>]
let ``digits that a reader could not follow are refused`` (field: string, words: string) =
    let line, problem = problemOf $"grammar A\nmessage M\n    a : {field}"
    Assert.Contains(words, problem)
    Assert.Equal(3, line)

/// The module that comes with dotelm is made from its grammar.
[<Fact>]
let ``the messages of Modbus are what their grammar makes`` () =
    let folder = Path.Combine(root, "packages/modbus")
    let grammar = Path.Combine(folder, "modbus.messages")
    Assert.Equal(0, Messages.run [ grammar; "--out"; Path.Combine(folder, "src"); "--check" ])
