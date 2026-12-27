/// `dotelm messages`: an Elm module that reads and writes the messages of a grammar.
module DotElm.Tests.MessageTests

open System
open System.IO
open System.Reflection
open DotElm.Cli
open DotElm.Core
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

let private modbus = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/messages/modbus.messages"))

let private moduleOf text =
    match MessageGrammar.read text |> Result.bind (MessageElm.write "modbus.messages") with
    | Ok made -> made
    | Error problem -> failwith $"{problem.Line}: {problem.Text}"

let private withMessages =
    lazy
        (let files =
            Map.ofList [
                for path in [ "elm.json"; "src/Checksum.elm"; "src/Message.elm" ] do
                    path, File.ReadAllText(Path.Combine(root, "packages/messages", path))
            ]
         Bootstrap.extend "messages" files catalog.Value |> Result.defaultWith (Diagnostics.text >> failwith))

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
        (let source name text = { Id = { Package = "app"; Name = [ name ] }; Path = $"src/{name}.elm"; Text = text }
         let sources = [ source "Modbus" (moduleOf modbus); source "Use" user ]
         Build.program "Use" withMessages.Value [ typeof<Order>.Assembly ] sources Build.Purpose.Call
         |> Result.defaultWith failwith
         |> Assembly.Load
         |> _.GetType("Use"))

let private call (name: string) (given: obj) =
    program.Value.GetMethod(name).Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| given |], null) :?> string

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
    match MessageGrammar.read text with
    | Ok _ -> failwith "This grammar has a mistake."
    | Error problem ->
        Assert.Contains(words, problem.Text)
        Assert.Equal(line, problem.Line)

/// These would make a module that Elm refuses, with an error in a file that nobody wrote.
[<Theory>]
[<InlineData("grammar A\nmessage B\n    type : u8", 3, "`type`")>]
[<InlineData("grammar A\nmessage B input(value : u8)\n    c : u8 = value", 2, "`value`")>]
[<InlineData("grammar A\nmessage Int\n    c : u8", 2, "`Int`")>]
let ``a name that Elm needs for itself is refused`` (text: string, line: int, name: string) =
    match MessageGrammar.read text |> Result.bind (MessageElm.write "a.messages") with
    | Ok _ -> failwith "This name can't be used."
    | Error problem ->
        Assert.Contains(name, problem.Text)
        Assert.Equal(line, problem.Line)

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
        (let source name text = { Id = { Package = "app"; Name = [ name ] }; Path = $"src/{name}.elm"; Text = text }
         let sources = [ source "Others" (moduleOf others); source "UseOthers" usesOthers ]
         Build.program "UseOthers" withMessages.Value [ typeof<Order>.Assembly ] sources Build.Purpose.Call
         |> Result.defaultWith failwith
         |> Assembly.Load
         |> _.GetType("UseOthers"))

let private callOther (name: string) (given: obj) =
    otherProgram.Value.GetMethod(name).Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| given |], null)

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

/// The module that comes with dotelm is made from its grammar.
[<Fact>]
let ``the messages of Modbus are what their grammar makes`` () =
    let folder = Path.Combine(root, "packages/modbus")
    let grammar = Path.Combine(folder, "modbus.messages")
    Assert.Equal(0, MessageElm.run [ grammar; "--out"; Path.Combine(folder, "src"); "--check" ])
