# Message

In the package dotelm/messages. To use it: `dotelm install dotelm/messages`

Reads and writes messages of bytes. `dotelm messages` makes a module from a grammar, and that module uses this one.

## Reader

```elm
type Reader value
```

Reads a value from bytes. Each byte is a number from 0 to 255.

## Problem

```elm
type alias Problem =
    { field : String, at : Int, found : String }
```

What is wrong with a message: the field, which byte counted from 0, and what was there.

## whole

```elm
whole : Reader value -> List Int -> Result Problem value
```

Reads a message of which all bytes are there. More bytes than it has are a problem too.

## arriving

```elm
arriving : Reader value -> List Int -> Maybe (Result String value)
```

Reads a message that is still arriving, for `Connection.receiveUntil`: `Nothing` while more bytes have to come.

    Connection.receiveUntil 1000 (Message.arriving Modbus.readReply) connection

## explain

```elm
explain : Problem -> String
```

The problem as a sentence.

    explain { field = "bytes", at = 1, found = "6" }
    --> "At byte 1, in `bytes`: 6 can't be there."

## unsigned

```elm
unsigned : String -> Int -> Order -> Reader Int
```

A number from 0, of so many bytes.

## signed

```elm
signed : String -> Int -> Order -> Reader Int
```

A number of so many bytes that may be negative.

## Order

```elm
type Order
    = BigEndian
    | LittleEndian
```

Which byte of a number comes first.

## exactly

```elm
exactly : String -> Int -> Reader Int -> Reader Int
```

Only this number.

## range

```elm
range : String -> Int -> Int -> Reader Int -> Reader Int
```

Only the numbers from the first to the second.

## oneOf

```elm
oneOf : String -> List Int -> Reader Int -> Reader Int
```

Only these numbers.

## repeat

```elm
repeat : String -> Int -> Reader value -> Reader (List value)
```

The same so many times.

## untilEnd

```elm
untilEnd : String -> Int -> Reader value -> Reader (List value)
```

The same until no bytes are left, at most so many times. Only for messages of which all bytes are there.

## sized

```elm
sized : String -> Int -> Reader value -> Reader value
```

A part that fills exactly so many bytes. It is read when they are all there.

## choose

```elm
choose : String -> (Int -> Maybe (Reader value)) -> Reader Int -> Reader value
```

Looks at a number, and goes on with the reader for it.

## position

```elm
position : Reader Int
```

Which byte comes next, counted from 0.

## checksum

```elm
checksum : String -> Int -> Order -> (List Int -> Int) -> Int -> Reader Int
```

A number that a function gives for all bytes from a position up to here.

## digits

```elm
digits : String -> Int -> Reader Int
```

A number of exactly so many digits, written as text: `0042`.

## digitsUpTo

```elm
digitsUpTo : String -> Int -> Reader Int
```

A number of one digit or more, but at most so many. It ends where no digit follows.

## optionalDigits

```elm
optionalDigits : String -> Int -> Reader (Maybe Int)
```

The same, or `Nothing` where there is no digit at all.

## followedBy

```elm
followedBy : String -> List Int -> Reader value -> Reader value
```

Something that always has these bytes right behind it.

## Marks

```elm
type alias Marks =
    { starts : List Int, ends : List Int, most : Int, escaped : List Int, with : Maybe Int, xor : Int }
```

The bytes that a frame starts and ends with, and how many it may have in between. Each of the `escaped` bytes gets
the byte `with` in front of it, or else is there twice. It is changed with `xor` too, which is 0 for no change.

## framed

```elm
framed : Marks -> Reader value -> Reader value
```

Something between marks. It is read when all of it is there, without what escaping added.

## map

```elm
map : (a -> b) -> Reader a -> Reader b
```

Changes what was read.

## andThen

```elm
andThen : (a -> Reader b) -> Reader a -> Reader b
```

Goes on with a reader that depends on what was read.

## succeed

```elm
succeed : value -> Reader value
```

Reads nothing, and gives this.

## fail

```elm
fail : String -> String -> Reader value
```

Is always a problem.

## Writer

```elm
type alias Writer =
    Result Problem (List Int)
```

The bytes of a value, or what can't be written. What would not read back as the same value is a problem.

## write

```elm
write : String -> Bool -> Int -> List Int -> Writer
```

A field, when this can be in it.

## writeUnsigned

```elm
writeUnsigned : String -> Int -> Order -> (Int -> Bool) -> Int -> Writer
```

A number from 0, in so many bytes.

## writeSigned

```elm
writeSigned : String -> Int -> Order -> (Int -> Bool) -> Int -> Writer
```

A number that may be negative, in so many bytes.

## writeAll

```elm
writeAll : List Writer -> Writer
```

Everything after each other, or the first problem, with the byte it would be at.

## writeAround

```elm
writeAround : Int -> (List Int -> Writer) -> Writer -> Writer
```

Writes what is around a part that is written already. The part begins so many bytes further on.

## writeChecksum

```elm
writeChecksum : String -> Int -> Order -> (List Int -> Int) -> List Writer -> Writer
```

Writes parts, and behind them the number that a function gives for their bytes.

## writeDigits

```elm
writeDigits : String -> Int -> (Int -> Bool) -> Int -> Writer
```

A number as text, with zeros in front of it up to so many digits.

## writeDigitsUpTo

```elm
writeDigitsUpTo : String -> Int -> (Int -> Bool) -> Int -> Writer
```

A number as text, with at most so many digits.

## writeOptionalDigits

```elm
writeOptionalDigits : String -> Int -> Maybe Int -> Writer
```

The same, or nothing at all.

## writeFramed

```elm
writeFramed : Marks -> Writer -> Writer
```

Puts the marks around what is written already, and escapes what is inside. What would not read back is a problem,
such as an end mark inside that nothing escapes.
