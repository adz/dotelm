module Message exposing
    ( Reader, Problem, whole, arriving, explain
    , unsigned, signed, Order(..), exactly, range, oneOf, repeat, untilEnd, sized, choose, position, checksum
    , digits, digitsUpTo, optionalDigits, followedBy, Marks, framed
    , map, andThen, succeed, fail
    , Writer, write, writeUnsigned, writeSigned, writeAll, writeAround, writeChecksum
    , writeDigits, writeDigitsUpTo, writeOptionalDigits, writeFramed
    )

{-| Reads and writes messages of bytes. `dotelm messages` makes a module from a grammar, and that module uses this one.


# Reading

@docs Reader, Problem, whole, arriving, explain


# The parts of a message

@docs unsigned, signed, Order, exactly, range, oneOf, repeat, untilEnd, sized, choose, position, checksum


# Numbers written as text, and marks around a message

@docs digits, digitsUpTo, optionalDigits, followedBy, Marks, framed


# Putting readers together

@docs map, andThen, succeed, fail


# Writing

@docs Writer, write, writeUnsigned, writeSigned, writeAll, writeAround, writeChecksum
@docs writeDigits, writeDigitsUpTo, writeOptionalDigits, writeFramed

-}

import Bitwise


{-| Reads a value from bytes. Each byte is a number from 0 to 255.
-}
type Reader value
    = Reader (Place -> Reading value)


type alias Place =
    { all : List Int, at : Int, left : List Int }


type Reading value
    = Found value Place
    | Short Problem
    | Wrong Problem


{-| What is wrong with a message: the field, which byte counted from 0, and what was there.
-}
type alias Problem =
    { field : String, at : Int, found : String }


{-| The problem as a sentence.

    explain { field = "bytes", at = 1, found = "6" }
    --> "At byte 1, in `bytes`: 6 can't be there."

-}
explain : Problem -> String
explain problem =
    "At byte " ++ String.fromInt problem.at ++ ", in `" ++ problem.field ++ "`: " ++ problem.found ++ " can't be there."


{-| Reads a message of which all bytes are there. More bytes than it has are a problem too.
-}
whole : Reader value -> List Int -> Result Problem value
whole (Reader reader) bytes =
    reader (start bytes) |> ended


start : List Int -> Place
start bytes =
    { all = bytes, at = 0, left = bytes }


ended : Reading value -> Result Problem value
ended reading =
    case reading of
        Found value place ->
            if List.isEmpty place.left then
                Ok value

            else
                Err { field = "end", at = place.at, found = tooMany place.left }

        Short problem ->
            Err problem

        Wrong problem ->
            Err problem


{-| Reads a message that is still arriving, for `Connection.receiveUntil`: `Nothing` while more bytes have to come.

    Connection.receiveUntil 1000 (Message.arriving Modbus.readReply) connection

-}
arriving : Reader value -> List Int -> Maybe (Result String value)
arriving (Reader reader) bytes =
    case reader (start bytes) of
        Short _ ->
            Nothing

        reading ->
            reading |> ended |> Result.mapError explain |> Just


{-| Which byte of a number comes first.
-}
type Order
    = BigEndian
    | LittleEndian


{-| A number from 0, of so many bytes.
-}
unsigned : String -> Int -> Order -> Reader Int
unsigned field count order =
    Reader
        (\place ->
            let
                bytes =
                    List.take count place.left

                number =
                    case order of
                        BigEndian ->
                            bytes |> List.foldl (\byte sum -> sum * 256 + byte) 0

                        LittleEndian ->
                            bytes |> List.foldr (\byte sum -> sum * 256 + byte) 0
            in
            if List.length bytes < count then
                Short { field = field, at = place.at + List.length bytes, found = "the end" }

            else
                Found number { place | at = place.at + count, left = List.drop count place.left }
        )


{-| A number of so many bytes that may be negative.
-}
signed : String -> Int -> Order -> Reader Int
signed field count order =
    unsigned field count order
        |> map
            (\number ->
                if number >= 256 ^ count // 2 then
                    number - 256 ^ count

                else
                    number
            )


check : String -> (Int -> Bool) -> Reader Int -> Reader Int
check field isRight (Reader reader) =
    Reader
        (\place ->
            case reader place of
                Found value next ->
                    if isRight value then
                        Found value next

                    else
                        Wrong { field = field, at = place.at, found = String.fromInt value }

                other ->
                    other
        )


{-| Only this number.
-}
exactly : String -> Int -> Reader Int -> Reader Int
exactly field value =
    check field ((==) value)


{-| Only the numbers from the first to the second.
-}
range : String -> Int -> Int -> Reader Int -> Reader Int
range field low high =
    check field (\value -> value >= low && value <= high)


{-| Only these numbers.
-}
oneOf : String -> List Int -> Reader Int -> Reader Int
oneOf field values =
    check field (\value -> List.member value values)


{-| The same so many times.
-}
repeat : String -> Int -> Reader value -> Reader (List value)
repeat field count (Reader reader) =
    Reader
        (\place ->
            if count < 0 then
                Wrong { field = field, at = place.at, found = String.fromInt count ++ " of them" }

            else
                repeatFrom [] count reader place
        )


repeatFrom : List value -> Int -> (Place -> Reading value) -> Place -> Reading (List value)
repeatFrom found count reader place =
    if count <= 0 then
        Found (List.reverse found) place

    else
        case reader place of
            Found value next ->
                repeatFrom (value :: found) (count - 1) reader next

            Short problem ->
                Short problem

            Wrong problem ->
                Wrong problem


{-| The same until no bytes are left, at most so many times. Only for messages of which all bytes are there.
-}
untilEnd : String -> Int -> Reader value -> Reader (List value)
untilEnd field most (Reader reader) =
    Reader (\place -> untilEndFrom field [] most reader place)


untilEndFrom : String -> List value -> Int -> (Place -> Reading value) -> Place -> Reading (List value)
untilEndFrom field found most reader place =
    if List.isEmpty place.left then
        Found (List.reverse found) place

    else if most <= 0 then
        Wrong { field = field, at = place.at, found = "more than fits" }

    else
        case reader place of
            Found value next ->
                untilEndFrom field (value :: found) (most - 1) reader next

            Short problem ->
                Short problem

            Wrong problem ->
                Wrong problem


{-| A part that fills exactly so many bytes. It is read when they are all there.
-}
sized : String -> Int -> Reader value -> Reader value
sized field count (Reader reader) =
    Reader
        (\place ->
            let
                inside =
                    List.take count place.left

                next =
                    { place | at = place.at + count, left = List.drop count place.left }
            in
            if count < 0 then
                Wrong { field = field, at = place.at, found = String.fromInt count ++ " bytes" }

            else if List.length inside < count then
                Short { field = field, at = place.at + List.length inside, found = "the end" }

            else
                case reader { place | left = inside } of
                    Found value end ->
                        if List.isEmpty end.left then
                            Found value next

                        else
                            Wrong { field = field, at = end.at, found = tooMany end.left }

                    Short problem ->
                        Wrong problem

                    Wrong problem ->
                        Wrong problem
        )


tooMany : List Int -> String
tooMany bytes =
    String.fromInt (List.length bytes) ++ " bytes too many"


{-| Which byte comes next, counted from 0.
-}
position : Reader Int
position =
    Reader (\place -> Found place.at place)


{-| A number that a function gives for all bytes from a position up to here.
-}
checksum : String -> Int -> Order -> (List Int -> Int) -> Int -> Reader Int
checksum field count order make from =
    Reader
        (\place ->
            case unsigned field count order of
                Reader reader ->
                    case reader place of
                        Found value next ->
                            if value == (place.all |> List.drop from |> List.take (place.at - from) |> make) then
                                Found value next

                            else
                                Wrong { field = field, at = place.at, found = "another checksum" }

                        other ->
                            other
        )


{-| A number of exactly so many digits, written as text: `0042`.
-}
digits : String -> Int -> Reader Int
digits field count =
    Reader (\place -> digitsFrom field count count 0 place)


{-| A number of one digit or more, but at most so many. It ends where no digit follows.
-}
digitsUpTo : String -> Int -> Reader Int
digitsUpTo field most =
    Reader (\place -> digitsFrom field 1 most 0 place)


{-| The same, or `Nothing` where there is no digit at all.
-}
optionalDigits : String -> Int -> Reader (Maybe Int)
optionalDigits field most =
    Reader
        (\place ->
            case place.left of
                byte :: _ ->
                    if isDigit byte then
                        case digitsUpTo field most of
                            Reader reader ->
                                case reader place of
                                    Found value next ->
                                        Found (Just value) next

                                    Short problem ->
                                        Short problem

                                    Wrong problem ->
                                        Wrong problem

                    else
                        Found Nothing place

                [] ->
                    Short { field = field, at = place.at, found = "the end" }
        )


{-| At least so many digits more, and at most so many.
-}
digitsFrom : String -> Int -> Int -> Int -> Place -> Reading Int
digitsFrom field least most sum place =
    if most <= 0 then
        Found sum place

    else
        case place.left of
            byte :: rest ->
                if isDigit byte then
                    digitsFrom field
                        (least - 1)
                        (most - 1)
                        (sum * 10 + byte - 48)
                        { place | at = place.at + 1, left = rest }

                else if least <= 0 then
                    Found sum place

                else
                    Wrong { field = field, at = place.at, found = shown byte }

            [] ->
                Short { field = field, at = place.at, found = "the end" }


isDigit : Int -> Bool
isDigit byte =
    byte >= 48 && byte <= 57


{-| A byte as a character, when it is one that can be seen.
-}
shown : Int -> String
shown byte =
    if byte > 32 && byte < 127 then
        "`" ++ String.fromChar (Char.fromCode byte) ++ "`"

    else
        String.fromInt byte


{-| Something that always has these bytes right behind it.
-}
followedBy : String -> List Int -> Reader value -> Reader value
followedBy field bytes reader =
    reader |> andThen (\value -> Reader (\place -> marked field bytes place |> giving value))


giving : value -> Reading () -> Reading value
giving value reading =
    case reading of
        Found () place ->
            Found value place

        Short problem ->
            Short problem

        Wrong problem ->
            Wrong problem


marked : String -> List Int -> Place -> Reading ()
marked field bytes place =
    case ( bytes, place.left ) of
        ( [], _ ) ->
            Found () place

        ( _, [] ) ->
            Short { field = field, at = place.at, found = "the end" }

        ( byte :: others, next :: rest ) ->
            if byte == next then
                marked field others { place | at = place.at + 1, left = rest }

            else
                Wrong { field = field, at = place.at, found = shown next }


{-| The bytes that a frame starts and ends with, and how many it may have in between. Each of the `escaped` bytes gets
the byte `with` in front of it, or else is there twice. It is changed with `xor` too, which is 0 for no change.
-}
type alias Marks =
    { starts : List Int, ends : List Int, most : Int, escaped : List Int, with : Maybe Int, xor : Int }


{-| Something between marks. It is read when all of it is there, without what escaping added.
-}
framed : Marks -> Reader value -> Reader value
framed marks (Reader reader) =
    Reader
        (\place ->
            case marked "start" marks.starts place of
                Found () next ->
                    case unescaped marks [] 0 next of
                        Found inside end ->
                            case reader (start inside) of
                                Found value last ->
                                    if List.isEmpty last.left then
                                        Found value end

                                    else
                                        Wrong
                                            { field = "end"
                                            , at = next.at + wireLength marks inside last.at
                                            , found = tooMany last.left
                                            }

                                Short problem ->
                                    Wrong { problem | at = next.at + wireLength marks inside problem.at }

                                Wrong problem ->
                                    Wrong { problem | at = next.at + wireLength marks inside problem.at }

                        Short problem ->
                            Short problem

                        Wrong problem ->
                            Wrong problem

                Short problem ->
                    Short problem

                Wrong problem ->
                    Wrong problem
        )


{-| The bytes up to the end mark, as they were before they were escaped.
-}
unescaped : Marks -> List Int -> Int -> Place -> Reading (List Int)
unescaped marks inside count place =
    case marked "end" marks.ends place of
        Found () next ->
            Found (List.reverse inside) next

        Short problem ->
            if count > marks.most then
                Wrong { field = "end", at = place.at, found = "more than fits" }

            else
                Short problem

        Wrong _ ->
            case place.left of
                byte :: rest ->
                    if count >= marks.most then
                        Wrong { field = "end", at = place.at, found = "more than fits" }

                    else if isEscape marks byte then
                        case rest of
                            next :: others ->
                                if meansAByte marks byte next then
                                    unescaped marks
                                        (Bitwise.xor marks.xor next :: inside)
                                        (count + 2)
                                        { place | at = place.at + 2, left = others }

                                else
                                    Wrong { field = "escape", at = place.at + 1, found = shown next }

                            [] ->
                                Short { field = "end", at = place.at + 1, found = "the end" }

                    else if List.member byte marks.escaped then
                        Wrong { field = "escape", at = place.at, found = shown byte }

                    else
                        unescaped marks (byte :: inside) (count + 1) { place | at = place.at + 1, left = rest }

                [] ->
                    Short { field = "end", at = place.at, found = "the end" }


isEscape : Marks -> Int -> Bool
isEscape marks byte =
    case marks.with of
        Just before ->
            byte == before

        Nothing ->
            List.member byte marks.escaped


{-| Whether this byte stands for another one behind the escape byte.
-}
meansAByte : Marks -> Int -> Int -> Bool
meansAByte marks before byte =
    case marks.with of
        Just _ ->
            List.member (Bitwise.xor marks.xor byte) marks.escaped

        Nothing ->
            byte == before


escape : Marks -> Int -> List Int
escape marks byte =
    if List.member byte marks.escaped then
        [ Maybe.withDefault byte marks.with, Bitwise.xor marks.xor byte ]

    else
        [ byte ]


{-| How many bytes the first ones take when they are escaped.
-}
wireLength : Marks -> List Int -> Int -> Int
wireLength marks bytes count =
    bytes |> List.take count |> List.concatMap (escape marks) |> List.length


{-| Looks at a number, and goes on with the reader for it.
-}
choose : String -> (Int -> Maybe (Reader value)) -> Reader Int -> Reader value
choose field readerFor (Reader reader) =
    Reader
        (\place ->
            case reader place of
                Found value next ->
                    case readerFor value of
                        Just (Reader more) ->
                            more next

                        Nothing ->
                            Wrong { field = field, at = place.at, found = String.fromInt value }

                Short problem ->
                    Short problem

                Wrong problem ->
                    Wrong problem
        )


{-| Changes what was read.
-}
map : (a -> b) -> Reader a -> Reader b
map change reader =
    reader |> andThen (change >> succeed)


{-| Goes on with a reader that depends on what was read.
-}
andThen : (a -> Reader b) -> Reader a -> Reader b
andThen more (Reader reader) =
    Reader
        (\place ->
            case reader place of
                Found value next ->
                    case more value of
                        Reader following ->
                            following next

                Short problem ->
                    Short problem

                Wrong problem ->
                    Wrong problem
        )


{-| Reads nothing, and gives this.
-}
succeed : value -> Reader value
succeed value =
    Reader (Found value)


{-| Is always a problem.
-}
fail : String -> String -> Reader value
fail field found =
    Reader (\place -> Wrong { field = field, at = place.at, found = found })


{-| The bytes of a value, or what can't be written. What would not read back as the same value is a problem.
-}
type alias Writer =
    Result Problem (List Int)


{-| A field, when this can be in it.
-}
write : String -> Bool -> Int -> List Int -> Writer
write field isRight value bytes =
    if isRight then
        Ok bytes

    else
        Err { field = field, at = 0, found = String.fromInt value }


{-| A number from 0, in so many bytes.
-}
writeUnsigned : String -> Int -> Order -> (Int -> Bool) -> Int -> Writer
writeUnsigned field count order isRight value =
    let
        bytes =
            bytesOf count value []
    in
    write field
        (value >= 0 && value < 256 ^ count && isRight value)
        value
        (case order of
            BigEndian ->
                bytes

            LittleEndian ->
                List.reverse bytes
        )


{-| A number that may be negative, in so many bytes.
-}
writeSigned : String -> Int -> Order -> (Int -> Bool) -> Int -> Writer
writeSigned field count order isRight value =
    if value >= -(256 ^ count // 2) && value < 256 ^ count // 2 && isRight value then
        writeUnsigned field count order (always True) (modBy (256 ^ count) value)

    else
        write field False value []


bytesOf : Int -> Int -> List Int -> List Int
bytesOf count value bytes =
    if count <= 0 then
        bytes

    else
        bytesOf (count - 1) (value // 256) (modBy 256 value :: bytes)


{-| Everything after each other, or the first problem, with the byte it would be at.
-}
writeAll : List Writer -> Writer
writeAll parts =
    writeOnto [] parts


writeOnto : List Int -> List Writer -> Writer
writeOnto written parts =
    case parts of
        [] ->
            Ok (List.reverse written)

        (Ok bytes) :: rest ->
            writeOnto (List.reverse bytes ++ written) rest

        (Err problem) :: _ ->
            Err { problem | at = problem.at + List.length written }


{-| Writes what is around a part that is written already. The part begins so many bytes further on.
-}
writeAround : Int -> (List Int -> Writer) -> Writer -> Writer
writeAround before around part =
    case part of
        Ok bytes ->
            around bytes

        Err problem ->
            Err { problem | at = problem.at + before }


{-| Writes parts, and behind them the number that a function gives for their bytes.
-}
writeChecksum : String -> Int -> Order -> (List Int -> Int) -> List Writer -> Writer
writeChecksum field count order make parts =
    case writeAll parts of
        Ok bytes ->
            writeAll [ Ok bytes, writeUnsigned field count order (always True) (make bytes) ]

        problem ->
            problem


{-| A number as text, with zeros in front of it up to so many digits.
-}
writeDigits : String -> Int -> (Int -> Bool) -> Int -> Writer
writeDigits field count isRight value =
    write field
        (value >= 0 && value < 10 ^ count && isRight value)
        value
        (String.fromInt value |> String.padLeft count '0' |> codes)


{-| A number as text, with at most so many digits.
-}
writeDigitsUpTo : String -> Int -> (Int -> Bool) -> Int -> Writer
writeDigitsUpTo field most isRight value =
    write field (value >= 0 && value < 10 ^ most && isRight value) value (String.fromInt value |> codes)


{-| The same, or nothing at all.
-}
writeOptionalDigits : String -> Int -> Maybe Int -> Writer
writeOptionalDigits field most value =
    case value of
        Just number ->
            writeDigitsUpTo field most (always True) number

        Nothing ->
            Ok []


codes : String -> List Int
codes text =
    text |> String.toList |> List.map Char.toCode


{-| Puts the marks around what is written already, and escapes what is inside. What would not read back is a problem,
such as an end mark inside that nothing escapes.
-}
writeFramed : Marks -> Writer -> Writer
writeFramed marks inside =
    case inside of
        Ok bytes ->
            let
                wire =
                    List.concatMap (escape marks) bytes ++ marks.ends
            in
            case unescaped marks [] 0 (start wire) of
                Found read place ->
                    if read == bytes && List.isEmpty place.left then
                        Ok (marks.starts ++ wire)

                    else
                        Err { field = "end", at = List.length marks.starts, found = "the end mark inside" }

                Short problem ->
                    Err problem

                Wrong problem ->
                    Err { problem | at = problem.at + List.length marks.starts }

        Err problem ->
            Err { problem | at = problem.at + List.length marks.starts }
