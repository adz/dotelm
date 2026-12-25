module Message exposing
    ( Reader, Problem, whole, arriving, explain
    , unsigned, signed, Order(..), exactly, range, oneOf, repeat, untilEnd, sized, choose, position, checksum
    , map, andThen, succeed, fail
    , Writer, write, writeUnsigned, writeSigned, writeAll, writeAround, writeChecksum
    )

{-| Reads and writes messages of bytes. `dotelm messages` makes a module from a grammar, and that module uses this one.


# Reading

@docs Reader, Problem, whole, arriving, explain


# The parts of a message

@docs unsigned, signed, Order, exactly, range, oneOf, repeat, untilEnd, sized, choose, position, checksum


# Putting readers together

@docs map, andThen, succeed, fail


# Writing

@docs Writer, write, writeUnsigned, writeSigned, writeAll, writeAround, writeChecksum

-}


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
