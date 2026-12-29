module Messages.Grammar exposing
    ( Branch
    , ByteOrder(..)
    , Field
    , Formula(..)
    , Grammar
    , Kind(..)
    , Limit(..)
    , Message
    , Names
    , Part(..)
    , Problem
    , Times(..)
    , bitsOf
    , fieldsOf
    , namesIn
    , sizeFrom
    )

{-| What the messages of a protocol look like (dev-docs/message-grammar.md). This knows nothing of Elm, so that other
code can be made from the same grammar.
-}


type ByteOrder
    = BigEndian
    | LittleEndian


{-| What a count or a fixed value is worked out from.
-}
type Formula
    = Number Int
    | Named String
    | Combined String Formula Formula


{-| `Unsigned` and `Signed` are whole numbers of so many bits. `Other` is another message, or a list of values with
names.
-}
type Kind
    = Unsigned Int
    | Signed Int
    | Other String


{-| `Checksum` is what an Elm function gives for the bytes of these fields, which stand right before it.
-}
type Limit
    = Is Formula
    | Range Int Int
    | OneOf (List Int)
    | Checksum String (List String)


{-| How many there are of a field. `UntilEnd` is as many as fit in what is left, and not more than this.
-}
type Times
    = Once
    | Repeat Formula
    | UntilEnd Int


{-| `size` is the number of bytes that it fills, where something else says so.
-}
type alias Field =
    { name : String
    , kind : Kind
    , limits : List Limit
    , times : Times
    , size : Maybe Formula
    , order : Maybe ByteOrder
    , line : Int
    }


{-| Which message follows a value of the field that a switch looks at, and what it has to be given. The last one can be
for all other values.
-}
type alias Branch =
    { value : Maybe Int
    , message : String
    , given : List Formula
    , line : Int
    }


type Part
    = OneField Field
    | Switch String (List Branch)


{-| In a frame, `body` is the name for whichever message is inside it. `inputs` is what a message has to be given.
`reply` is the message that answers this one, and what that is given.
-}
type alias Message =
    { name : String
    , body : Maybe String
    , inputs : List ( String, Kind )
    , reply : Maybe ( String, List Formula )
    , parts : List Part
    , line : Int
    }


{-| `rest` is the name for every number that is not in the list.
-}
type alias Names =
    { name : String
    , bits : Int
    , values : List ( Int, String )
    , rest : Maybe String
    , line : Int
    }


type alias Grammar =
    { name : String
    , order : Maybe ByteOrder
    , names : List Names
    , messages : List Message
    }


{-| What is wrong in the text of a grammar, and on which line.
-}
type alias Problem =
    { line : Int, text : String }


{-| The size of a number in bits, or nothing for another message.
-}
bitsOf : Grammar -> Kind -> Maybe Int
bitsOf grammar kind =
    case kind of
        Unsigned bits ->
            Just bits

        Signed bits ->
            Just bits

        Other name ->
            grammar.names |> List.filter (\found -> found.name == name) |> List.head |> Maybe.map .bits


namesIn : Formula -> List String
namesIn formula =
    case formula of
        Number _ ->
            []

        Named name ->
            [ name ]

        Combined _ left right ->
            namesIn left ++ namesIn right


{-| The field that a size is worked out from, and what it has more than the size. A writer goes the other way.
-}
sizeFrom : Formula -> Maybe ( String, Int )
sizeFrom size =
    case size of
        Named name ->
            Just ( name, 0 )

        Combined "-" (Named name) (Number more) ->
            Just ( name, more )

        Combined "+" (Named name) (Number less) ->
            Just ( name, -less )

        _ ->
            Nothing


fieldsOf : Message -> List Field
fieldsOf message =
    message.parts
        |> List.filterMap
            (\part ->
                case part of
                    OneField field ->
                        Just field

                    Switch _ _ ->
                        Nothing
            )
