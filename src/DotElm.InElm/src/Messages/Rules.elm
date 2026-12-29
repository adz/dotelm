module Messages.Rules exposing (checked)

{-| Whether the parts of a grammar fit together: what is named is there and known in time, every number fits in its
field, and nothing follows what goes on to the end.
-}

import Bitwise
import Messages.Grammar exposing (..)


{-| The grammar, or the first thing that is wrong with it.
-}
checked : Grammar -> Result Problem Grammar
checked grammar =
    first
        [ \() ->
            twice "types"
                (List.map (\message -> ( message.name, message.line )) grammar.messages
                    ++ List.map (\names -> ( names.name, names.line )) grammar.names
                )
        , \() ->
            twice "names"
                (List.concatMap (\names -> List.map (\( _, name ) -> ( name, names.line )) names.values) grammar.names)
        , \() -> every (oneMessage grammar) grammar.messages
        , \() -> every (\message -> ends grammar [] ( message.name, message.line )) grammar.messages
        ]
        |> Result.map (\() -> grammar)


type alias Check =
    Result Problem ()


first : List (() -> Check) -> Check
first checks =
    every (\check -> check ()) checks


every : (item -> Check) -> List item -> Check
every check items =
    case items of
        [] ->
            Ok ()

        item :: rest ->
            check item |> Result.andThen (\() -> every check rest)


wrong : Int -> String -> Check
wrong line text =
    Err { line = line, text = text }


{-| An error with this text, unless it is so.
-}
unless : Bool -> Int -> String -> Check
unless isRight line text =
    if isRight then
        Ok ()

    else
        wrong line text


{-| The error is about the second of two with the same name.
-}
twice : String -> List ( String, Int ) -> Check
twice what items =
    case items of
        [] ->
            Ok ()

        ( name, _ ) :: rest ->
            case List.filter (\( other, _ ) -> other == name) rest of
                ( _, line ) :: _ ->
                    wrong line $"there are two {what} called `{name}`"

                [] ->
                    twice what rest


find : String -> List { found | name : String } -> Maybe { found | name : String }
find name items =
    items |> List.filter (\item -> item.name == name) |> List.head


knows : List String -> Formula -> Line -> Check
knows known formula line =
    namesIn formula |> every (\name -> unless (List.member name known) line $"`{name}` is not known here yet")


type alias Line =
    Int


given : Grammar -> Line -> String -> List Formula -> Check
given grammar line name values =
    case find name grammar.messages of
        Nothing ->
            wrong line $"there is no message `{name}`"

        Just found ->
            if found.body /= Nothing then
                wrong line $"`{name}` is a frame: a message can be in it, and not the other way round"

            else
                unless (List.length found.inputs == List.length values)
                    line
                    $"`{name}` has to be given {List.length found.inputs} values, and gets {List.length values}"


{-| Whether nothing can follow this message.
-}
goesOn : Grammar -> List String -> String -> Bool
goesOn grammar path name =
    case find name grammar.messages of
        Just found ->
            not (List.member name path) && List.any (partGoesOn grammar (name :: path)) found.parts

        Nothing ->
            False


partGoesOn : Grammar -> List String -> Part -> Bool
partGoesOn grammar path part =
    case part of
        OneField field ->
            fieldGoesOn grammar path field

        Switch _ branches ->
            List.any (\branch -> goesOn grammar path branch.message) branches


fieldGoesOn : Grammar -> List String -> Field -> Bool
fieldGoesOn grammar path field =
    if field.size /= Nothing then
        False

    else
        case ( field.times, field.kind ) of
            ( UntilEnd _, _ ) ->
                True

            ( _, Other inner ) ->
                goesOn grammar path inner

            _ ->
                False


fits : Kind -> Line -> Int -> Check
fits kind line value =
    let
        isRight =
            case kind of
                Unsigned bits ->
                    value >= 0 && value < 2 ^ bits

                Signed bits ->
                    value >= -(2 ^ (bits - 1)) && value < 2 ^ (bits - 1)

                Decimal digits ->
                    value >= 0 && value < 10 ^ digits

                DecimalUpTo digits ->
                    value >= 0 && value < 10 ^ digits

                Other _ ->
                    True
    in
    unless isRight line $"{value} does not fit in this field"


isNumber : Kind -> Bool
isNumber kind =
    case kind of
        Other _ ->
            False

        _ ->
            True



-- FIELDS


before : Field -> Message -> List Part
before field message =
    takeWhile (\part -> part /= OneField field) message.parts


takeWhile : (item -> Bool) -> List item -> List item
takeWhile test items =
    case items of
        item :: rest ->
            if test item then
                item :: takeWhile test rest

            else
                []

        [] ->
            []


{-| What is in front of a part with a size has to be single numbers, so that a writer knows where the part begins.
-}
size : Grammar -> List String -> Message -> Field -> Formula -> Check
size grammar known message field formula =
    let
        isSingleNumber part =
            case part of
                OneField other ->
                    other.times
                        == Once
                        && (bitsOf grammar other.kind /= Nothing)
                        && not other.isOptional
                        && List.isEmpty other.follows

                Switch _ _ ->
                    False
    in
    case ( isNumber field.kind, sizeFrom formula ) of
        ( False, Nothing ) ->
            wrong field.line "a size is a field, and at most a number more or less: `size(length - 1)`"

        ( False, Just ( name, _ ) ) ->
            if bitsOf grammar field.kind /= Nothing || field.times /= Once then
                wrong field.line "only one message can have a size"

            else if not (List.member name known) then
                wrong field.line $"`{name}` is not known here yet"

            else if List.any (\( input, _ ) -> input == name) message.inputs then
                wrong field.line $"`{name}` has to be a field of `{message.name}`, so that it can be worked out"

            else
                unless (List.all isSingleNumber (before field message))
                    field.line
                    "only single numbers can come before a part with a size"

        _ ->
            wrong field.line "only one message can have a size"


{-| The bytes of a checksum are those from its first field up to itself.
-}
checksum : Message -> Field -> List String -> Check
checksum message field named =
    let
        earlier =
            before field message
                |> List.filterMap
                    (\part ->
                        case part of
                            OneField other ->
                                Just other.name

                            Switch _ _ ->
                                Nothing
                    )

        rightBefore =
            List.drop (List.length earlier - List.length named) earlier

        isUnsigned =
            case field.kind of
                Unsigned _ ->
                    True

                _ ->
                    False
    in
    if List.isEmpty named || rightBefore /= named then
        wrong field.line $"`{field.name}` has to name the fields right before it, in their order"

    else
        unless (isUnsigned && field.times == Once && List.length field.limits == 1)
            field.line
            "a checksum is one number without a sign, and has no other limit"


oneField : Grammar -> Maybe String -> List String -> Field -> Check
oneField grammar body known field =
    let
        bits =
            bitsOf grammar field.kind

        limit found =
            case found of
                Checksum _ _ ->
                    Ok ()

                Is (Number value) ->
                    fits field.kind field.line value

                Is formula ->
                    knows known formula field.line

                Range low high ->
                    every (fits field.kind field.line) [ low, high ]

                OneOf values ->
                    every (fits field.kind field.line) values

        ofOther name =
            first
                [ \() ->
                    if bits == Nothing && body /= Just name then
                        given grammar field.line name []

                    else
                        Ok ()
                , \() -> unless (List.isEmpty field.limits) field.line "only a number can have a limit"
                , \() ->
                    unless (field.times == Once || not (goesOn grammar [] name))
                        field.line
                        $"`{name}` goes on to the end, so there can be only one"
                ]

        ( isDecimal, hasAnyLength ) =
            case field.kind of
                Decimal _ ->
                    ( True, False )

                DecimalUpTo _ ->
                    ( True, True )

                _ ->
                    ( False, False )

        startsWithDigit =
            List.head field.follows |> Maybe.map (\byte -> byte >= 48 && byte <= 57) |> Maybe.withDefault True

        hasEnd =
            case field.kind of
                Other name ->
                    not (goesOn grammar [] name)

                _ ->
                    True

        hasOrder =
            field.order /= Nothing || grammar.order /= Nothing
    in
    first
        [ \() ->
            case field.kind of
                Other name ->
                    ofOther name

                _ ->
                    Ok ()
        , \() ->
            unless (Maybe.withDefault 0 bits <= 8 || isDecimal || hasOrder)
                field.line
                "say `bigEndian` or `littleEndian`: this number has more than one byte"
        , \() ->
            unless (not hasAnyLength || not startsWithDigit)
                field.line
                "`digits max(...)` ends where no digit follows: say what does, such as `then(\";\")`"
        , \() ->
            unless (not field.isOptional || (hasAnyLength && List.isEmpty field.limits && field.times == Once))
                field.line
                "only a number with `digits max(...)` and no other limit can be optional"
        , \() ->
            unless (List.isEmpty field.follows || (field.times == Once && field.size == Nothing && hasEnd))
                field.line
                "`then` can only stand behind one thing that shows by itself where it ends"
        , \() -> every limit field.limits
        , \() ->
            case field.times of
                Repeat formula ->
                    knows known formula field.line

                _ ->
                    Ok ()
        ]



-- MESSAGES


{-| A frame has one place for a message, whose length is known.
-}
frame : Grammar -> Message -> String -> Check
frame grammar message body =
    if find body grammar.messages /= Nothing then
        wrong message.line $"`{body}` is a message already: the frame needs a name of its own for what is inside"

    else
        unless
            (fieldsOf message
                |> List.filter (\field -> field.kind == Other body)
                |> List.map .times
                |> (==) [ Once ]
            )
            message.line
            $"a frame has one field with the type `{body}`"


{-| Whoever reads has to find the end of the frame, and to tell it from the same bytes inside.
-}
marks : Line -> Marks -> Check
marks line found =
    let
        change byte =
            Bitwise.xor (Maybe.withDefault 0 found.xor) byte

        isEscape byte =
            if found.with == Nothing then
                List.member byte found.escaped

            else
                found.with == Just byte

        meansAByte escape byte =
            if found.with == Nothing then
                byte == escape

            else
                List.member (change byte) found.escaped

        isTold =
            case found.ends of
                mark :: next :: _ ->
                    List.member mark found.escaped && not (isEscape mark && meansAByte mark next)

                [ mark ] ->
                    List.member mark found.escaped && not (isEscape mark)

                [] ->
                    True
    in
    if List.isEmpty found.ends then
        unless (List.isEmpty (found.starts ++ found.escaped) && (found.most == Nothing) && noEscapeByte found)
            line
            "say what the frame ends with, such as `ends(0x03)`"

    else
        first
            [ \() ->
                unless (Maybe.withDefault 0 found.most > 0)
                    line
                    "say how many bytes the frame has at most, such as `max(255)`, as what is read must have an end"
            , \() ->
                unless (not (List.isEmpty found.escaped) || noEscapeByte found)
                    line
                    "`with` and `xor` need `escape`, which says which bytes are escaped"
            , \() ->
                unless (found.xor == Nothing || found.with /= Nothing)
                    line
                    "`xor` needs `with`, the byte that stands in front of a changed one"
            , \() -> every (\byte -> unless (byte >= 0 && byte <= 255) line $"{byte} is no byte") (listOf found.with)
            , \() -> every (\byte -> unless (byte > 0 && byte <= 255) line $"{byte} changes no byte") (listOf found.xor)
            , \() ->
                every
                    (\byte ->
                        unless (List.member byte found.escaped)
                            line
                            $"{byte} is the escape byte, so it has to be escaped itself: name it in `escape`"
                    )
                    (listOf found.with)
            , \() ->
                unless (List.isEmpty found.escaped || isTold)
                    line
                    "the end can't be told from the same bytes inside: escape the first byte of `ends`"
            ]


noEscapeByte : Marks -> Bool
noEscapeByte found =
    found.with == Nothing && found.xor == Nothing


listOf : Maybe item -> List item
listOf item =
    item |> Maybe.map List.singleton |> Maybe.withDefault []


switch : Grammar -> List String -> Message -> String -> List Branch -> Check
switch grammar known message name branches =
    let
        line =
            branches |> List.head |> Maybe.map .line |> Maybe.withDefault message.line

        earlier =
            message.parts |> takeWhile (\part -> part /= Switch name branches) |> List.reverse |> List.head

        isLookedAt =
            case earlier of
                Just (OneField field) ->
                    (field.name == name) && isNumber field.kind && (field.times == Once) && not field.isOptional

                _ ->
                    False

        kind =
            fieldsOf message |> find name |> Maybe.map .kind |> Maybe.withDefault (Other name)

        oneBranch branch =
            first
                [ \() -> branch.value |> Maybe.map (fits kind branch.line) |> Maybe.withDefault (Ok ())
                , \() -> given grammar branch.line branch.message branch.given
                , \() -> every (\formula -> knows known formula branch.line) branch.given
                ]
    in
    first
        [ \() -> unless isLookedAt line $"the line before `switch({name})` has to be the number `{name}`"
        , \() ->
            unless (List.length message.parts <= 2)
                message.line
                $"`{message.name}` can have only the number `{name}` beside its switch"
        , \() ->
            branches
                |> List.map
                    (\branch ->
                        ( branch.value |> Maybe.map String.fromInt |> Maybe.withDefault "else", branch.line )
                    )
                |> twice "branches for"
        , \() -> every oneBranch branches
        ]


oneMessage : Grammar -> Message -> Check
oneMessage grammar message =
    let
        inputs =
            List.map Tuple.first message.inputs
    in
    first
        [ \() -> message.body |> Maybe.map (frame grammar message) |> Maybe.withDefault (Ok ())
        , \() -> marks message.line message.marks
        , \() ->
            twice "fields"
                (List.map (\name -> ( name, message.line )) inputs
                    ++ List.map (\field -> ( field.name, field.line )) (fieldsOf message)
                )
        ]
        |> Result.andThen (\() -> parts grammar message inputs False message.parts)
        |> Result.andThen
            (\known -> message.reply |> Maybe.map (reply grammar message known) |> Maybe.withDefault (Ok ()))


reply : Grammar -> Message -> List String -> ( String, List Formula ) -> Check
reply grammar message known ( name, values ) =
    first
        [ \() -> given grammar message.line name values
        , \() ->
            List.concatMap namesIn values
                |> every
                    (\used ->
                        unless (List.member used known) message.line $"`{used}` is no number of `{message.name}`"
                    )
        ]


{-| The names that can be counted with after these parts: numbers that are there once.
-}
parts : Grammar -> Message -> List String -> Bool -> List Part -> Result Problem (List String)
parts grammar message known isOver left =
    let
        nothingFollows line =
            unless (not isOver) line "nothing can follow what goes on to the end, or a switch"
    in
    case left of
        [] ->
            Ok known

        (OneField field) :: rest ->
            let
                limit found =
                    case found of
                        Checksum _ named ->
                            checksum message field named

                        _ ->
                            Ok ()

                next =
                    if field.times == Once && isNumber field.kind && not field.isOptional then
                        field.name :: known

                    else
                        known
            in
            first
                [ \() -> nothingFollows field.line
                , \() -> oneField grammar message.body known field
                , \() -> every limit field.limits
                , \() -> field.size |> Maybe.map (size grammar known message field) |> Maybe.withDefault (Ok ())
                ]
                |> Result.andThen
                    (\() -> parts grammar message next (fieldGoesOn grammar [ message.name ] field) rest)

        (Switch name branches) :: rest ->
            first
                [ \() ->
                    nothingFollows (branches |> List.head |> Maybe.map .line |> Maybe.withDefault message.line)
                , \() -> switch grammar known message name branches
                ]
                |> Result.andThen (\() -> parts grammar message known True rest)


{-| A message in itself has no end.
-}
ends : Grammar -> List String -> ( String, Line ) -> Check
ends grammar path ( name, line ) =
    if List.member name path then
        wrong line $"`{name}` has itself in it, so it has no end"

    else
        case find name grammar.messages of
            Just found ->
                within found |> every (ends grammar (name :: path))

            Nothing ->
                Ok ()


{-| The messages that a message has in it.
-}
within : Message -> List ( String, Line )
within message =
    message.parts
        |> List.concatMap
            (\part ->
                case part of
                    OneField field ->
                        case field.kind of
                            Other name ->
                                [ ( name, field.line ) ]

                            _ ->
                                []

                    Switch _ branches ->
                        List.map (\branch -> ( branch.message, branch.line )) branches
            )
