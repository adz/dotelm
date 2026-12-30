module Messages.Module exposing (written)

{-| The Elm module for a grammar: a type, a reader and a writer for each message. It uses the library `Message`.
-}

import Messages.Grammar exposing (..)
import Set exposing (Set)


{-| The text of the module, before it is formatted. `source` is the grammar's file, for whoever opens the module.
-}
written : String -> Grammar -> Result Problem String
written source grammar =
    case refused grammar of
        Just problem ->
            Err problem

        Nothing ->
            Ok (text source grammar)


text : String -> Grammar -> String
text source grammar =
    ([ $"module {grammar.name} exposing (..)\n\n"
        ++ $"{{-| Made by `dotelm messages` from {source}. Change that file, and not this one.\n-}}\n\n"
        ++ imports grammar
     ]
        ++ List.concatMap
            (\message ->
                [ typeOf message, reader grammar message, writer grammar message ] ++ reply message
            )
            grammar.messages
        ++ List.concatMap namedValues grammar.names
        |> String.join "\n\n\n"
    )
        ++ "\n"



-- NAMES


small : String -> String
small name =
    String.toLower (String.left 1 name) ++ String.dropLeft 1 name


quoted : String -> String
quoted name =
    $"\"{name}\""


indented : Int -> String -> String
indented count lines =
    lines
        |> String.split "\n"
        |> List.map
            (\line ->
                if line == "" then
                    line

                else
                    String.repeat count " " ++ line
            )
        |> String.join "\n"


{-| Names that Elm or the module itself needs.
-}
taken : Set String
taken =
    Set.fromList
        (String.words "if then else case of let in type module where import exposing as port"
            ++ String.words "Int Float Bool True False String Char List Maybe Just Nothing"
            ++ String.words "Result Ok Err Order BigEndian LittleEndian Reader Writer Never Message"
        )


takenByInputs : Set String
takenByInputs =
    Set.fromList (String.words "value it item body asked number always inside") |> Set.union taken


refused : Grammar -> Maybe Problem
refused grammar =
    let
        ofMessage message =
            [ ( message.name, message.line, taken ) ]
                ++ List.map (\name -> ( name, message.line, takenByInputs )) (inputs message)
                ++ List.map (\field -> ( field.name, field.line, taken )) (fieldsOf message)

        ofNames names =
            ( names.name, names.line, taken )
                :: List.map (\( _, name ) -> ( name, names.line, taken )) names.values
    in
    (List.concatMap ofMessage grammar.messages ++ List.concatMap ofNames grammar.names)
        |> List.filter (\( name, _, others ) -> Set.member name others)
        |> List.head
        |> Maybe.map
            (\( name, line, _ ) ->
                { line = line
                , text = $"`{name}` means something in the Elm module already: choose another name"
                }
            )


{-| The modules that checksums come from.
-}
imports : Grammar -> String
imports grammar =
    let
        moduleOf elm =
            elm |> String.split "." |> List.reverse |> List.drop 1 |> List.reverse |> String.join "."
    in
    grammar.messages
        |> List.concatMap fieldsOf
        |> List.filterMap checksumOf
        |> List.map (\( elm, _ ) -> $"import {moduleOf elm}")
        |> (::) "import Message exposing (Order(..), Reader, Writer)"
        |> Set.fromList
        |> Set.toList
        |> String.join "\n"



-- WHAT A MESSAGE HAS


{-| How a formula looks in Elm. `valueOf` gives what stands for a name.
-}
inElm : (String -> String) -> Formula -> String
inElm valueOf formula =
    case formula of
        Number number ->
            String.fromInt number

        Named name ->
            valueOf name

        Combined "/" left right ->
            $"({inElm valueOf left} // {inElm valueOf right})"

        Combined sign left right ->
            $"({inElm valueOf left} {sign} {inElm valueOf right})"


{-| The code of each value that something is given, with a space before it.
-}
arguments : (String -> String) -> List Formula -> String
arguments valueOf formulas =
    formulas |> List.map (\formula -> " " ++ inElm valueOf formula) |> String.concat


{-| What a field has to be, where that is worked out.
-}
exactly : Field -> Maybe Formula
exactly field =
    firstOf
        (\limit ->
            case limit of
                Is formula ->
                    Just formula

                _ ->
                    Nothing
        )
        field.limits


checksumOf : Field -> Maybe ( String, List String )
checksumOf field =
    firstOf
        (\limit ->
            case limit of
                Checksum elm named ->
                    Just ( elm, named )

                _ ->
                    Nothing
        )
        field.limits


firstOf : (item -> Maybe found) -> List item -> Maybe found
firstOf choose items =
    items |> List.filterMap choose |> List.head


isFixed : Field -> Bool
isFixed field =
    exactly field /= Nothing || checksumOf field /= Nothing


fieldNamed : String -> Message -> Maybe Field
fieldNamed name message =
    fieldsOf message |> List.filter (\field -> field.name == name) |> List.head


{-| The list whose length says this count already. One that is worked out from others is not such a count.
-}
countOf : Message -> String -> Maybe Field
countOf message name =
    if fieldNamed name message |> Maybe.map isFixed |> Maybe.withDefault False then
        Nothing

    else
        fieldsOf message |> List.filter (\field -> field.times == Repeat (Named name)) |> List.head


{-| How much more this number is than the size of the part that it says the size of.
-}
sizedBy : Message -> String -> Maybe Int
sizedBy message name =
    fieldsOf message
        |> firstOf (.size >> Maybe.andThen sizeFrom)
        |> Maybe.andThen
            (\( from, more ) ->
                if from == name then
                    Just more

                else
                    Nothing
            )


{-| The fields that a program sees: not those that are worked out from others.
-}
shown : Message -> List Field
shown message =
    fieldsOf message
        |> List.filter
            (\field ->
                not (isFixed field)
                    && (countOf message field.name == Nothing)
                    && (sizedBy message field.name == Nothing)
            )


switchOf : Message -> Maybe ( String, List Branch )
switchOf message =
    firstOf
        (\part ->
            case part of
                Switch name branches ->
                    Just ( name, branches )

                OneField _ ->
                    Nothing
        )
        message.parts


inputs : Message -> List String
inputs message =
    List.map Tuple.first message.inputs


{-| The checksum that begins with this field.
-}
checksumFrom : Message -> String -> Maybe ( Field, String, List String )
checksumFrom message name =
    fieldsOf message
        |> firstOf
            (\field ->
                checksumOf field
                    |> Maybe.andThen
                        (\( elm, named ) ->
                            if List.head named == Just name then
                                Just ( field, elm, named )

                            else
                                Nothing
                        )
            )


{-| Whether every number has a meaning, also those that are not in the list.
-}
hasRest : Grammar -> String -> Bool
hasRest grammar name =
    List.any (\names -> names.name == name && names.rest /= Nothing) grammar.names


orderOf : Grammar -> Field -> String
orderOf grammar field =
    let
        order =
            if field.order == Nothing then
                grammar.order

            else
                field.order
    in
    if order == Just LittleEndian then
        "LittleEndian"

    else
        "BigEndian"


bytesOf : Grammar -> Field -> Int
bytesOf grammar field =
    Maybe.withDefault 0 (bitsOf grammar field.kind) // 8


{-| The number has to stay in the value where the message alone does not say which it was.
-}
keepsNumber : List Branch -> Branch -> Bool
keepsNumber branches branch =
    branch.value == Nothing || List.length (List.filter (\other -> other.message == branch.message) branches) > 1


{-| One branch for each message.
-}
distinct : List Branch -> List Branch
distinct branches =
    case branches of
        branch :: rest ->
            branch :: distinct (List.filter (\other -> other.message /= branch.message) rest)

        [] ->
            []



-- TYPES


typeOf : Message -> String
typeOf message =
    case switchOf message of
        Just ( _, branches ) ->
            let
                number branch =
                    if keepsNumber branches branch then
                        "Int "

                    else
                        ""
            in
            distinct branches
                |> List.map (\branch -> $"{message.name}{branch.message} {number branch}{branch.message}")
                |> String.join "\n    | "
                |> (\cases -> $"type {message.name}\n    = {cases}")

        Nothing ->
            let
                fields =
                    shown message |> List.map (fieldType message) |> String.join ", "

                body =
                    message.body |> Maybe.map (\name -> " " ++ small name) |> Maybe.withDefault ""
            in
            $"type alias {message.name}{body} =\n    {{ {fields} }}"


fieldType : Message -> Field -> String
fieldType message field =
    let
        kind =
            case field.kind of
                Other name ->
                    if message.body == Just name then
                        small name

                    else
                        name

                _ ->
                    if field.isOptional then
                        "Maybe Int"

                    else
                        "Int"
    in
    if field.times == Once then
        $"{field.name} : {kind}"

    else
        $"{field.name} : List {kind}"


{-| The type of a message, as an argument.
-}
typeName : Message -> String
typeName message =
    case message.body of
        Just body ->
            $"({message.name} {small body})"

        Nothing ->
            message.name


signature : Message -> List String -> String
signature message rest =
    List.map (\_ -> "Int") message.inputs ++ rest |> String.join " -> "


{-| The names that stand between the name of a function and its `=`.
-}
parameters : Message -> String -> String
parameters message verb =
    (inputs message ++ (message.body |> Maybe.map (\body -> [ verb ++ body ]) |> Maybe.withDefault []))
        |> List.map (\name -> " " ++ name)
        |> String.concat



-- READERS


reader : Grammar -> Message -> String
reader grammar message =
    let
        body =
            message.body |> Maybe.map (\name -> [ $"Reader {small name}" ]) |> Maybe.withDefault []

        kind =
            signature message (body ++ [ $"Reader {typeName message}" ])
    in
    $"read{message.name} : {kind}\nread{message.name}{parameters message "read"} ="
        ++ framed message.marks (readParts grammar message message.parts)


{-| The steps of a reader, inside what reads the marks around a frame. A single step needs no `do`.
-}
framed : Marks -> List String -> String
framed marks steps =
    let
        around =
            if List.isEmpty marks.ends then
                ""

            else
                $"\n    Message.framed {marksOf marks}"
    in
    case ( steps, around ) of
        ( [ step ], "" ) ->
            "\n" ++ indented 4 step

        ( _, "" ) ->
            " do\n" ++ indented 4 (String.join "\n" steps)

        _ ->
            around ++ " <| do\n" ++ indented 8 (String.join "\n" steps)


marksOf : Marks -> String
marksOf marks =
    let
        number value =
            value |> Maybe.map (\found -> $"(Just {String.fromInt found})") |> Maybe.withDefault "Nothing"
    in
    $"{{ starts = [ {listed marks.starts} ], ends = [ {listed marks.ends} ], most = {Maybe.withDefault 0 marks.most}"
        ++ $", escaped = [ {listed marks.escaped} ], with = {number marks.with}, xor = {Maybe.withDefault 0 marks.xor} }}"


{-| A reader for one field, once.
-}
readOne : Grammar -> Field -> String
readOne grammar field =
    readValue grammar field
        ++ (if List.isEmpty field.follows then
                ""

            else
                $" |> Message.followedBy {quoted field.name} [ {listed field.follows} ]"
           )


readValue : Grammar -> Field -> String
readValue grammar field =
    let
        number word =
            $"Message.{word} {quoted field.name} {bytesOf grammar field} {orderOf grammar field}" ++ limits

        limits =
            String.concat (List.map limit field.limits)

        limit found =
            case found of
                Checksum _ _ ->
                    ""

                Is formula ->
                    $" |> Message.exactly {quoted field.name} {inElm identity formula}"

                Range low high ->
                    $" |> Message.range {quoted field.name} ({low}) ({high})"

                OneOf values ->
                    $" |> Message.oneOf {quoted field.name} [ {listed values} ]"
    in
    case field.kind of
        Unsigned _ ->
            number "unsigned"

        Signed _ ->
            number "signed"

        Decimal count ->
            $"Message.digits {quoted field.name} {count}" ++ limits

        DecimalUpTo most ->
            if field.isOptional then
                $"Message.optionalDigits {quoted field.name} {most}"

            else
                $"Message.digitsUpTo {quoted field.name} {most}" ++ limits

        Other name ->
            if bitsOf grammar field.kind == Nothing then
                "read" ++ name

            else if hasRest grammar name then
                number "unsigned" ++ $" |> Message.map {small name}FromInt"

            else
                number "unsigned"
                    ++ $" |> Message.choose {quoted field.name} ({small name}FromInt >> Maybe.map Message.succeed)"


listed : List Int -> String
listed values =
    values |> List.map String.fromInt |> String.join ", "


readField : Grammar -> Field -> String
readField grammar field =
    let
        one =
            readOne grammar field
    in
    case ( field.times, field.size ) of
        ( Once, Just size ) ->
            $"{one} |> Message.sized {quoted field.name} {inElm identity size}"

        ( Once, Nothing ) ->
            one

        ( Repeat count, _ ) ->
            $"{one} |> Message.repeat {quoted field.name} {inElm identity count}"

        ( UntilEnd most, _ ) ->
            $"{one} |> Message.untilEnd {quoted field.name} {most}"


{-| The steps that read a message, one for each field. The last one gives the value.
-}
readParts : Grammar -> Message -> List Part -> List String
readParts grammar message parts =
    case parts of
        [] ->
            shown message
                |> List.map (\field -> $"{field.name} = {field.name}")
                |> String.join ", "
                |> (\fields -> [ $"Message.succeed {{ {fields} }}" ])

        (OneField field) :: (Switch name branches) :: _ ->
            [ readSwitch grammar message field name branches ]

        (Switch _ _) :: rest ->
            readParts grammar message rest

        (OneField field) :: rest ->
            readStep grammar message field rest ++ readParts grammar message rest


{-| The step for one field. `rest` is what follows it. Where a checksum begins, the place is remembered first.
-}
readStep : Grammar -> Message -> Field -> List Part -> List String
readStep grammar message field rest =
    case ( checksumOf field, checksumFrom message field.name ) of
        ( Just ( elm, named ), _ ) ->
            let
                start =
                    List.head named |> Maybe.withDefault ""

                number =
                    $"{quoted field.name} {bytesOf grammar field} {orderOf grammar field}"
            in
            [ $"_ <- Message.checksum {number} {elm} {start}Start" ]

        ( Nothing, found ) ->
            let
                name =
                    if isUsed message field.name rest then
                        field.name

                    else
                        "_"

                read =
                    $"{name} <- {readField grammar field}"
            in
            if found == Nothing then
                [ read ]

            else
                [ $"{field.name}Start <- Message.position", read ]


readSwitch : Grammar -> Message -> Field -> String -> List Branch -> String
readSwitch grammar message field name branches =
    let
        one branch =
            let
                pattern =
                    branch.value |> Maybe.map String.fromInt |> Maybe.withDefault "_"

                made =
                    if keepsNumber branches branch then
                        $"({message.name}{branch.message} {name})"

                    else
                        message.name ++ branch.message
            in
            $"{pattern} ->\n    Just (read{branch.message}{arguments identity branch.given} |> Message.map {made})"

        others =
            if List.any (\branch -> branch.value == Nothing) branches then
                []

            else
                [ "_ ->\n    Nothing" ]
    in
    $"{readField grammar field}\n    |> Message.choose {quoted name}\n"
        ++ $"        (\\{name} ->\n            case {name} of\n"
        ++ String.join "\n\n" (List.map (indented 16) (List.map one branches ++ others))
        ++ "\n        )"


{-| Whether what follows needs this name, or the value that is read has it.
-}
isUsed : Message -> String -> List Part -> Bool
isUsed message name parts =
    let
        usedBy part =
            case part of
                OneField field ->
                    List.concatMap namesIn
                        (List.filterMap identity [ exactly field, field.size, countIn field.times ])

                Switch looked branches ->
                    looked :: List.concatMap namesIn (List.concatMap .given branches)

        countIn times =
            case times of
                Repeat formula ->
                    Just formula

                _ ->
                    Nothing
    in
    List.member name (List.concatMap usedBy parts ++ List.map .name (shown message))



-- WRITERS


writer : Grammar -> Message -> String
writer grammar message =
    let
        body =
            message.body |> Maybe.map (\name -> [ $"({small name} -> Writer)" ]) |> Maybe.withDefault []

        kind =
            signature message (body ++ [ typeName message, "Writer" ])
    in
    $"write{message.name} : {kind}\nwrite{message.name}{parameters message "write"} value =\n"
        ++ indented 4
            ((case switchOf message of
                Nothing ->
                    writeFields grammar message

                Just ( name, branches ) ->
                    writeSwitch grammar message name branches
             )
                ++ (if List.isEmpty message.marks.ends then
                        ""

                    else
                        $"\n    |> Message.writeFramed {marksOf message.marks}"
                   )
            )


{-| A field with the bytes that always stand behind it.
-}
writeOne : Grammar -> Field -> String -> String
writeOne grammar field item =
    if List.isEmpty field.follows then
        writeValue grammar field item

    else
        $"Message.writeAll [ {writeValue grammar field item}, Ok [ {listed field.follows} ] ]"


writeValue : Grammar -> Field -> String -> String
writeValue grammar field item =
    let
        limit found =
            case found of
                Range low high ->
                    Just $"it >= {low} && it <= {high}"

                OneOf values ->
                    Just $"List.member it [ {listed values} ]"

                _ ->
                    Nothing

        limits =
            case field.kind of
                -- `Other 2` would read back as the name of 2.
                Other name ->
                    if hasRest grammar name then
                        [ $"{small name}FromInt it == {item}" ]

                    else
                        []

                _ ->
                    List.filterMap limit field.limits

        isRight =
            if List.isEmpty limits then
                "(always True)"

            else
                $"(\\it -> {String.join " && " limits})"

        number word it =
            $"Message.{word} {quoted field.name} {bytesOf grammar field} {orderOf grammar field} {isRight} {it}"
    in
    case field.kind of
        Unsigned _ ->
            number "writeUnsigned" item

        Signed _ ->
            number "writeSigned" item

        Decimal count ->
            $"Message.writeDigits {quoted field.name} {count} {isRight} {item}"

        DecimalUpTo most ->
            if field.isOptional then
                $"Message.writeOptionalDigits {quoted field.name} {most} {item}"

            else
                $"Message.writeDigitsUpTo {quoted field.name} {most} {isRight} {item}"

        Other name ->
            if bitsOf grammar field.kind == Nothing then
                $"write{name} {item}"

            else
                number "writeUnsigned" $"({small name}ToInt {item})"


writeField : Grammar -> Message -> Field -> String
writeField grammar message field =
    let
        valueOf =
            valueFrom "value" message
    in
    if field.times == Once then
        writeOne grammar field (valueOf field.name)

    else
        $"value.{field.name} |> List.map (\\item -> {writeOne grammar field "item"}) |> Message.writeAll"


{-| What stands for a name in a writer: an input, what is worked out, or a field of the record `from`.
-}
valueFrom : String -> Message -> String -> String
valueFrom from message name =
    if List.member name (inputs message) then
        name

    else
        case ( fieldNamed name message |> Maybe.andThen exactly, countOf message name, sizedBy message name ) of
            ( Just formula, _, _ ) ->
                inElm (valueFrom from message) formula

            ( Nothing, Just list, _ ) ->
                $"(List.length {from}.{list.name})"

            ( Nothing, Nothing, Just more ) ->
                $"(List.length inside + ({more}))"

            ( Nothing, Nothing, Nothing ) ->
                $"{from}.{name}"


{-| A list that is longer or shorter than something else says would not read back.
-}
lengths : Message -> List String
lengths message =
    fieldsOf message
        |> List.filterMap
            (\field ->
                let
                    count =
                        $"(List.length value.{field.name})"

                    check test =
                        Just $"Message.write {quoted field.name} ({count} {test}) {count} []"

                    isTheCount formula =
                        case formula of
                            Named name ->
                                countOf message name == Just field

                            _ ->
                                False
                in
                case field.times of
                    Repeat formula ->
                        if isTheCount formula then
                            Nothing

                        else
                            check $"== {inElm (valueFrom "value" message) formula}"

                    UntilEnd most ->
                        check $"<= {most}"

                    Once ->
                        Nothing
            )


{-| What writes a message without a switch: its fields one after another.
-}
writeFields : Grammar -> Message -> String
writeFields grammar message =
    let
        all =
            allOf (writers grammar message (fieldsOf message) ++ lengths message)

        valueOf =
            valueFrom "value" message
    in
    case List.filter (\field -> field.size /= Nothing) (fieldsOf message) of
        [] ->
            all

        part :: _ ->
            $"{writeOne grammar part (valueOf part.name)}\n"
                ++ $"    |> Message.writeAround {bytesBefore grammar part message}\n"
                ++ $"        (\\inside ->\n{indented 12 all}\n        )"


allOf : List String -> String
allOf parts =
    $"Message.writeAll\n    [ {String.join "\n    , " parts}\n    ]"


bytesBefore : Grammar -> Field -> Message -> Int
bytesBefore grammar part message =
    let
        sum fields =
            case fields of
                field :: rest ->
                    if field == part then
                        0

                    else
                        bytesOf grammar field + sum rest

                [] ->
                    0
    in
    sum (fieldsOf message)


writers : Grammar -> Message -> List Field -> List String
writers grammar message fields =
    let
        one field =
            if field.size == Nothing then
                writeField grammar message field

            else
                "Ok inside"
    in
    case fields of
        [] ->
            []

        field :: rest ->
            case checksumFrom message field.name of
                Nothing ->
                    one field :: writers grammar message rest

                Just ( checksum, elm, named ) ->
                    let
                        covered =
                            fields |> List.take (List.length named) |> List.map one |> String.join "\n    , "

                        start =
                            $"Message.writeChecksum {quoted checksum.name} {bytesOf grammar checksum}"
                                ++ $" {orderOf grammar checksum} {elm}"
                    in
                    $"{start}\n    [ {covered}\n    ]"
                        :: writers grammar message (List.drop (List.length named + 1) fields)


writeSwitch : Grammar -> Message -> String -> List Branch -> String
writeSwitch grammar message name branches =
    distinct branches
        |> List.map (writeBranch grammar message name branches >> indented 4)
        |> String.join "\n\n"
        |> (++) "case value of\n"


writeBranch : Grammar -> Message -> String -> List Branch -> Branch -> String
writeBranch grammar message name branches branch =
    let
        ( same, others ) =
            List.partition (\other -> other.message == branch.message) branches

        numbersOf found =
            listed (List.filterMap .value found)

        isRight =
            if List.any (\other -> other.value == Nothing) same then
                $"not (List.member number [ {numbersOf others} ])"

            else
                $"List.member number [ {numbersOf same} ]"

        ( number, pattern ) =
            if keepsNumber branches branch then
                ( "number", $"{message.name}{branch.message} number" )

            else
                ( listed (List.filterMap .value [ branch ]), message.name ++ branch.message )

        valueOf used =
            if used == name then
                number

            else
                used

        writes =
            fieldNamed name message |> Maybe.map (\field -> writeOne grammar field number) |> Maybe.withDefault ""

        body =
            $"write{branch.message}{arguments valueOf branch.given} body"
    in
    -- Without the first of the three it would read back as another case.
    (if keepsNumber branches branch then
        [ $"Message.write {quoted name} ({isRight}) number []", writes, body ]

     else
        [ writes, body ]
    )
        |> allOf
        |> indented 4
        |> (\all -> $"{pattern} body ->\n{all}")


reply : Message -> List String
reply message =
    case message.reply of
        Just ( name, given ) ->
            [ $"{{-| Reads the reply to this message.\n-}}\nreadReplyTo{message.name} : {message.name} -> Reader {name}\n"
                ++ $"readReplyTo{message.name} asked =\n    read{name}{arguments (valueFrom "asked" message) given}"
            ]

        Nothing ->
            []



-- VALUES WITH NAMES


namedValues : Names -> List String
namedValues found =
    let
        kind =
            found.name

        ( result, known ) =
            if found.rest == Nothing then
                ( "Maybe " ++ kind, "Just " )

            else
                ( kind, "" )

        cases =
            List.map Tuple.second found.values ++ ofRest (\rest -> $"{rest} Int")

        from =
            List.map (\( value, name ) -> $"        {value} ->\n            {known}{name}") found.values
                ++ [ found.rest
                        |> Maybe.map (\rest -> $"        _ ->\n            {rest} number")
                        |> Maybe.withDefault "        _ ->\n            Nothing"
                   ]

        into =
            List.map (\( value, name ) -> $"        {name} ->\n            {value}") found.values
                ++ ofRest (\rest -> $"        {rest} number ->\n            number")

        ofRest make =
            found.rest |> Maybe.map (\rest -> [ make rest ]) |> Maybe.withDefault []
    in
    [ $"type {kind}\n    = {String.join "\n    | " cases}"
    , $"{small kind}FromInt : Int -> {result}\n{small kind}FromInt number =\n    case number of\n"
        ++ String.join "\n\n" from
    , $"{small kind}ToInt : {kind} -> Int\n{small kind}ToInt value =\n    case value of\n" ++ String.join "\n\n" into
    ]
