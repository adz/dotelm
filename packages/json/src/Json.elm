module Json exposing
    ( derive
    , read, write
    , Problem, readAll, shown
    , and, optional, oneOf, checked
    , allOf, simple, inField, inOptional, inNullable, inList, inIndex, inDict, inCase, broken
    )

{-| Writes the functions that read a type from JSON and write it as JSON.

    type alias Line =
        deriving Json
        invariant { count } -> count >= 1
        { name : String, count : Int }

That makes `lineFromJson : Decoder Line` and `lineToJson : Line -> Value`, and for a type with rules also `lineFrom`,
which takes the fields and gives a `Result String Line`. What breaks a rule is refused while it is read. For
`readAll` it makes `lineProblems : Decoder (List Problem)`.

  - A record is an object with the names of its fields. A field with a `Maybe` can be left out.
  - `Cash` is `"cash"`, and `Card "12"` is `{"card":"12"}`. Several values are a list: `{"split":[1,2]}`.
  - A field with a type of its own needs `deriving Json` for that type too.

@docs derive


# Use

@docs read, write


# Every problem at once

@docs Problem, readAll, shown


# What the written code calls

@docs and, optional, oneOf, checked
@docs allOf, simple, inField, inOptional, inNullable, inList, inIndex, inDict, inCase, broken

-}

import Derive exposing (Kind(..), Shape(..))
import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)


{-| Reads a value from text with JSON. The error says where the text is wrong, and why.

    text |> Json.read lineFromJson

-}
read : Decoder a -> String -> Result String a
read decoder text =
    Decode.decodeString decoder text |> Result.mapError Decode.errorToString


{-| -}
write : (a -> Value) -> a -> String
write toValue value =
    toValue value |> Encode.encode 0


{-| -}
and : Decoder a -> Decoder (a -> b) -> Decoder b
and next =
    Decode.map2 (\value make -> make value) next


{-| Gives `Nothing` when the field is not there or is `null`.
-}
optional : String -> Decoder a -> Decoder (Maybe a)
optional name decoder =
    let
        there given =
            case given of
                Just _ ->
                    Decode.field name (Decode.nullable decoder)

                Nothing ->
                    Decode.succeed Nothing
    in
    Decode.maybe (Decode.field name Decode.value) |> Decode.andThen there


{-| What is wrong at one place. The path of `json.lines[0].count` is `[ "lines", "[0]", "count" ]`.
-}
type alias Problem =
    { path : List String, message : String }


{-| Reads as `read` does, and gives every problem when there is one. It looks for them only then, so good data is not
read twice.

    text |> Json.readAll orderFromJson orderProblems

-}
readAll : Decoder a -> Decoder (List Problem) -> String -> Result (List Problem) a
readAll decoder problems text =
    case Decode.decodeString decoder text of
        Ok found ->
            Ok found

        Err first ->
            case Decode.decodeString problems text of
                Ok ((_ :: _) as found) ->
                    Err found

                _ ->
                    Err [ problemOf first ]


{-| `lines[0].count: count >= 1`
-}
shown : Problem -> String
shown { path, message } =
    let
        step part =
            if String.startsWith "[" part then
                part

            else
                "." ++ part

        place =
            path |> List.map step |> String.concat
    in
    if String.startsWith "." place then
        $"{String.dropLeft 1 place}: {message}"

    else if place == "" then
        message

    else
        $"{place}: {message}"


problemOf : Decode.Error -> Problem
problemOf error =
    case error of
        Decode.Field name inner ->
            under name (problemOf inner)

        Decode.Index index inner ->
            under $"[{index}]" (problemOf inner)

        Decode.OneOf (first :: _) ->
            problemOf first

        Decode.OneOf [] ->
            { path = [], message = "Expecting something else" }

        Decode.Failure message _ ->
            { path = [], message = message }


under : String -> Problem -> Problem
under step problem =
    { problem | path = step :: problem.path }


{-| -}
allOf : List (Decoder (List Problem)) -> Decoder (List Problem)
allOf =
    List.foldr (Decode.map2 (++)) (Decode.succeed [])


{-| The problem of a value without parts.
-}
simple : Decoder a -> Decoder (List Problem)
simple decoder =
    let
        problems given =
            case Decode.decodeValue decoder given of
                Ok _ ->
                    []

                Err error ->
                    [ problemOf error ]
    in
    Decode.value |> Decode.map problems


{-| The problems of a value that is somewhere inside.
-}
problemsIn : String -> Decoder (List Problem) -> Value -> List Problem
problemsIn step problems given =
    case Decode.decodeValue problems given of
        Ok found ->
            found |> List.map (under step)

        Err error ->
            [ under step (problemOf error) ]


{-| -}
inField : String -> Decoder (List Problem) -> Decoder (List Problem)
inField name problems =
    let
        found there =
            case there of
                Just given ->
                    problemsIn name problems given

                Nothing ->
                    [ { path = [ name ], message = "is missing" } ]
    in
    Decode.maybe (Decode.field name Decode.value) |> Decode.map found


{-| -}
inOptional : String -> Decoder (List Problem) -> Decoder (List Problem)
inOptional name problems =
    let
        found there =
            case there of
                Just given ->
                    if Decode.decodeValue (Decode.null ()) given == Ok () then
                        []

                    else
                        problemsIn name problems given

                Nothing ->
                    []
    in
    Decode.maybe (Decode.field name Decode.value) |> Decode.map found


{-| -}
inNullable : Decoder (List Problem) -> Decoder (List Problem)
inNullable problems =
    Decode.nullable problems |> Decode.map (Maybe.withDefault [])


{-| -}
inIndex : Int -> Decoder (List Problem) -> Decoder (List Problem)
inIndex index problems =
    let
        found there =
            case there of
                Just given ->
                    problemsIn $"[{index}]" problems given

                Nothing ->
                    [ { path = [ $"[{index}]" ], message = "is missing" } ]
    in
    Decode.maybe (Decode.index index Decode.value) |> Decode.map found


{-| -}
inList : Decoder (List Problem) -> Decoder (List Problem)
inList problems =
    orElse "a list"
        (Decode.list Decode.value)
        (List.indexedMap (\index given -> problemsIn $"[{index}]" problems given) >> List.concat)


{-| -}
inDict : Decoder (List Problem) -> Decoder (List Problem)
inDict problems =
    orElse "an object"
        (Decode.keyValuePairs Decode.value)
        (List.concatMap (\( name, given ) -> problemsIn name problems given))


orElse : String -> Decoder a -> (a -> List Problem) -> Decoder (List Problem)
orElse kind decoder problems =
    Decode.maybe decoder
        |> Decode.map (Maybe.map problems >> Maybe.withDefault [ { path = [], message = $"Expecting {kind}" } ])


{-| The problems of a type with cases, given the names of those without a value and what looks at the others.
-}
inCase : List String -> List ( String, Decoder (List Problem) ) -> Decoder (List Problem)
inCase plain withValue =
    let
        expected =
            [ { path = [], message = "Expecting one of: " ++ String.join ", " names } ]

        names =
            plain ++ List.map Tuple.first withValue

        named given =
            case given of
                Just name ->
                    Decode.succeed
                        (if List.member name plain then
                            []

                         else
                            expected
                        )

                Nothing ->
                    Decode.maybe (Decode.keyValuePairs Decode.value) |> Decode.map (Maybe.withDefault [] >> object)

        object pairs =
            case pairs of
                [ ( name, given ) ] ->
                    withValue
                        |> List.filter (Tuple.first >> (==) name)
                        |> List.head
                        |> Maybe.map (\( _, problems ) -> problemsIn name problems given)
                        |> Maybe.withDefault expected

                _ ->
                    expected
    in
    Decode.maybe Decode.string |> Decode.andThen named


{-| The problem of a rule that is broken. When what it is about can't be read, that is told at its place already.
-}
broken : List String -> String -> Decoder Bool -> Decoder (List Problem)
broken path message holds =
    let
        found kept =
            if kept == Just False then
                [ { path = path, message = message } ]

            else
                []
    in
    Decode.maybe holds |> Decode.map found


{-| Refuses what breaks a rule.
-}
checked : Decoder (Result String a) -> Decoder a
checked =
    Decode.andThen
        (\made ->
            case made of
                Ok value ->
                    Decode.succeed value

                Err problem ->
                    Decode.fail problem
        )


{-| Looks at the name first, so that a mistake in the value of a case is told as that.
-}
oneOf : List ( String, a ) -> List ( String, Decoder a ) -> Decoder a
oneOf plain withValue =
    let
        expected =
            List.map Tuple.first plain
                ++ List.map Tuple.first withValue
                |> String.join ", "
                |> (++) "Expecting one of: "
                |> Decode.fail

        find name =
            List.filter (Tuple.first >> (==) name) >> List.head >> Maybe.map Tuple.second

        named given =
            case given of
                Just name ->
                    find name plain |> Maybe.map Decode.succeed |> Maybe.withDefault expected

                Nothing ->
                    Decode.keyValuePairs Decode.value |> Decode.andThen object

        object pairs =
            case pairs of
                [ ( name, _ ) ] ->
                    find name withValue |> Maybe.map (Decode.field name) |> Maybe.withDefault expected

                _ ->
                    expected
    in
    Decode.maybe Decode.string |> Decode.andThen named



-- WHILE A PROJECT IS COMPILED


{-| -}
derive : Derive.Type -> Result String String
derive { name, shape, rules } =
    case shape of
        Record fields ->
            ofRecord name fields rules

        Cases cases ->
            if List.isEmpty rules then
                ofCases name cases

            else
                Err $"a rule for {name}, which has cases\nGive the rule to a record that is inside a case."


lower : String -> String
lower name =
    String.toLower (String.left 1 name) ++ String.dropLeft 1 name


quoted : String -> String
quoted text =
    "\"" ++ (text |> String.replace "\\" "\\\\" |> String.replace "\"" "\\\"") ++ "\""


{-| The first reason, or all of them.
-}
every : (item -> Result String answer) -> List item -> Result String (List answer)
every work =
    List.foldr (work >> Result.map2 (::)) (Ok [])


ofRecord : String -> List Derive.Field -> List Derive.Rule -> Result String String
ofRecord name fields rules =
    let
        needs field =
            Result.map3
                (\reader writer type_ ->
                    { name = field.name
                    , type_ = type_
                    , reader = reader
                    , writer = writer
                    , problems = fieldProblems field
                    }
                )
                (fieldReader name field)
                (writing 1 $"it.{field.name}" field.kind)
                (written field.kind)

        parts found =
            (if List.isEmpty rules then
                [ readRecord name name found False ]

             else
                [ making name found rules, readRecord name $"{lower name}From" found True ]
            )
                ++ [ recordProblems name found rules, writeRecord name found ]
                |> String.join "\n\n\n"
    in
    fields
        |> every needs
        |> Result.map
            (\found -> "import Json.Decode\nimport Json.Encode\nimport Json\nimport Dict\n\n\n" ++ parts found)


type alias Ready =
    { name : String, type_ : String, reader : String, writer : String, problems : String }


making : String -> List Ready -> List Derive.Rule -> String
making name fields rules =
    let
        types =
            fields |> List.map (\field -> $"{field.type_} -> ") |> String.concat

        names =
            fields |> List.map (\field -> $" {field.name}") |> String.concat

        record =
            fields |> List.map (\field -> $"{field.name} = {field.name}") |> String.join ", "

        -- A pattern with the names of the fields has them already. Any other name stands for the whole record.
        named rule =
            if String.startsWith "{" rule.pattern then
                []

            else
                [ $"        {rule.pattern} =", "            { " ++ record ++ " }", "" ]

        lets =
            case rules |> List.concatMap named of
                [] ->
                    []

                found ->
                    "    let" :: found ++ [ "    in" ]

        step rule before =
            before
                ++ [ $"    if not ({rule.condition}) then"
                   , $"        Err {quoted (rule.condition |> String.words |> String.join " ")}"
                   , ""
                   , "    else"
                   ]
    in
    [ $"{lower name}From : {types}Result String {name}", $"{lower name}From{names} =" ]
        ++ lets
        ++ List.foldl step [] rules
        ++ [ "        Ok { " ++ record ++ " }" ]
        |> String.join "\n"


readRecord : String -> String -> List Ready -> Bool -> String
readRecord name maker fields hasRules =
    [ $"{lower name}FromJson : Json.Decode.Decoder {name}"
    , $"{lower name}FromJson ="
    , $"    Json.Decode.succeed {maker}"
    ]
        ++ List.map (\field -> $"        |> Json.and ({field.reader})") fields
        ++ (if hasRules then
                [ "        |> Json.checked" ]

            else
                []
           )
        |> String.join "\n"


{-| What looks for every problem, when `...FromJson` has found one.
-}
recordProblems : String -> List Ready -> List Derive.Rule -> String
recordProblems name fields rules =
    let
        record =
            fields |> List.map (\field -> $"{field.name} = {field.name}") |> String.join ", "

        parts pattern =
            pattern |> String.replace "{" "" |> String.replace "}" "" |> String.split "," |> List.map String.trim

        test { pattern, condition } =
            if String.startsWith "{" pattern then
                asked (parts pattern) (parts pattern) condition condition

            else
                "let "
                    ++ pattern
                    ++ " = { "
                    ++ record
                    ++ " } in "
                    ++ condition
                    |> asked [] (List.map .name fields) condition

        -- A rule about one field is told at that field, and any other at the whole record.
        asked about names condition body =
            let
                path =
                    case about of
                        [ only ] ->
                            quoted only

                        _ ->
                            ""

                readers =
                    names
                        |> List.concatMap (\one -> fields |> List.filter (.name >> (==) one))
                        |> List.map (\field -> $" |> Json.and ({field.reader})")
                        |> String.concat

                told =
                    condition |> String.words |> String.join " " |> quoted

                holds =
                    $"Json.Decode.succeed (\\{String.join " " names} -> {body}){readers}"
            in
            $"Json.broken [ {path} ] {told} ({holds})"
    in
    [ $"{lower name}Problems : Json.Decode.Decoder (List Json.Problem)"
    , $"{lower name}Problems ="
    , $"    Json.allOf\n        {longList (List.map .problems fields ++ List.map test rules)}"
    ]
        |> String.join "\n"


fieldProblems : Derive.Field -> String
fieldProblems { name, kind } =
    case kind of
        Named "Maybe" [ item ] ->
            $"Json.inOptional {quoted name} ({problemsFor item})"

        _ ->
            $"Json.inField {quoted name} ({problemsFor kind})"


problemsFor : Kind -> String
problemsFor kind =
    case kind of
        Named "Maybe" [ item ] ->
            $"Json.inNullable ({problemsFor item})"

        Named "List" [ item ] ->
            $"Json.inList ({problemsFor item})"

        Named _ [ Named "String" [], item ] ->
            $"Json.inDict ({problemsFor item})"

        Tuple items ->
            inTurn items

        _ ->
            simpleOr kind
                (\name -> $"Json.simple Json.Decode.{name}")
                (\path name -> $"Json.Decode.lazy (\\_ -> {path}{lower name}Problems)")
                |> Result.withDefault ""


inTurn : List Kind -> String
inTurn kinds =
    kinds
        |> List.indexedMap (\index kind -> $"Json.inIndex {index} ({problemsFor kind})")
        |> String.join ", "
        |> (\parts -> $"Json.allOf [ {parts} ]")


{-| Each item on a line of its own.
-}
longList : List String -> String
longList items =
    if List.isEmpty items then
        "[]"

    else
        "[ " ++ String.join "\n                , " items ++ "\n                ]"


writeRecord : String -> List Ready -> String
writeRecord name fields =
    let
        entry field =
            $"( {quoted field.name}, {field.writer} )"
    in
    [ $"{lower name}ToJson : {name} -> Json.Encode.Value"
    , $"{lower name}ToJson it ="
    , $"    Json.Encode.object\n        {longList (List.map entry fields)}"
    ]
        |> String.join "\n"


ofCases : String -> List Derive.Case -> Result String String
ofCases name cases =
    let
        plain =
            cases
                |> List.filter (.kinds >> List.isEmpty)
                |> List.map (\one -> $"( {quoted (lower one.name)}, {one.name} )")

        plainNames =
            cases |> List.filter (.kinds >> List.isEmpty) |> List.map (.name >> lower >> quoted)

        filled =
            cases |> List.filter (.kinds >> List.isEmpty >> not)

        problems one =
            case one.kinds of
                [ only ] ->
                    $"( {quoted (lower one.name)}, {problemsFor only} )"

                several ->
                    $"( {quoted (lower one.name)}, {inTurn several} )"

        reader one =
            every readerOf one.kinds
                |> Result.mapError (String.replace "WHERE" $"the case {one.name} of {name}")
                |> Result.map
                    (\readers ->
                        case readers of
                            [ only ] ->
                                $"( {quoted (lower one.name)}, Json.Decode.map {one.name} ({only}) )"

                            _ ->
                                readers
                                    |> List.indexedMap
                                        (\index item -> $" |> Json.and (Json.Decode.index {index} ({item}))")
                                    |> String.concat
                                    |> (\steps ->
                                            $"( {quoted (lower one.name)}, Json.Decode.succeed {one.name}{steps} )"
                                       )
                    )

        writer one =
            one.kinds
                |> List.indexedMap (\index item -> writing 1 $"it{index + 1}" item)
                |> every identity
                |> Result.map
                    (\writers ->
                        case writers of
                            [] ->
                                branch one.name $"Json.Encode.string {quoted (lower one.name)}"

                            [ only ] ->
                                branch $"{one.name} it1" $"Json.Encode.object [ ( {quoted (lower one.name)}, {only} ) ]"

                            _ ->
                                let
                                    names =
                                        writers |> List.indexedMap (\index _ -> $" it{index + 1}") |> String.concat

                                    values =
                                        String.join ", " writers
                                in
                                branch (one.name ++ names)
                                    ($"Json.Encode.object [ ( {quoted (lower one.name)}, "
                                        ++ $"Json.Encode.list identity [ {values} ] ) ]"
                                    )
                    )

        branch pattern value =
            $"        {pattern} ->\n            {value}"

        together readers branches =
            [ "import Json.Decode\nimport Json.Encode\nimport Json\nimport Dict\n\n"
            , $"{lower name}FromJson : Json.Decode.Decoder {name}"
            , $"{lower name}FromJson ="
            , "    Json.Decode.lazy \n        (\\_ ->\n            Json.oneOf"
            , $"                {longList plain}\n                {longList readers}\n        )\n\n"
            , $"{lower name}Problems : Json.Decode.Decoder (List Json.Problem)"
            , $"{lower name}Problems ="
            , $"    Json.inCase\n                {longList plainNames}"
            , $"                {longList (List.map problems filled)}\n\n"
            , $"{lower name}ToJson : {name} -> Json.Encode.Value"
            , $"{lower name}ToJson it ="
            , "    case it of"
            , String.join "\n\n" branches
            ]
                |> String.join "\n"
    in
    Result.map2 together
        (cases |> List.filter (.kinds >> List.isEmpty >> not) |> every reader)
        (cases |> every writer)


fieldReader : String -> Derive.Field -> Result String String
fieldReader typeName { name, kind } =
    Result.mapError (String.replace "WHERE" $"the field {name} of {typeName}") <|
        case kind of
            Named "Maybe" [ item ] ->
                readerOf item |> Result.map (\reader -> $"Json.optional {quoted name} ({reader})")

            _ ->
                readerOf kind |> Result.map (\reader -> $"Json.Decode.field {quoted name} ({reader})")


{-| What writes this value. The prover looks into `List.map` and `Maybe.map`, and not into what elm/json does with a
function, so every function is given to one of those.
-}
writing : Int -> String -> Kind -> Result String String
writing depth value kind =
    let
        item =
            $"item{depth}"

        inside build one =
            writing (depth + 1) item one |> Result.map build
    in
    case kind of
        Named "Maybe" [ one ] ->
            one
                |> inside
                    (\text -> $"({value} |> Maybe.map (\\{item} -> {text}) |> Maybe.withDefault Json.Encode.null)")

        Named "List" [ one ] ->
            one |> inside (\text -> $"({value} |> List.map (\\{item} -> {text}) |> Json.Encode.list identity)")

        Named name [ Named "String" [], one ] ->
            if isDict name then
                one
                    |> inside
                        (\text -> $"({value} |> Dict.map (\\_ {item} -> {text}) |> Dict.toList |> Json.Encode.object)")

            else
                Err (unfit kind)

        Tuple [ one, two ] ->
            Result.map2 (\first second -> $"(Json.Encode.list identity [ {first}, {second} ])")
                (writing depth $"(Tuple.first {value})" one)
                (writing depth $"(Tuple.second {value})" two)

        _ ->
            simpleOr kind
                (\name -> $"Json.Encode.{name} {value}")
                (\path name -> $"{path}{lower name}ToJson {value}")


isDict : String -> Bool
isDict name =
    name == "Dict" || name == "Dict.Dict"


{-| Why there is nothing to write for a type, and what to do instead. `WHERE` stands for the field or the case.
-}
unfit : Kind -> String
unfit kind =
    let
        because hint =
            $"`{typeText kind}` in WHERE\n{hint}"
    in
    case kind of
        Named "Char" [] ->
            because "Use a String."

        Named name [ _, _ ] ->
            if isDict name then
                because "The keys in JSON are text. Use a Dict with String keys, or a List of pairs."

            else
                because general

        Named _ _ ->
            because general

        Tuple _ ->
            because "Use a pair, or a record that has a name and the line deriving Json."

        Nested _ ->
            because "Give this record a name, as a type alias with the line deriving Json, and use the name here."

        Unit ->
            because "Take it out, because () says nothing."

        Function ->
            "a function in WHERE\nUse a type of your own that says which function it is, or take it out."


general : String
general =
    "Use a List, a Maybe, a Dict with String keys, a pair, or a type of your own without variables that has the "
        ++ "line deriving Json."


{-| A type as it is written, also one that JSON can't have.
-}
typeText : Kind -> String
typeText kind =
    case kind of
        Named name [] ->
            name

        Named name items ->
            items |> List.map typeInside |> (::) name |> String.join " "

        Tuple items ->
            $"( {items |> List.map typeText |> String.join ", "} )"

        Nested fields ->
            fields
                |> List.map (\field -> $"{field.name} : {typeText field.kind}")
                |> String.join ", "
                |> (\inner -> "{ " ++ inner ++ " }")

        Unit ->
            "()"

        Function ->
            "function"


typeInside : Kind -> String
typeInside kind =
    case kind of
        Named _ (_ :: _) ->
            $"({typeText kind})"

        Function ->
            "(function)"

        _ ->
            typeText kind


readerOf : Kind -> Result String String
readerOf kind =
    let
        around word item =
            readerOf item |> Result.map (\inner -> $"Json.Decode.{word} ({inner})")
    in
    case kind of
        Named "Maybe" [ item ] ->
            around "nullable" item

        Named "List" [ item ] ->
            around "list" item

        Named name [ Named "String" [], item ] ->
            if isDict name then
                around "dict" item

            else
                Err (unfit kind)

        Tuple [ one, two ] ->
            Result.map2
                (\first second ->
                    $"Json.Decode.map2 Tuple.pair (Json.Decode.index 0 ({first})) (Json.Decode.index 1 ({second}))"
                )
                (readerOf one)
                (readerOf two)

        _ ->
            simpleOr kind
                (\name -> $"Json.Decode.{name}")
                (\path name -> $"Json.Decode.lazy (\\_ -> {path}{lower name}FromJson)")


{-| What to write for a type of Elm itself, or for one of the project with the modules before its name.
-}
simpleOr : Kind -> (String -> String) -> (String -> String -> String) -> Result String String
simpleOr kind ownOfElm own =
    case kind of
        Named "Char" [] ->
            Err (unfit kind)

        Named name [] ->
            if List.member name [ "String", "Int", "Float", "Bool" ] then
                Ok (ownOfElm (lower name))

            else
                case String.split "." name |> List.reverse of
                    last :: path ->
                        Ok (own (path |> List.reverse |> List.map (\part -> part ++ ".") |> String.concat) last)

                    [] ->
                        Err "a type without a name"

        _ ->
            Err (unfit kind)


{-| A type as it is written in the source.
-}
written : Kind -> Result String String
written kind =
    case kind of
        Named name [] ->
            Ok name

        Named name items ->
            every written items
                |> Result.map (\found -> found |> List.map (\one -> $"({one})") |> (::) name |> String.join " ")

        Tuple items ->
            every written items |> Result.map (\found -> $"( {String.join ", " found} )")

        _ ->
            Err "a type that can't be written as JSON"
