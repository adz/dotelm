module Json exposing
    ( derive
    , read, write
    , and, optional, oneOf, checked
    )

{-| Writes the functions that read a type from JSON and write it as JSON.

    type alias Line =
        deriving Json
        invariant { count } -> count >= 1
        { name : String, count : Int }

That makes `lineFromJson : Decoder Line` and `lineToJson : Line -> Value`, and for a type with rules also `lineFrom`,
which takes the fields and gives a `Result String Line`. What breaks a rule is refused while it is read.

  - A record is an object with the names of its fields. A field with a `Maybe` can be left out.
  - `Cash` is `"cash"`, and `Card "12"` is `{"card":"12"}`. Several values are a list: `{"split":[1,2]}`.
  - A field with a type of its own needs `deriving Json` for that type too.

@docs derive


# Use

@docs read, write


# What the written code calls

@docs and, optional, oneOf, checked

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
                Err $"{name} has cases and a rule, and only a record can have both"


lower : String -> String
lower name =
    String.toLower (String.left 1 name) ++ String.dropLeft 1 name


quoted : String -> String
quoted text =
    "\"" ++ (text |> String.replace "\\" "\\\\" |> String.replace "\"" "\\\"") ++ "\""


{-| The first reason, or all of them.
-}
all : (item -> Result String answer) -> List item -> Result String (List answer)
all work =
    List.foldr (work >> Result.map2 (::)) (Ok [])


ofRecord : String -> List Derive.Field -> List Derive.Rule -> Result String String
ofRecord name fields rules =
    let
        needs field =
            Result.map3
                (\reader writer type_ -> { name = field.name, type_ = type_, reader = reader, writer = writer })
                (fieldReader field)
                (writing 1 $"it.{field.name}" field.kind)
                (written field.kind)

        parts found =
            (if List.isEmpty rules then
                [ readRecord name name found False ]

             else
                [ making name found rules, readRecord name $"{lower name}From" found True ]
            )
                ++ [ writeRecord name found ]
                |> String.join "\n\n\n"
    in
    fields
        |> all needs
        |> Result.map
            (\found -> "import Json.Decode\nimport Json.Encode\nimport Json\nimport Dict\n\n\n" ++ parts found)


type alias Ready =
    { name : String, type_ : String, reader : String, writer : String }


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

        reader one =
            all readerOf one.kinds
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
                |> all identity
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
            , $"{lower name}ToJson : {name} -> Json.Encode.Value"
            , $"{lower name}ToJson it ="
            , "    case it of"
            , String.join "\n\n" branches
            ]
                |> String.join "\n"
    in
    Result.map2 together
        (cases |> List.filter (.kinds >> List.isEmpty >> not) |> all reader)
        (cases |> all writer)


fieldReader : Derive.Field -> Result String String
fieldReader { name, kind } =
    Result.mapError (\reason -> $"the field {name} has {reason}") <|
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
                Err hasTypes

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


hasTypes : String
hasTypes =
    "a type that has other types in it, which JSON can't be written for"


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
                Err hasTypes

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
simpleOr kind simple own =
    case kind of
        Named name [] ->
            if List.member name [ "String", "Int", "Float", "Bool" ] then
                Ok (simple (lower name))

            else
                case String.split "." name |> List.reverse of
                    last :: path ->
                        Ok (own (path |> List.reverse |> List.map (\part -> part ++ ".") |> String.concat) last)

                    [] ->
                        Err "a type without a name"

        Named _ _ ->
            Err hasTypes

        Tuple _ ->
            Err "a tuple of three"

        Nested _ ->
            Err "a record without a name of its own"

        Unit ->
            Err "the type ()"

        Function ->
            Err "a function, which can't be written as JSON"


{-| A type as it is written in the source.
-}
written : Kind -> Result String String
written kind =
    case kind of
        Named name [] ->
            Ok name

        Named name items ->
            all written items
                |> Result.map (\found -> found |> List.map (\one -> $"({one})") |> (::) name |> String.join " ")

        Tuple items ->
            all written items |> Result.map (\found -> $"( {String.join ", " found} )")

        _ ->
            Err "a type that can't be written as JSON"
