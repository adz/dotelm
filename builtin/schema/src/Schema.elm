module Schema exposing
    ( Schema, string, int, float, bool
    , list, dict, nullable
    , record, field, optional
    , custom, tag, variant, variants
    , checked
    , fromJson, toJson, decoder, encode, jsonSchema
    , Part, Variants
    )

{-| One description of a type, beside it, that reads the type from JSON and writes it as JSON. The type stays as it is,
and the names in the JSON can differ from its own.

    type alias Order =
        { id : Int, customer : String, note : Maybe String }

    order : Schema Order
    order =
        Schema.record Order
            |> Schema.field "id" .id Schema.int
            |> Schema.field "customer" .customer Schema.string
            |> Schema.optional "note" .note Schema.string

The fields come in the order of the record. A field that is left out or has another type is an error of the compiler.
Two fields of the same type that are swapped are not, so test that a value is the same after writing and reading it.

@docs Schema, string, int, float, bool


# Collections

@docs list, dict, nullable


# Records

@docs record, field, optional


# Custom types

@docs custom, tag, variant, variants


# Values with rules

@docs checked


# Use

@docs fromJson, toJson, decoder, encode, jsonSchema


# Types in messages of the compiler

@docs Part, Variants

-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)


{-| How a type looks as JSON.
-}
type alias Schema a =
    Part a a


{-| A schema that still misses fields. `Part Order (String -> Order)` is a schema for an `Order` that needs one more
field, with a `String`.
-}
type Part whole made
    = Part
        { decoder : Decoder made
        , write : Write whole
        , shape : Shape
        }


type Write whole
    = Whole (whole -> Value)
    | Fields (List (whole -> Maybe ( String, Value )))


type Shape
    = Named String
    | Items Shape
    | Values Shape
    | OrNull Shape
    | Object (List { name : String, isNeeded : Bool, shape : Shape })
    | OneOf (List Shape)
    | Exactly String


simple : String -> Decoder a -> (a -> Value) -> Schema a
simple name read write =
    Part { decoder = read, write = Whole write, shape = Named name }


{-| -}
string : Schema String
string =
    simple "string" Decode.string Encode.string


{-| -}
int : Schema Int
int =
    simple "integer" Decode.int Encode.int


{-| -}
float : Schema Float
float =
    simple "number" Decode.float Encode.float


{-| -}
bool : Schema Bool
bool =
    simple "boolean" Decode.bool Encode.bool


{-| -}
list : Schema a -> Schema (List a)
list item =
    Part
        { decoder = Decode.list (decoder item)
        , write = Whole (Encode.list (encode item))
        , shape = Items (shapeOf item)
        }


{-| An object whose names are not known before, such as prices by product.
-}
dict : Schema a -> Schema (Dict String a)
dict item =
    Part
        { decoder = Decode.dict (decoder item)
        , write = Whole (Encode.dict identity (encode item))
        , shape = Values (shapeOf item)
        }


{-| `Nothing` is `null`. For a field that may be left out, use [`optional`](#optional).
-}
nullable : Schema a -> Schema (Maybe a)
nullable item =
    Part
        { decoder = orNull (decoder item)
        , write = Whole (Maybe.map (encode item) >> Maybe.withDefault Encode.null)
        , shape = OrNull (shapeOf item)
        }


{-| `Decode.nullable` tells of a wrong value twice, once for each way that it tried.
-}
orNull : Decoder a -> Decoder (Maybe a)
orNull item =
    let
        read given =
            case given of
                Just () ->
                    Decode.succeed Nothing

                Nothing ->
                    Decode.map Just item
    in
    Decode.maybe (Decode.null ()) |> Decode.andThen read



-- RECORDS


{-| Starts the schema of a record, with the function that makes one.
-}
record : make -> Part whole make
record make =
    Part { decoder = Decode.succeed make, write = Fields [], shape = Object [] }


{-| The next field: its name in the JSON, how to get it from the record, and its schema.
-}
field : String -> (whole -> item) -> Schema item -> Part whole (item -> made) -> Part whole made
field name get item =
    withField
        { name = name, isNeeded = True, shape = shapeOf item }
        (Decode.field name (decoder item))
        (\whole -> Just ( name, encode item (get whole) ))


{-| A field that is left out when it is `Nothing`. Reading takes `null` as well. A value of another type is still an
error.
-}
optional : String -> (whole -> Maybe item) -> Schema item -> Part whole (Maybe item -> made) -> Part whole made
optional name get item =
    let
        read given =
            case given of
                Just _ ->
                    Decode.field name (orNull (decoder item))

                Nothing ->
                    Decode.succeed Nothing
    in
    withField
        { name = name, isNeeded = False, shape = OrNull (shapeOf item) }
        (Decode.maybe (Decode.field name Decode.value) |> Decode.andThen read)
        (\whole -> get whole |> Maybe.map (\value -> ( name, encode item value )))


withField :
    { name : String, isNeeded : Bool, shape : Shape }
    -> Decoder item
    -> (whole -> Maybe ( String, Value ))
    -> Part whole (item -> made)
    -> Part whole made
withField one read write (Part before) =
    Part
        { decoder = Decode.map2 (\make value -> make value) before.decoder read
        , write =
            case before.write of
                Fields fields ->
                    Fields (fields ++ [ write ])

                -- Only `record` starts something that takes fields.
                Whole _ ->
                    Fields [ write ]
        , shape =
            case before.shape of
                Object fields ->
                    Object (fields ++ [ one ])

                _ ->
                    Object [ one ]
        }



-- CUSTOM TYPES


{-| The variants of a custom type that have been described so far.
-}
type Variants match whole
    = Variants
        { match : match
        , readers : List ( String, Reader whole )
        , shapes : List Shape
        }


type Reader whole
    = Alone whole
    | With (Decoder whole)


{-| Starts the schema of a custom type, with a function that has one `case` for each variant. The compiler finds a
variant that is missing there.

    type Payment
        = Cash
        | Card String

    payment : Schema Payment
    payment =
        Schema.custom
            (\cash card value ->
                case value of
                    Cash ->
                        cash

                    Card number ->
                        card number
            )
            |> Schema.tag "cash" Cash
            |> Schema.variant "card" Card Schema.string
            |> Schema.variants

`Cash` is `"cash"` in JSON, and `Card "12"` is `{"card":"12"}`.

-}
custom : match -> Variants match whole
custom match =
    Variants { match = match, readers = [], shapes = [] }


{-| A variant without a value.
-}
tag : String -> whole -> Variants (Value -> match) whole -> Variants match whole
tag name value (Variants before) =
    Variants
        { match = before.match (Encode.string name)
        , readers = ( name, Alone value ) :: before.readers
        , shapes = Exactly name :: before.shapes
        }


{-| A variant with a value. When it has several, describe them as a record.
-}
variant : String -> (item -> whole) -> Schema item -> Variants ((item -> Value) -> match) whole -> Variants match whole
variant name make item (Variants before) =
    Variants
        { match = before.match (\value -> Encode.object [ ( name, encode item value ) ])
        , readers = ( name, With (Decode.field name (decoder item) |> Decode.map make) ) :: before.readers
        , shapes = Object [ { name = name, isNeeded = True, shape = shapeOf item } ] :: before.shapes
        }


{-| Ends the schema of a custom type.
-}
variants : Variants (whole -> Value) whole -> Schema whole
variants (Variants all) =
    Part
        { decoder = oneOf (List.reverse all.readers)
        , write = Whole all.match
        , shape = OneOf (List.reverse all.shapes)
        }


{-| Looks at the name first, so that a mistake in the value of a variant is told as that.
-}
oneOf : List ( String, Reader whole ) -> Decoder whole
oneOf readers =
    let
        expected =
            Decode.fail ("Expecting one of: " ++ String.join ", " (List.map Tuple.first readers))

        find name =
            readers |> List.filter (Tuple.first >> (==) name) |> List.head |> Maybe.map Tuple.second

        named given =
            case given of
                Just name ->
                    case find name of
                        Just (Alone value) ->
                            Decode.succeed value

                        _ ->
                            expected

                Nothing ->
                    Decode.keyValuePairs Decode.value |> Decode.andThen withValue

        withValue pairs =
            case pairs of
                [ ( name, _ ) ] ->
                    case find name of
                        Just (With read) ->
                            read

                        _ ->
                            expected

                _ ->
                    expected
    in
    Decode.maybe Decode.string |> Decode.andThen named



-- RULES


{-| A schema for a type that not every value fits. The first function makes one or says what is wrong, and the second
gives back what it was made of. So what comes in as JSON goes through the same rule as everything else.

    percent : Schema Percent
    percent =
        Schema.int |> Schema.checked Percent.fromInt Percent.toInt

-}
checked : (a -> Result String b) -> (b -> a) -> Schema a -> Schema b
checked make back ((Part { shape }) as from) =
    let
        read value =
            case make value of
                Ok made ->
                    Decode.succeed made

                Err problem ->
                    Decode.fail problem
    in
    Part
        { decoder = decoder from |> Decode.andThen read
        , write = Whole (back >> encode from)
        , shape = shape
        }



-- USE


{-| Reads a value from text with JSON. The error says where the text is wrong, and why.

    text |> Schema.fromJson order

-}
fromJson : Schema a -> String -> Result String a
fromJson schema text =
    Decode.decodeString (decoder schema) text |> Result.mapError Decode.errorToString


{-| The value as JSON on one line.
-}
toJson : Schema a -> a -> String
toJson schema value =
    encode schema value |> Encode.encode 0


{-| For use with `Json.Decode`, as with `Http.expectJson`.
-}
decoder : Part whole made -> Decoder made
decoder (Part schema) =
    schema.decoder


{-| For use with `Json.Encode`, as with `Http.jsonBody`.
-}
encode : Schema a -> a -> Value
encode (Part schema) value =
    case schema.write of
        Whole write ->
            write value

        Fields fields ->
            fields |> List.filterMap (\write -> write value) |> Encode.object


{-| The description in the standard form of [JSON Schema](https://json-schema.org), for others who read or write this
JSON. The rules of `checked` are not in it.
-}
jsonSchema : Schema a -> Value
jsonSchema schema =
    ( "$schema", Encode.string "https://json-schema.org/draft/2020-12/schema" )
        :: described (shapeOf schema)
        |> Encode.object


shapeOf : Part whole made -> Shape
shapeOf (Part schema) =
    schema.shape


described : Shape -> List ( String, Value )
described shape =
    let
        kind name =
            ( "type", Encode.string name )

        inner =
            described >> Encode.object
    in
    case shape of
        Named name ->
            [ kind name ]

        Items item ->
            [ kind "array", ( "items", inner item ) ]

        Values item ->
            [ kind "object", ( "additionalProperties", inner item ) ]

        OrNull item ->
            [ ( "anyOf", Encode.list inner [ item, Named "null" ] ) ]

        Object fields ->
            [ kind "object"
            , ( "properties", fields |> List.map (\one -> ( one.name, inner one.shape )) |> Encode.object )
            , ( "required", fields |> List.filter .isNeeded |> List.map .name |> Encode.list Encode.string )
            ]

        OneOf shapes ->
            [ ( "oneOf", Encode.list inner shapes ) ]

        Exactly name ->
            [ ( "const", Encode.string name ) ]
