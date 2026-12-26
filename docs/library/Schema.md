# Schema

In the package dotelm/schema. To use it: `dotelm install dotelm/schema`

One description of a type, beside it, that reads the type from JSON and writes it as JSON. The type stays as it is,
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

## Schema

```elm
type alias Schema a =
    Part a a
```

How a type looks as JSON.

## string

```elm
string : Schema String
```

## int

```elm
int : Schema Int
```

## float

```elm
float : Schema Float
```

## bool

```elm
bool : Schema Bool
```

## list

```elm
list : Schema a -> Schema (List a)
```

## dict

```elm
dict : Schema a -> Schema (Dict String a)
```

An object whose names are not known before, such as prices by product.

## nullable

```elm
nullable : Schema a -> Schema (Maybe a)
```

`Nothing` is `null`. For a field that may be left out, use [`optional`](#optional).

## record

```elm
record : make -> Part whole make
```

Starts the schema of a record, with the function that makes one.

## field

```elm
field : String -> (whole -> item) -> Schema item -> Part whole (item -> made) -> Part whole made
```

The next field: its name in the JSON, how to get it from the record, and its schema.

## optional

```elm
optional : String -> (whole -> Maybe item) -> Schema item -> Part whole (Maybe item -> made) -> Part whole made
```

A field that is left out when it is `Nothing`. Reading takes `null` as well. A value of another type is still an
error.

## custom

```elm
custom : match -> Variants match whole
```

Starts the schema of a custom type, with a function that has one `case` for each variant. The compiler finds a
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

## tag

```elm
tag : String -> whole -> Variants (Value -> match) whole -> Variants match whole
```

A variant without a value.

## variant

```elm
variant : String -> (item -> whole) -> Schema item -> Variants ((item -> Value) -> match) whole -> Variants match whole
```

A variant with a value. When it has several, describe them as a record.

## variants

```elm
variants : Variants (whole -> Value) whole -> Schema whole
```

Ends the schema of a custom type.

## checked

```elm
checked : (a -> Result String b) -> (b -> a) -> Schema a -> Schema b
```

A schema for a type that not every value fits. The first function makes one or says what is wrong, and the second
gives back what it was made of. So what comes in as JSON goes through the same rule as everything else.

    percent : Schema Percent
    percent =
        Schema.int |> Schema.checked Percent.fromInt Percent.toInt

## fromJson

```elm
fromJson : Schema a -> String -> Result String a
```

Reads a value from text with JSON. The error says where the text is wrong, and why.

    text |> Schema.fromJson order

## toJson

```elm
toJson : Schema a -> a -> String
```

The value as JSON on one line.

## decoder

```elm
decoder : Part whole made -> Decoder made
```

For use with `Json.Decode`, as with `Http.expectJson`.

## encode

```elm
encode : Schema a -> a -> Value
```

For use with `Json.Encode`, as with `Http.jsonBody`.

## jsonSchema

```elm
jsonSchema : Schema a -> Value
```

The description in the standard form of [JSON Schema](https://json-schema.org), for others who read or write this
JSON. The rules of `checked` are not in it.

## Part

```elm
type Part whole made
```

A schema that still misses fields. `Part Order (String -> Order)` is a schema for an `Order` that needs one more
field, with a `String`.

## Variants

```elm
type Variants match whole
```

The variants of a custom type that have been described so far.
