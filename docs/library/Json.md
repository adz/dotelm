# Json

In the package dotelm/json. To use it: `dotelm install dotelm/json`

Writes the functions that read a type from JSON and write it as JSON.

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

## derive

```elm
derive : Derive.Type -> Result String String
```

## read

```elm
read : Decoder a -> String -> Result String a
```

Reads a value from text with JSON. The error says where the text is wrong, and why.

    text |> Json.read lineFromJson

## write

```elm
write : (a -> Value) -> a -> String
```

## Problem

```elm
type alias Problem =
    { path : List String, message : String }
```

What is wrong at one place. The path of `json.lines[0].count` is `[ "lines", "[0]", "count" ]`.

## readAll

```elm
readAll : Decoder a -> Decoder (List Problem) -> String -> Result (List Problem) a
```

Reads as `read` does, and gives every problem when there is one. It looks for them only then, so good data is not
read twice.

    text |> Json.readAll orderFromJson orderProblems

## shown

```elm
shown : Problem -> String
```

`lines[0].count: count >= 1`

## and

```elm
and : Decoder a -> Decoder (a -> b) -> Decoder b
```

## optional

```elm
optional : String -> Decoder a -> Decoder (Maybe a)
```

Gives `Nothing` when the field is not there or is `null`.

## oneOf

```elm
oneOf : List ( String, a ) -> List ( String, Decoder a ) -> Decoder a
```

Looks at the name first, so that a mistake in the value of a case is told as that.

## checked

```elm
checked : Decoder (Result String a) -> Decoder a
```

Refuses what breaks a rule.

## allOf

```elm
allOf : List (Decoder (List Problem)) -> Decoder (List Problem)
```

## simple

```elm
simple : Decoder a -> Decoder (List Problem)
```

The problem of a value without parts.

## inField

```elm
inField : String -> Decoder (List Problem) -> Decoder (List Problem)
```

## inOptional

```elm
inOptional : String -> Decoder (List Problem) -> Decoder (List Problem)
```

## inNullable

```elm
inNullable : Decoder (List Problem) -> Decoder (List Problem)
```

## inList

```elm
inList : Decoder (List Problem) -> Decoder (List Problem)
```

## inIndex

```elm
inIndex : Int -> Decoder (List Problem) -> Decoder (List Problem)
```

## inDict

```elm
inDict : Decoder (List Problem) -> Decoder (List Problem)
```

## inCase

```elm
inCase : List String -> List ( String, Decoder (List Problem) ) -> Decoder (List Problem)
```

The problems of a type with cases, given the names of those without a value and what looks at the others.

## broken

```elm
broken : List String -> String -> Decoder Bool -> Decoder (List Problem)
```

The problem of a rule that is broken. When what it is about can't be read, that is told at its place already.
