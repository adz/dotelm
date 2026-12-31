# Code written for a type

A line `deriving` in a type lets a library write code for it, such as the functions that read it from JSON and write it
as JSON. The library's function runs while the project is compiled. Nothing of it is in the finished program.

```elm
type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type Payment =
    deriving Json
    | Cash
    | Card String
```

The line stands right below the `=`, like `invariant`. Several libraries are separated by commas. A type that is exposed
exposes these functions too.

## JSON

`dotelm install dotelm/json` adds the library, and `dotelm install elm/json` what its code is made of. The module needs
`import Json`. For `Line` it writes:

| Function | Type | Remark |
| --- | --- | --- |
| `lineFrom` | `String -> Int -> Result String Line` | only for a type with rules |
| `lineFromJson` | `Decoder Line` | checks the rules before giving a `Line`; bad input is reported at its JSON path |
| `lineToJson` | `Line -> Value` | |

```elm
text |> Json.read Shop.lineFromJson

line |> Json.write Shop.lineToJson
```

| In the type | In JSON |
| --- | --- |
| a record | an object with the names of the fields |
| a field with `Maybe` | can be left out; `Nothing` is written as `null` |
| `Cash` | `"cash"` |
| `Card "12"` | `{"card":"12"}` |
| a case with several values | `{"split":[1,2]}` |
| `List`, `Dict String`, a pair | a list, an object, a list of two |
| a type of its own | that type needs `deriving Json` too; for one in another module, write its name with the module |

A type can also have these functions written by hand, for example when its JSON looks different. The code for a type that
contains it needs all three:

```elm
type alias Day =
    { number : Int }


dayFromJson : Decoder Day
dayFromJson =
    Decode.map Day Decode.int


dayProblems : Decoder (List Json.Problem)
dayProblems =
    Json.simple dayFromJson


dayToJson : Day -> Value
dayToJson { number } =
    Encode.int number
```

## Every problem at once

`Json.read` stops at the first problem. For a form, or for another program that sends you data, `Json.readAll` finds all:

```elm
case Json.readAll orderFromJson orderProblems text of
    Ok order ->
        accept order

    Err problems ->
        problems |> List.map Json.shown |> refuse
```

```text
id: Expecting an INT
lines[0].count: count >= 1
lines[2].name: is missing
```

- `orderProblems` is written by `deriving Json`, beside `orderFromJson`.
- A `Problem` has a `path`, such as `[ "lines", "[0]", "count" ]`, and a `message`.
- A rule about one field is told at that field, and any other rule at the whole record.
- Right data is read once. Only when that fails is it read again to find the rest.

## See the code

`dotelm derived Line` shows what was written, laid out like any other code. `dotelm derived` shows it for all types.

## Write a library

A module with a function `derive` can be named in the line, in a package or in the project itself:

```elm
module Names exposing (derive)

import Derive


derive : Derive.Type -> Result String String
derive { name, shape } =
    case shape of
        Derive.Record fields ->
            [ $"names{name} : List String"
            , $"names{name} ="
            , "    [ " ++ (fields |> List.map (\field -> $"\"{field.name}\"") |> String.join ", ") ++ " ]"
            ]
                |> String.join "\n"
                |> Ok

        Derive.Cases _ ->
            Err $"{name}, which has cases\nOnly a record has names of fields: take the line out."
```

- `dotelm docs Derive` describes what it is given: the name, the fields or cases, and the rules.
- What it gives is the text of ordinary declarations. They can import modules, whose names the whole module then has.
- `Err` with a reason is told at the word in the line. What stands below its first line is the hint, which says what to
  do.

What a library writes is checked and proved like code written by hand. A library that forgets a rule makes a program that
is refused, and never one that is wrong. A mistake in the written code is told at the line `deriving`, with the line of
the code that it is in.

| It can't yet, or never | Because |
| --- | --- |
| have effects, such as reading a file | the same type always gives the same code |
| run without end | it has a limit of steps |
| write code for a type with variables, such as `Page item` | not built yet |
| use `sin`, `logBase` and their like, or `List.map3` to `List.map5` | not built yet |
