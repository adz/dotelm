# Settings.Start

In the package dotelm/settings. To use it: `dotelm install dotelm/settings`

What the compiler calls when `main` takes a record. A program says only `main : Settings -> Task String ()`.

## Program

```elm
type Program
```

What the compiler calls when `main` takes a record. A program says only `main : Settings -> Task String ()`.

## Values

```elm
type Values
```

## bool

```elm
bool : String -> Values -> Bool
```

## float

```elm
float : String -> Values -> Float
```

## int

```elm
int : String -> Values -> Int
```

## maybeBool

```elm
maybeBool : String -> Values -> Maybe Bool
```

## maybeFloat

```elm
maybeFloat : String -> Values -> Maybe Float
```

## maybeInt

```elm
maybeInt : String -> Values -> Maybe Int
```

## maybeString

```elm
maybeString : String -> Values -> Maybe String
```

## program

```elm
program : List String -> (Values -> program) -> Program
```

Reads the settings with these names and kinds, such as `stopPort : Int`, and runs what is made from them.

## string

```elm
string : String -> Values -> String
```
