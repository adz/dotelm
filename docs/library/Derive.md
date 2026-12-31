# Derive

In the package dotelm/derive. To use it: `dotelm install dotelm/derive`

What a library sees of a type that says `deriving`.

The module that is named there has a function `derive`. It runs while the project is compiled, and gives the code to add
below the type, or why this type can't have it.

    derive : Derive.Type -> Result String String

The first line of the reason says what stands in the way, such as `a function in the field go of Line`. It comes after
"expected a type that Json can write code for; found". What is below it is the hint: say there what to do.

## Type

```elm
type alias Type =
    { name : String, shape : Shape, rules : List Rule }
```

A type, with the rules that follow `invariant` in it.

## Shape

```elm
type Shape
    = Record (List Field)
    | Cases (List Case)
```

A record has fields, and any other type has cases.

## Field

```elm
type alias Field =
    { name : String, kind : Kind }
```

## Case

```elm
type alias Case =
    { name : String, kinds : List Kind }
```

## Kind

```elm
type Kind
    = Named String (List Kind)
    | Tuple (List Kind)
    | Nested (List Field)
    | Unit
    | Function
```

The type of a field, as it is written: `List Int` is `Named "List" [ Named "Int" [] ]`.

## Rule

```elm
type alias Rule =
    { pattern : String, condition : String }
```

`invariant { count } -> count > 0` has the pattern `{ count }` and the condition `count > 0`.
