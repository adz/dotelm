module Derive exposing (Type, Shape(..), Field, Case, Kind(..), Rule)

{-| What a library sees of a type that says `deriving`.

The module that is named there has a function `derive`. It runs while the project is compiled, and gives the code to add
below the type, or why this type can't have it.

    derive : Derive.Type -> Result String String

The first line of the reason says what stands in the way, such as `a function in the field go of Line`. It comes after
"expected a type that Json can write code for; found". What is below it is the hint: say there what to do.

@docs Type, Shape, Field, Case, Kind, Rule

-}


{-| A type, with the rules that follow `invariant` in it.
-}
type alias Type =
    { name : String, shape : Shape, rules : List Rule }


{-| A record has fields, and any other type has cases.
-}
type Shape
    = Record (List Field)
    | Cases (List Case)


{-| -}
type alias Field =
    { name : String, kind : Kind }


{-| -}
type alias Case =
    { name : String, kinds : List Kind }


{-| The type of a field, as it is written: `List Int` is `Named "List" [ Named "Int" [] ]`.
-}
type Kind
    = Named String (List Kind)
    | Tuple (List Kind)
    | Nested (List Field)
    | Unit
    | Function


{-| `invariant { count } -> count > 0` has the pattern `{ count }` and the condition `count > 0`.
-}
type alias Rule =
    { pattern : String, condition : String }
