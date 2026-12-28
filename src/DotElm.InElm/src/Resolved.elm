module Resolved exposing (..)

{-| Definitions in which every name has one meaning. `t` is what is known of the type of each part.
-}

import Checked exposing (GlobalName, Scheme, Signature, ValueInfo)
import Dict exposing (Dict)
import Syntax exposing (Associativity, ConditionKind, Located, Name, Range, TypeSyntax)


{-| A local one is known by the number of its binding, and a broken one by its errors. A gap is where the program has
`_`, with the names that could stand there.
-}
type Reference
    = Local Int
    | Global ValueInfo
    | Broken (List String)
    | Gap (List ( String, Reference ))


type alias Operator =
    { name : GlobalName, function : Reference, precedence : Int, associativity : Associativity }


type alias Binder =
    { id : Int, name : String, range : Range, global : Maybe GlobalName }


{-| A number is kept as it was written, because an Int can be too small for it.
-}
type Literal
    = Number String
    | Text String
    | Character String


type Pattern t
    = Pattern Int Range t (PatternForm t)


type PatternForm t
    = BindPattern Binder
    | WildcardPattern
    | LiteralPattern Literal
    | ConstructorPattern ValueInfo (List (Pattern t))
    | UnitPattern
    | TuplePattern (List (Pattern t))
    | NilPattern
    | ConsPattern (Pattern t) (Pattern t)
    | RecordPattern (List ( String, Binder ))
    | AliasPattern (Pattern t) Binder
    | BrokenPattern (List String)


type Expr t
    = Expr Int Range t (Form t)


type Form t
    = Value Reference
    | Literal Literal
    | TextWith Shown (List (Expr t))
    | Unit
    | Tuple (List (Expr t))
    | ListOf (List (Expr t))
    | Record (List ( Name, Expr t ))
    | Update Reference (List ( Name, Expr t ))
    | Access (Expr t) Name
    | Accessor Name
    | Apply (Expr t) (List (Expr t))
    | Infix Operator (Expr t) (Expr t)
    | Negate (Expr t)
    | If (Expr t) (Expr t) (Expr t)
    | Lambda (List (Pattern t)) (Expr t)
    | Let (List (Group t)) (Expr t)
    | Case (Expr t) (List ( Pattern t, Expr t ))
    | Then (Chosen t) (Expr t) (Expr t)


{-| The function that puts a step before the rest of a `do`, which is a function of what the step gives. The type of the
step says which one it is, and `own` is the one of this module. A plain step has no name, and so must give `()`.
-}
type alias Chosen t =
    { own : Maybe Reference, function : Expr t, isPlain : Bool }


{-| What turns a value in a text into text, and joins two texts. A text itself needs nothing.
-}
type alias Shown =
    { int : Reference, float : Reference, char : Reference, join : Reference }


type Head t
    = Function Binder (List (Pattern t))
    | Destructure (Pattern t)


{-| `names` says what each of the annotation's variables is called, by its number.
-}
type Binding t
    = Binding
        { id : Int
        , range : Range
        , head : Head t
        , body : Expr t
        , annotation : Maybe Scheme
        , names : Dict Int String
        , problems : List String
        , written : Maybe (Located TypeSyntax)
        , rules : Signature
        , conditions : List (Condition t)
        }


{-| `result` is what an `ensures` calls the result.
-}
type Condition t
    = Condition { kind : ConditionKind, range : Range, body : Expr t, result : Maybe Binder }


type Group t
    = Group { recursive : Bool, bindings : List (Binding t) }
