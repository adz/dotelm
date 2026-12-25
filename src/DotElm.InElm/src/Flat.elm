module Flat exposing (..)

{-| Plain methods that hold no functions inside them, for what a program's roots reach. This module has their form,
and `Linking` makes them.
-}

import Checked exposing (GlobalName, ModuleId, Type(..))
import Core exposing (Parameter)
import Dict exposing (Dict)
import Types


{-| Types for the variables of what is called. Variables that belong to a function around it stay as they are.
-}
type alias Given =
    Dict Int Type


{-| Its type, its site and what it does.
-}
type Code
    = Code Type Int Op


{-| A method is known by its number. What it captures is passed by the captured names, so a call has only the
arguments that are written. `Again` starts the method over with other arguments. `Overwrite` is an `Update` that
may write into the old record, and `Reuse` a `Case` that may write into the value that a local has. `InPlace`
finds both. `Impossible` is a mistake of this compiler.
-}
type Op
    = Constant Core.Constant
    | Local Int
    | Value Int Given
    | Call Int Given (List Code)
    | Closure Int Given
    | Again (List Code)
    | External String (List Type) (List Code)
    | Case Core.Case (List Code)
    | Tuple (List Code)
    | ListOf (List Code)
    | Record (List ( String, Code ))
    | Update Code (List ( String, Code ))
    | Overwrite Code (List ( String, Code ))
    | Reuse Int Core.Case (List Code)
    | Part Code Core.Step
    | Apply Code (List Code)
    | Negate Code
    | If Code Code Code
    | Let Parameter Code Code
    | Match Code Core.Tree (List ( List Parameter, Code ))
    | Impossible String


{-| `owner` is the definition it is part of, and `isTop` says whether it is that definition itself. `keys` has the
type variables and open records it is generic in. A `guarded` one may call itself in the end. A `delayed` one is a
value that may be needed while it is being worked out.
-}
type alias Method =
    { id : Int
    , home : ModuleId
    , name : String
    , owner : String
    , isTop : Bool
    , parameters : List Parameter
    , result : Type
    , body : Code
    , captures : List Parameter
    , keys : List Type
    , guarded : Bool
    , delayed : Bool
    }


{-| The parts that code is directly made of, in the order they are worked out.
-}
children : Code -> List Code
children (Code _ _ op) =
    case op of
        Call _ _ items ->
            items

        Again items ->
            items

        External _ _ items ->
            items

        Case _ items ->
            items

        Reuse _ _ items ->
            items

        Tuple items ->
            items

        ListOf items ->
            items

        Record fields ->
            fields |> List.map Tuple.second

        Update target fields ->
            target :: List.map Tuple.second fields

        Overwrite target fields ->
            target :: List.map Tuple.second fields

        Part target _ ->
            [ target ]

        Apply head items ->
            head :: items

        Negate item ->
            [ item ]

        If condition yes no ->
            [ condition, yes, no ]

        Let _ value body ->
            [ value, body ]

        Match subject _ branches ->
            subject :: List.map Tuple.second branches

        _ ->
            []


{-| Goes through code and all its parts, each before its own parts.
-}
fold : (Code -> state -> state) -> Code -> state -> state
fold visit code state =
    children code |> List.foldl (fold visit) (visit code state)


substitute : Given -> Type -> Type
substitute given kind =
    if Dict.isEmpty given then
        kind

    else
        kind |> Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Variable id))
