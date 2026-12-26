module Flat exposing (..)

{-| Plain methods that hold no functions inside them, for what a program's roots reach. This module has their form,
and `Linking` makes them.
-}

import Checked exposing (GlobalName, ModuleId, Type(..))
import Core exposing (Parameter)
import Dict exposing (Dict)
import Set exposing (Set)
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
finds both. `Marks` makes the rest: a `Change` is an `Update` that writes into the old record when that has no mark.
`Shared` marks a value, `SharedIf` does when that of the local has a mark, and `Sharing` marks what the locals have.
`Impossible` is a mistake of this compiler.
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
    | Change Code (List ( String, Code ))
    | Reuse Int Core.Case (List Code)
    | Shared Code
    | SharedIf Int Code
    | Sharing (List Parameter) Code
    | Part Code Core.Step
    | Apply Code (List Code)
    | Negate Code
    | If Code Code Code
    | Let Parameter Code Code
    | Match Code Core.Tree (List ( List Parameter, Code ))
    | Impossible String


{-| `owner` is the definition it is part of, and `isTop` says whether it is that definition itself. `keys` has the
type variables and open records it is generic in. A `guarded` one may call itself in the end. A `delayed` one is a
value that may be needed while it is being worked out. `Marks` sets `isMarked`, and
`inheriting` to the locals that a match takes out of a value, which get a mark when that has one.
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
    , inheriting : Set Int
    , isMarked : Bool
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

        Change target fields ->
            target :: List.map Tuple.second fields

        Shared target ->
            [ target ]

        SharedIf _ target ->
            [ target ]

        Sharing _ target ->
            [ target ]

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


{-| The same form with other parts, in the order that `children` lists them.
-}
withChildren : List Code -> Op -> Op
withChildren items op =
    let
        named fields =
            List.map2 (\( name, _ ) item -> ( name, item )) fields
    in
    case ( op, items ) of
        ( Call id given _, _ ) ->
            Call id given items

        ( Again _, _ ) ->
            Again items

        ( External view types _, _ ) ->
            External view types items

        ( Case item _, _ ) ->
            Case item items

        ( Reuse local item _, _ ) ->
            Reuse local item items

        ( Tuple _, _ ) ->
            Tuple items

        ( ListOf _, _ ) ->
            ListOf items

        ( Record fields, _ ) ->
            Record (named fields items)

        ( Update _ fields, target :: rest ) ->
            Update target (named fields rest)

        ( Overwrite _ fields, target :: rest ) ->
            Overwrite target (named fields rest)

        ( Change _ fields, target :: rest ) ->
            Change target (named fields rest)

        ( Shared _, [ target ] ) ->
            Shared target

        ( SharedIf local _, [ target ] ) ->
            SharedIf local target

        ( Sharing captures _, [ target ] ) ->
            Sharing captures target

        ( Part _ step, [ target ] ) ->
            Part target step

        ( Apply _ _, head :: rest ) ->
            Apply head rest

        ( Negate _, [ item ] ) ->
            Negate item

        ( If _ _ _, [ condition, yes, no ] ) ->
            If condition yes no

        ( Let parameter _ _, [ value, body ] ) ->
            Let parameter value body

        ( Match _ tree branches, subject :: rest ) ->
            Match subject tree (List.map2 (\( parameters, _ ) body -> ( parameters, body )) branches rest)

        ( _, [] ) ->
            op

        _ ->
            Impossible "code has other parts than it had"


mapChildren : (Code -> Code) -> Code -> Code
mapChildren change code =
    let
        (Code kind site op) =
            code
    in
    case children code of
        [] ->
            code

        items ->
            Code kind site (op |> withChildren (List.map change items))


{-| The code with a change to its own types, but not to those of its parts or of what it calls.
-}
retyped : (Type -> Type) -> Code -> Code
retyped change (Code kind site op) =
    Code (change kind) site <|
        case op of
            External view types items ->
                External view (List.map change types) items

            Let parameter value body ->
                Let (retypedParameter change parameter) value body

            Match subject tree branches ->
                branches
                    |> List.map (Tuple.mapFirst (List.map (retypedParameter change)))
                    |> Match subject (Core.retyped change tree)

            _ ->
                op


retypedParameter : (Type -> Type) -> Parameter -> Parameter
retypedParameter change parameter =
    { parameter | kind = change parameter.kind }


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
