module Checked exposing (..)

{-| What the checker knows about types, values and names. Declarations are kept by name, in the order of the names.
-}

import Dict exposing (Dict)
import Set exposing (Set)
import Syntax exposing (Associativity, Range)


type alias ModuleId =
    { package : String, name : List String }


type alias GlobalName =
    { home : ModuleId, name : String }


type OriginKey
    = ValueKey GlobalName
    | TypeKey GlobalName
    | OperatorKey GlobalName


{-| What a name in the source stands for. A local one is known by the number of its binding.
-}
type Meaning
    = Local Int
    | Global OriginKey
    | Home ModuleId


{-| A place in the source with a name whose meaning is known. `range` is the name alone, without the module before it.
`isField` is a pattern like `{ name }`, where one word is both a field and a new name.
-}
type alias Mention =
    { range : Range, meaning : Meaning, declares : Bool, isField : Bool }


type Constraint
    = Unconstrained
    | Number
    | Comparable
    | Appendable
    | CompAppend


type alias VariableInfo =
    { id : Int, constraint : Constraint, recordOnly : Bool }


{-| A record's number is the variable for the rest of its fields. `Poison` holds the IDs of the errors that leave a type
unknown.
-}
type Type
    = Variable Int
    | Named GlobalName (List Type)
    | Function Type Type
    | Unit
    | Tuple (List Type)
    | Record (Dict String Type) (Maybe Int)
    | Poison (List String)


type alias Scheme =
    { variables : List VariableInfo, body : Type }


type alias ConstructorInfo =
    { name : GlobalName, index : Int, arguments : List Type, scheme : Scheme }


type TypeShape
    = Union (List ConstructorInfo)
    | Alias Type
    | Opaque
    | Intrinsic


type alias TypeInfo =
    { name : GlobalName
    , parameters : List VariableInfo
    , parameterNames : List String
    , shape : TypeShape
    , rules : List Rule
    , parts : List (List Rule)
    }


{-| Which part of a value has to keep the invariants of a type alias. `Holds` has that name and how many there are.
`Given` is whatever an alias is given for its parameter of that number. `Inside` is a custom type that has such parts;
its `parts` are the rules of what each of its cases holds.
-}
type Rule
    = Holds GlobalName Int
    | Inside GlobalName
    | Given Int
    | InField String Rule
    | InItem Int Rule
    | InArgument Int Rule
    | InInput Rule
    | InOutput Rule


{-| The rules for each argument of a function, and for its result.
-}
type alias Signature =
    { takes : List (List Rule), gives : List Rule }


{-| A record's constructor has its fields in the order of the source.
-}
type ValueKind
    = Definition
    | Constructor GlobalName Int
    | RecordConstructor (List String)
    | External String


type alias ValueInfo =
    { name : GlobalName, scheme : Scheme, kind : ValueKind }


type alias OperatorInfo =
    { name : GlobalName, function : ValueInfo, precedence : Int, associativity : Associativity }


{-| A type's full name in a form that sets and dictionaries can hold.
-}
type alias TypeName =
    ( ( String, List String ), String )


typeName : GlobalName -> TypeName
typeName { home, name } =
    ( ( home.package, home.name ), name )


{-| What a module without errors offers. `referenced` has the types of others that it mentions.
-}
type alias Interface =
    { home : ModuleId
    , values : Dict String ValueInfo
    , types : Dict String TypeInfo
    , operators : Dict String OperatorInfo
    , referenced : Dict TypeName TypeInfo
    , needs : Dict String (List String)
    }


{-| The names a module offers, found without resolving any of them. A type has its number of parameters.
-}
type alias Surface =
    { home : ModuleId, values : Set String, types : Dict String Int, operators : Set String }


{-| A module that another one imports. One with errors has their IDs, and its names when they could be read.
-}
type Dependency
    = Ready Interface
    | Blocked ModuleId (Maybe Surface) (List String)


{-| Joins arguments and a result into a function type.
-}
arrows : List Type -> Type -> Type
arrows arguments result =
    arguments |> List.foldr Function result


{-| Calls a function on each item in turn, handing on what it has gathered.
-}
each : (item -> state -> ( made, state )) -> List item -> state -> ( List made, state )
each step items state =
    eachAfter [] step items state


eachAfter : List made -> (item -> state -> ( made, state )) -> List item -> state -> ( List made, state )
eachAfter before step items state =
    case items of
        [] ->
            ( List.reverse before, state )

        item :: rest ->
            let
                ( one, next ) =
                    step item state
            in
            eachAfter (one :: before) step rest next


{-| The items without repeats, each where it was first.
-}
distinct : List comparable -> List comparable
distinct items =
    items
        |> List.foldl
            (\item found ->
                if List.member item found then
                    found

                else
                    item :: found
            )
            []
        |> List.reverse


aliasKind : Type -> String
aliasKind body =
    case body of
        Record _ _ ->
            "record alias"

        _ ->
            "type alias"


isRecordConstructor : ValueInfo -> Bool
isRecordConstructor value =
    case value.kind of
        RecordConstructor _ ->
            True

        _ ->
            False
