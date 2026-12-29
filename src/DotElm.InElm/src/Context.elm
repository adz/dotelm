module Context exposing (Context, Damage, Language, PayloadPolicy, PortRule, damaged)

{-| Everything about a module's surroundings that decides what its names mean.
-}

import Checked exposing (..)
import Dict exposing (Dict)
import Parsing
import Reports exposing (Diagnostic, Related)
import Set exposing (Set)
import Syntax exposing (Import)


{-| `problems` were found before names were looked up. `visible` has the modules a source may import, by their real
names, and `defaults` what every module imports. `primitives` has the language's own types. `added` has values that the
library catalog gives this module. `kernelViews` has what a definition may use from the kernel: first the definition,
then the kernel name. With `lastCounts`, naming a type or an operator in an import replaces what the name meant, as in
the official compiler. With `asksLines`, a missing signature is told.
`origins` says where other modules declare their values. `headers` has types
that no source declares, and `hidden` the modules whose types may not be in what this one exposes.
-}
type alias Context =
    { home : ModuleId
    , path : String
    , problems : List Diagnostic
    , damage : List ( Damage, List String )
    , visible : Dict (List String) ModuleId
    , dependencies : Dict ( String, List String ) Dependency
    , origins : Dict ( String, List String ) (Dict String Related)
    , defaults : List Import
    , language : Language
    , headers : Dict TypeName TypeInfo
    , hidden : Set ( String, List String )
    , primitives : Dict String TypeInfo
    , added : Dict String ValueInfo
    , kernelViews : Dict String (Dict (List String) ValueInfo)
    , allowOperators : Bool
    , allowKernel : Bool
    , allowPorts : Bool
    , allowForeign : Bool
    , lastCounts : Bool
    , asksLines : Bool
    , portRules : List PortRule
    , portPayload : PayloadPolicy
    }


{-| What the language's own types are called in full.
-}
type alias Language =
    { int : GlobalName
    , float : GlobalName
    , bool : GlobalName
    , char : GlobalName
    , string : GlobalName
    , list : GlobalName
    }


type alias Damage =
    Parsing.Damage


{-| The shape of a port's type, and which of its variables are for what it carries and for its message.
-}
type alias PortRule =
    { shape : Scheme, payload : Int, message : Int }


type alias PayloadPolicy =
    { atoms : List GlobalName, containers : List GlobalName, unit : Bool, tuples : Bool, records : Bool }


{-| The errors in parts of the source that could not be read, for the parts that `matters` picks.
-}
damaged : (Damage -> Bool) -> Context -> List String
damaged matters context =
    case context.damage of
        [] ->
            []

        parts ->
            parts
                |> List.filter (\( damage, _ ) -> matters damage)
                |> List.concatMap Tuple.second
                |> distinct
