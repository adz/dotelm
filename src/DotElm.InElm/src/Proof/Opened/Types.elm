module Proof.Opened.Types exposing
    ( Bound(..)
    , Closure(..)
    , Evaluation
    , Failure
    , Given
    , Goal(..)
    , Library
    , Pending
    , Promise
    , Scope
    , Shape(..)
    , SortsState
    , State
    , Stop
    , Value(..)
    , Work
    , andThen
    , boolType
    , emptySorts
    , fail
    , intType
    , map
    , sameType
    , typeNameOf
    , unique
    )

import Checked exposing (GlobalName, Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Binding, Case, Definition, Expr, Parameter, TypeDefinition)
import Dict exposing (Dict)
import Proof.Model
import Set exposing (Set)


type alias Failure =
    String


type alias Given =
    Dict Int Type


type Value
    = Value { kind : Type, shape : Shape }


type Shape
    = TermShape String
    | CaseShape Case (List Value)
    | NilShape
    | ConsShape Value Value
    | ProductShape (List Value)
    | RecordShape (Dict String Value)
    | FunctionShape Closure


type Closure
    = LambdaClosure Scope (List Parameter) Expr
    | GlobalClosure GlobalName (List Type)
    | ExternalClosure String
    | ConstructorClosure Case
    | PartialClosure Value (List Value)
    | UnknownClosure String


type Bound
    = BoundValue Value
    | GenericBound Scope Binding


type alias Scope =
    { locals : Dict Int Bound
    , given : Given
    }


type alias SortsState =
    { names : Dict String String
    , layouts : Dict String (List ( String, List ( String, String ) ))
    , unknown : List String
    , order : List String
    }


emptySorts : SortsState
emptySorts =
    { names = Dict.empty
    , layouts = Dict.empty
    , unknown = []
    , order = []
    }


type alias Library =
    { definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , opaque : Set TypeName
    , listed : Set TypeName
    , trusted : Set String
    , requires : Dict TypeName (List Expr)
    , walks : Dict TypeName Int
    , recursive : Set TypeName
    , explaining : Maybe Proof.Model.Explaining
    }


type alias Promise =
    { function : GlobalName
    , number : Int
    , requires : List Expr
    , ensures : Expr
    }


type Goal
    = RuleGoal Definition
    | InductiveGoal Definition
    | PromiseGoal Promise


type alias Evaluation =
    { value : Value
    , fine : String
    }


type alias Pending =
    { function : GlobalName
    , given : List Type
    , arguments : List Value
    , result : Value
    , ends : String
    , depth : Int
    , isSmaller : Bool
    , smallerWhen : String
    , isOpened : Bool
    }


type alias State =
    { library : Library
    , proved : List Promise
    , goal : Goal
    , sorts : SortsState
    , lines : List String
    , shared : Dict String String
    , conjuncts : Dict String ( String, String )
    , negations : Dict String String
    , testers : Dict String ( String, Int, Int )
    , ranged : Set String
    , declared : Set String
    , texts : Dict String String
    , instances : Dict String String
    , ending : Dict String Bool
    , calls : Dict String Pending
    , order : List String
    , probed : Set String
    , known : Dict String Bool
    , cases : Dict String Int
    , count : Int
    , work : Int
    , depth : Int
    , nesting : Int
    , smallerCallsOf : Maybe GlobalName
    , openedWhen : String
    }


type alias Stop =
    { reason : Failure
    , state : State
    }


type alias Work value =
    State -> Result Stop ( value, State )


andThen : (first -> Work second) -> Work first -> Work second
andThen next work state =
    case work state of
        Ok ( value, after ) ->
            next value after

        Err stop ->
            Err stop


map : (first -> second) -> Work first -> Work second
map change work state =
    case work state of
        Ok ( value, after ) ->
            Ok ( change value, after )

        Err stop ->
            Err stop


fail : Failure -> State -> Result Stop value
fail reason state =
    Err { reason = reason, state = state }


intType : Type
intType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Int" } []


boolType : Type
boolType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Bool" } []


typeNameOf : GlobalName -> TypeName
typeNameOf =
    typeName


unique : GlobalName -> String
unique name =
    name.home.package :: (name.home.name ++ [ name.name ]) |> String.join "."


sameType : Type -> Type -> Bool
sameType left right =
    Proof.Model.typeKey left == Proof.Model.typeKey right
