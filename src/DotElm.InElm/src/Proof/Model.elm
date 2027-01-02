module Proof.Model exposing (..)

{-| What the parts of the prover tell one another.

Names are keys as `Checked.typeName` writes them, which can be compared.

-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Case, Condition, Definition, Expr, Module, TypeDefinition)
import Dict exposing (Dict)
import Set exposing (Set)
import Syntax exposing (Range(..))


{-| Finite data that stands for every value of a type, or for a sample of them. `Slot`s are the numbers and bits that a
question or a sample fills in.
-}
type alias Shape =
    { kind : Type, form : Form }


type Form
    = WholeSlot Int
    | TextSlot Int
    | BitSlot Int
    | UnitShape
    | TupleShape (List Shape)
    | RecordShape (List ( String, Shape ))
    | CaseShape Case (List Type) (List Shape)
    | NilShape
    | ConsShape Shape Shape
    | SelectShape Int Shape Shape
    | PickShape Int (List Shape)
    | CallShape GlobalName (List Shape) {- Arguments, what it gives for one of them, and what it gives for the others. -}
    | FunctionShape (List Shape) Shape Shape


{-| `bits` says of every slot whether it is a bit; the others are whole numbers. A bounded plan leaves out some values
of
the types, such as long lists. `sizes` has how many values each `PickShape` slot chooses from.
-}
type alias Plan =
    { arguments : List Shape, bits : List Bool, isBounded : Bool, sizes : List Int }


type Reason
    = TermBudget Int Int
    | SolverTimeout
    | SolverUndecided
    | FunctionModelUnconfirmed
    | Unsupported String
    | SolverFailure String
    | ProverBug String


type Outcome
    = Valid {- The value of every slot, in decimal; a bit is 0 or 1. -}
    | Counterexample (List String) (Maybe ForeignExample) {- Still needs a run, unless it depends on a .NET result. -}
    | Doubtful (List String) GlobalName Int Reason {- In this definition, at this site. -}
    | Incomplete GlobalName Int Reason


type alias ForeignExample =
    { inputs : List String
    , calls : List { name : String, arguments : List String, result : String }
    , omitsCalls : Bool
    }


type Verdict
    = Proved
    | Refuted
    | Refused
    | Unknown


type alias Place =
    { home : ModuleId, range : Range }


type alias Answer =
    { property : GlobalName
    , verdict : Verdict

    -- As the user sees it.
    , counterexample : Maybe String

    -- Where the user sees it.
    , place : Place

    -- As F# writes in `Diagnostic.Found` and `Expected`, and the code, such as `Q003`.
    , code : String
    , expected : String
    , found : String
    , hint : String
    , samples : Int

    -- The samples that met what the rule requires. Others say nothing about it.
    , met : Int
    , bound : Maybe Int
    , reason : Maybe Reason

    -- Proved checks that the proof used: it stands only while each of them is proved.
    , lemmas : List GlobalName

    -- Whether the proof made sure itself of each promise that it uses.
    , standsAlone : Bool
    }


{-| An unbroken rule of a type, as a function to Bool about one value of it.
-}
type alias Rule =
    { definition : Definition, target : Type, text : String, label : String }


{-| Something about a rule that keeps it from being proved.
-}
type alias Problem =
    { definition : Definition, reason : String, hint : String }


{-| A function with conditions. `requires` and `ensures` are functions to Bool, over its arguments and for `ensures` its
result.
-}
type alias Contract =
    { declaration : Definition
    , function : Definition
    , requires : Expr
    , ensures : Expr
    , preconditions : List Condition
    }


{-| A proved check about a function, used where a proof applies `predicate` to an unknown result of it: `body` is the
check over its parameters and that result, true for every value.
-}
type alias Lemma =
    { name : GlobalName

    -- For each parameter of the body before the result.
    , order : List LemmaArgument
    , predicate : GlobalName

    -- Where the predicate takes the result, and for each fixed value its position among the predicate's arguments.
    , resultAt : Int
    , fixedAt : List Int
    , body : Expr
    }


type LemmaArgument
    = FixedValue Int
    | CallArgument Int


{-| How a function that calls itself goes down one argument: which one, and whether it can never fault.
-}
type alias Walk =
    { argument : Int, isTotal : Bool }


{-| For whom each try is told: what is wanted, where a site is, and the text of each rule of a type.
-}
type alias Explaining =
    { isWanted : GlobalName -> Bool, place : ModuleId -> Int -> String, rules : Dict TypeName String }


{-| All that a question may use of the program.
-}
type alias Context =
    { explaining : Maybe Explaining
    , definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition

    -- Functions of the libraries that are not written in Elm and that the prover knows, by their view, such as
    -- `Elm.Kernel.Basics.add`.
    , trusted : Set String

    -- Those that may give a value of which nothing is known.
    , reviewed : Set String

    -- Functions that a question does not look into.
    , opaque : Set TypeName

    -- What a function requires and ensures, for each of its conditions.
    , contracts : Dict TypeName (List ( Expr, Expr ))

    -- What holds of every input of a type, by `typeKey`.
    , inputRules : Dict String (List Expr)

    -- Predicates that are total and never fault.
    , facts : Set TypeName
    , walks : Dict TypeName Walk

    -- This is a step of a proof by induction or by cases. What breaks a step is never shown as an example.
    , isStep : Bool

    -- Whether a fault breaks the rule too. Not when two programs are compared: where one faults, they may both do.
    , countsFaults : Bool

    -- By the function whose result they speak about.
    , lemmas : Dict TypeName (List Lemma)
    }


contextOf : Dict TypeName Definition -> Context
contextOf definitions =
    { explaining = Nothing
    , definitions = definitions
    , types = Dict.empty
    , trusted = Set.empty
    , reviewed = Set.empty
    , opaque = Set.empty
    , contracts = Dict.empty
    , inputRules = Dict.empty
    , facts = Set.empty
    , walks = Dict.empty
    , isStep = False
    , countsFaults = True
    , lemmas = Dict.empty
    }


type alias Modules =
    Dict ( String, List String ) Module


{-| A type as a key: two types have the same one exactly when they are the same.
-}
typeKey : Type -> String
typeKey kind =
    case kind of
        Variable number ->
            "v" ++ String.fromInt number

        Named name arguments ->
            nameKey name ++ "(" ++ keysOf arguments ++ ")"

        Function from to ->
            "f(" ++ keysOf [ from, to ] ++ ")"

        Checked.Unit ->
            "u"

        Tuple items ->
            "t(" ++ keysOf items ++ ")"

        Record fields rest ->
            let
                more =
                    case rest of
                        Just number ->
                            "|" ++ String.fromInt number

                        Nothing ->
                            ""

                field ( name, inside ) =
                    name ++ ":" ++ typeKey inside
            in
            "r(" ++ (Dict.toList fields |> List.map field |> String.join ",") ++ more ++ ")"

        Poison names ->
            "p(" ++ String.join "," names ++ ")"


keysOf : List Type -> String
keysOf kinds =
    kinds |> List.map typeKey |> String.join ","


nameKey : GlobalName -> String
nameKey { home, name } =
    home.package ++ "/" ++ String.join "." home.name ++ "." ++ name


keyOf : Definition -> TypeName
keyOf definition =
    typeName definition.name


{-| Where a site of a module is in its source.
-}
placeOf : Module -> Int -> Place
placeOf owner site =
    { home = owner.home
    , range = owner.sites |> List.drop site |> List.head |> Maybe.withDefault (Range 0 0 0 0 0 0)
    }
