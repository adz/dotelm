module Proof.CaseSolving exposing (Step(..), solveCases, solveStep)

{-| Solves the cases of an induction step, first over simple types and then over flat recursive types.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), TypeDefinition)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.Facts as Facts
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Proof.Solver as Solver exposing (Effort)
import Set exposing (Set)



-- SOLVING CASES


type Step
    = HoldsStep
    | BreaksStep
    | UndecidedStep


flatNames : Type -> List TypeName
flatNames kind =
    case kind of
        Named name given ->
            typeName name :: List.concatMap flatNames given

        Function argument result ->
            flatNames argument ++ flatNames result

        Checked.Tuple items ->
            List.concatMap flatNames items

        Checked.Record fields _ ->
            Dict.toList fields |> List.concatMap (\( _, field ) -> flatNames field)

        Variable _ ->
            []

        Checked.Unit ->
            []

        Poison _ ->
            []


flatInside : Dict TypeName TypeDefinition -> TypeName -> List TypeName
flatInside types name =
    case Dict.get name types of
        Just definition ->
            definition.cases
                |> List.concatMap (\( _, fields ) -> List.concatMap flatNames fields)

        Nothing ->
            []


flatReached : Dict TypeName TypeDefinition -> Set TypeName -> List TypeName -> Set TypeName
flatReached types seen pending =
    case pending of
        [] ->
            seen

        name :: rest ->
            if Set.member name seen then
                flatReached types seen rest

            else
                flatReached types (Set.insert name seen) (flatInside types name ++ rest)


flatTypes : Dict TypeName TypeDefinition -> Dict TypeName TypeDefinition
flatTypes types =
    Dict.filter
        (\name _ -> not (Set.member name (flatReached types Set.empty (flatInside types name))))
        types


contextForCases :
    Model.Context
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> Dict TypeName (List ( Expr, Expr ))
    -> Model.Context
contextForCases context types definitions contracts =
    { context
        | definitions = definitions
        , types = types
        , inputRules = Dict.empty
        , contracts =
            Dict.foldl
                (\name conditions all -> Dict.insert name conditions all)
                context.contracts
                contracts
        , facts = Facts.facts definitions
        , walks = Facts.walks definitions
        , isStep = True
    }


planEffort : Effort -> Effort
planEffort effort =
    let
        limit =
            min effort.milliseconds 1000
    in
    { milliseconds = limit, asksTwice = False }


solveCases :
    Effort
    -> Model.Context
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> Dict TypeName (List ( Expr, Expr ))
    -> Definition
    -> List Model.Plan
    -> Asking Step
solveCases effort context types definitions contracts obligation plans =
    let
        caseContext =
            contextForCases context types definitions contracts

        effortForPlan =
            planEffort effort

        each remainingPlans =
            case remainingPlans of
                [] ->
                    Asking.answered HoldsStep

                plan :: rest ->
                    Solver.solve effortForPlan caseContext obligation plan
                        |> Asking.andThen
                            (\outcome ->
                                case outcome of
                                    Model.Valid ->
                                        each rest

                                    Model.Counterexample _ _ ->
                                        Asking.answered BreaksStep

                                    Model.Doubtful _ _ _ _ ->
                                        Asking.answered UndecidedStep

                                    Model.Incomplete _ _ _ ->
                                        Asking.answered UndecidedStep
                            )
    in
    each plans


solveStep :
    Effort
    -> Model.Context
    -> Dict TypeName Definition
    -> Dict TypeName (List ( Expr, Expr ))
    -> Definition
    -> List Model.Plan
    -> Asking Step
solveStep effort context definitions contracts obligation plans =
    solveCases effort context Dict.empty definitions contracts obligation plans
        |> Asking.andThen
            (\step ->
                case step of
                    HoldsStep ->
                        Asking.answered HoldsStep

                    _ ->
                        solveCases effort context (flatTypes context.types) definitions contracts obligation plans
            )
