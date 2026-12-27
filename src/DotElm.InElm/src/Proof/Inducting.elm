module Proof.Inducting exposing (conjoinRight, induct)

{-| Finds a parameter that goes down at every recursive call and asks the solver to check the rewritten cases.
-}

import Checked exposing (GlobalName, Type(..), typeName)
import Core exposing (Definition, Expr(..), Form(..), Parameter)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Proof.Plans as Plans
import Proof.Rewriting exposing (Replacement, Replacing, RewriteState, rewriteExpr)



-- INDUCTION


conjoinRight : Int -> List Expr -> Expr
conjoinRight site conditions =
    case List.reverse conditions of
        [] ->
            Lemmas.truth site

        last :: rest ->
            List.foldl (\first restExpr -> Lemmas.conjunction site first restExpr) last rest


primaryParameter : Model.Context -> Type -> Bool
primaryParameter context kind =
    case kind of
        Named name _ ->
            if Lemmas.isListName name then
                True

            else
                case Dict.get (typeName name) context.types of
                    Just definition ->
                        not (List.isEmpty definition.cases)

                    Nothing ->
                        False

        _ ->
            False


eligibleParameter : Model.Context -> Parameter -> Bool
eligibleParameter context parameter =
    Lemmas.isIntType parameter.kind || primaryParameter context parameter.kind


basisFor : Bool -> Parameter -> String
basisFor numeric parameter =
    if numeric then
        "well-founded induction on nonnegative decreasing Int argument "
            ++ parameter.name
            ++ "; checked 64-bit arithmetic"

    else
        "structural induction on argument "
            ++ parameter.name
            ++ "; constructor cases and strict subterms; checked 64-bit arithmetic"


prepareCandidate :
    Model.Context
    -> Definition
    -> Replacing
    -> Bool
    -> Int
    -> Parameter
    -> Expr
    -> Maybe ( Definition, List Model.Plan )
prepareCandidate context root replacing numeric index parameter body =
    let
        initial =
            { fresh = 3000000, work = 0, replaced = 0, unresolved = False }
    in
    case rewriteExpr replacing 0 (Dict.singleton parameter.local 0) body initial of
        Err _ ->
            Nothing

        Ok ( newBody, state ) ->
            if state.replaced == 0 || state.unresolved then
                Nothing

            else
                case Plans.casePlans context.types replacing.parameters index numeric of
                    Err _ ->
                        Nothing

                    Ok plans ->
                        let
                            rootBody =
                                root.body

                            rewritten =
                                { root
                                    | body =
                                        Expr (Lemmas.kindOf rootBody)
                                            (Lemmas.siteOf rootBody)
                                            (Lambda replacing.parameters newBody)
                                }
                        in
                        Just ( rewritten, plans )


inductCandidates :
    Model.Context
    -> Definition
    -> GlobalName
    -> Replacement
    -> (Bool -> Int -> Definition -> List Model.Plan -> Asking ( Bool, Bool ))
    -> List Parameter
    -> Expr
    -> List ( Int, Parameter )
    -> Bool
    -> Asking ( Maybe String, Bool )
inductCandidates context root target replaceCall solve parameters body candidates broken =
    case candidates of
        [] ->
            Asking.answered ( Nothing, broken )

        ( index, parameter ) :: rest ->
            if not (eligibleParameter context parameter) then
                inductCandidates context root target replaceCall solve parameters body rest broken

            else
                let
                    numeric =
                        Lemmas.isIntType parameter.kind

                    replacing =
                        { target = target
                        , parameters = parameters
                        , parameter = parameter
                        , index = index
                        , numeric = numeric
                        , replaceCall = replaceCall
                        }
                in
                case prepareCandidate context root replacing numeric index parameter body of
                    Nothing ->
                        inductCandidates context root target replaceCall solve parameters body rest broken

                    Just ( rewritten, plans ) ->
                        solve numeric index rewritten plans
                            |> Asking.andThen
                                (\( holds, broke ) ->
                                    if holds then
                                        Asking.answered ( Just (basisFor numeric parameter), broken || broke )

                                    else
                                        inductCandidates context
                                            root
                                            target
                                            replaceCall
                                            solve
                                            parameters
                                            body
                                            rest
                                            (broken || broke)
                                )


induct :
    Model.Context
    -> Definition
    -> GlobalName
    -> Replacement
    -> (Bool -> Int -> Definition -> List Model.Plan -> Asking ( Bool, Bool ))
    -> Asking ( Maybe String, Bool )
induct context root target replaceCall solve =
    case Lemmas.formOf root.body of
        Lambda parameters body ->
            if List.isEmpty parameters then
                Asking.answered ( Nothing, False )

            else
                inductCandidates context
                    root
                    target
                    replaceCall
                    solve
                    parameters
                    body
                    (List.indexedMap Tuple.pair parameters |> List.take 8)
                    False

        _ ->
            Asking.answered ( Nothing, False )
