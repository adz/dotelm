module Proof.LemmaReadings exposing (lemma, suggestLemmas)

{-| Reads proved checks as lemmas about a recursive function's result, and suggests lemmas for an obligation.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Parameter
        )
import Dict exposing (Dict)
import Proof.Duties
    exposing
        ( CallInfo
        , Obligation
        , bindingBody
        , called
        , calledWithFixed
        , guardAssumptions
        , peel
        )
import Proof.Facts as Facts
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Set exposing (Set)


lemmaBody :
    Int
    -> Maybe Expr
    -> Obligation
    -> Expr
    -> Parameter
    -> Result String Expr
lemmaBody site eligibility original ensures result =
    let
        holdsFor assumptions =
            case assumptions of
                [] ->
                    Ok ensures

                _ ->
                    Lemmas.conjoinAll site assumptions
                        |> Result.map
                            (\condition ->
                                Expr Lemmas.boolType site (If condition ensures (Lemmas.truth site))
                            )
    in
    guardAssumptions site original.parameters eligibility
        |> Result.andThen
            (\guardNow ->
                holdsFor (guardNow ++ original.guards)
                    |> Result.map
                        (\holds ->
                            let
                                types =
                                    List.map (\parameter -> parameter.kind) original.parameters ++ [ result.kind ]
                            in
                            Expr (Checked.arrows types Lemmas.boolType)
                                site
                                (Lambda (original.parameters ++ [ result ]) holds)
                        )
            )


isParameterLocal : Parameter -> Expr -> Bool
isParameterLocal parameter item =
    case Lemmas.formOf item of
        Local local [] ->
            local == parameter.local

        _ ->
            False


callsKnownFacts : Set TypeName -> Expr -> List ( GlobalName, List Expr )
callsKnownFacts known item =
    let
        own =
            case Lemmas.formOf item of
                Apply head arguments ->
                    case Lemmas.formOf head of
                        Global fact _ ->
                            if Set.member (typeName fact) known then
                                [ ( fact, arguments ) ]

                            else
                                []

                        _ ->
                            []

                _ ->
                    []
    in
    own ++ List.concatMap (callsKnownFacts known) (Core.children (Lemmas.formOf item))


type alias LemmaLookup =
    { site : Int
    , eligibility : Maybe Expr
    , original : Obligation
    , fixedParameters : List Parameter
    , given : List Parameter
    , resultParameter : Parameter
    , check : Definition
    , target : GlobalName
    }


lemmaOrder : LemmaLookup -> List Model.LemmaArgument
lemmaOrder lookup =
    List.map
        (\parameter ->
            case Lemmas.findIndex (\item -> item.local == parameter.local) lookup.fixedParameters of
                Just fixedAt ->
                    Model.FixedValue fixedAt

                Nothing ->
                    case Lemmas.findIndex (\item -> item.local == parameter.local) lookup.given of
                        Just givenAt ->
                            Model.CallArgument givenAt

                        Nothing ->
                            Model.CallArgument 0
        )
        lookup.original.parameters


pickLemma :
    LemmaLookup
    -> List ( GlobalName, List Expr )
    -> Maybe ( TypeName, Model.Lemma )
pickLemma lookup calls =
    case calls of
        [] ->
            Nothing

        ( fact, arguments ) :: rest ->
            let
                resultAt =
                    Lemmas.findIndex (isParameterLocal lookup.resultParameter) arguments

                fixedAt =
                    List.map
                        (\parameter -> Lemmas.findIndex (isParameterLocal parameter) arguments)
                        lookup.fixedParameters

                allFound =
                    List.all (\found -> found /= Nothing) fixedAt
            in
            case resultAt of
                Just resultIndex ->
                    if allFound then
                        lemmaFromCall lookup rest fact resultIndex fixedAt

                    else
                        pickLemma lookup rest

                Nothing ->
                    pickLemma lookup rest


lemmaFromCall :
    LemmaLookup
    -> List ( GlobalName, List Expr )
    -> GlobalName
    -> Int
    -> List (Maybe Int)
    -> Maybe ( TypeName, Model.Lemma )
lemmaFromCall lookup rest fact resultIndex fixedAt =
    case lemmaBody lookup.site lookup.eligibility lookup.original lookup.original.ensures lookup.resultParameter of
        Err _ ->
            pickLemma lookup rest

        Ok body ->
            Just
                ( typeName lookup.target
                , { name = lookup.check.name
                  , order = lemmaOrder lookup
                  , predicate = fact
                  , resultAt = resultIndex
                  , fixedAt = List.filterMap identity fixedAt
                  , body = body
                  }
                )


lemma :
    Dict TypeName Definition
    -> Set TypeName
    -> Maybe Expr
    -> Definition
    -> Maybe ( TypeName, Model.Lemma )
lemma definitions known eligibility check =
    case peel check of
        Nothing ->
            Nothing

        Just original ->
            case calledWithFixed definitions check original of
                Nothing ->
                    Nothing

                Just info ->
                    let
                        callArguments =
                            case bindingBody original.result of
                                Expr _ _ (Apply _ arguments) ->
                                    List.length arguments

                                _ ->
                                    0

                        splitAt =
                            List.length info.parts.parameters - callArguments

                        fixedParameters =
                            List.take splitAt info.parts.parameters

                        given =
                            List.drop splitAt info.parts.parameters

                        resultParameter =
                            case info.parts.result of
                                Binding local name _ body ->
                                    { local = local, name = name, kind = Lemmas.kindOf body }

                        lookup =
                            { site = Lemmas.siteOf check.body
                            , eligibility = eligibility
                            , original = original
                            , fixedParameters = fixedParameters
                            , given = given
                            , resultParameter = resultParameter
                            , check = check
                            , target = info.target
                            }

                        calls =
                            callsKnownFacts known info.parts.ensures
                    in
                    pickLemma lookup calls


lineFor :
    Dict TypeName Definition
    -> GlobalName
    -> Type
    -> Parameter
    -> List Parameter
    -> TypeName
    -> Maybe String
lineFor definitions target resultType subject calleeParameters name =
    case Dict.get name definitions of
        Nothing ->
            Nothing

        Just definition ->
            case Lemmas.formOf definition.body of
                Lambda parameters _ ->
                    lastParameterAndBounds parameters
                        |> Maybe.andThen
                            (\( lastParameter, bounds ) ->
                                if Lemmas.sameType lastParameter.kind resultType then
                                    Just (lemmaLine target definition subject bounds calleeParameters)

                                else
                                    Nothing
                            )

                _ ->
                    Nothing


lastParameterAndBounds : List Parameter -> Maybe ( Parameter, List String )
lastParameterAndBounds parameters =
    if List.length parameters < 2 then
        Nothing

    else
        case parameters |> List.reverse |> List.head of
            Just lastParameter ->
                Just
                    ( lastParameter
                    , List.take (List.length parameters - 1) parameters |> List.map (\parameter -> parameter.name)
                    )

            Nothing ->
                Nothing


lemmaLine : GlobalName -> Definition -> Parameter -> List String -> List Parameter -> String
lemmaLine target definition subject bounds calleeParameters =
    let
        given =
            List.map (\parameter -> parameter.name) calleeParameters

        call =
            String.join " " (String.join "." (target.home.name ++ [ target.name ]) :: given)

        predicate =
            String.join " " (definition.name.name :: bounds)

        lemmaName =
            target.name ++ "Keeps" ++ capital definition.name.name

        arguments =
            String.join " " (bounds ++ given)
    in
    lemmaName
        ++ " "
        ++ arguments
        ++ " = not ("
        ++ predicate
        ++ " "
        ++ subject.name
        ++ ") || "
        ++ predicate
        ++ " ("
        ++ call
        ++ ")"


capital : String -> String
capital text =
    case String.uncons text of
        Just ( first, rest ) ->
            String.cons (Char.toUpper first) rest

        Nothing ->
            text


suggestLemmas : Dict TypeName Definition -> Definition -> Maybe String
suggestLemmas definitions obligation =
    case peel obligation |> Maybe.andThen (\original -> called definitions obligation original) of
        Just info ->
            suggestFor definitions obligation info

        Nothing ->
            Nothing


suggestFor : Dict TypeName Definition -> Definition -> CallInfo -> Maybe String
suggestFor definitions obligation info =
    case Lemmas.formOf info.callee.body of
        Lambda calleeParameters resultBody ->
            let
                resultType =
                    Lemmas.kindOf resultBody

                subject =
                    calleeParameters
                        |> List.filter (\parameter -> Lemmas.sameType parameter.kind resultType)
                        |> List.head
            in
            case subject of
                Nothing ->
                    Nothing

                Just subjectParameter ->
                    let
                        known =
                            Facts.facts definitions

                        lines =
                            Lemmas.reachable definitions (typeName obligation.name)
                                |> Set.filter (\name -> Set.member name known)
                                |> Set.toList
                                |> List.filterMap
                                    (\name ->
                                        lineFor definitions
                                            info.target
                                            resultType
                                            subjectParameter
                                            calleeParameters
                                            name
                                    )
                    in
                    if List.isEmpty lines then
                        Nothing

                    else
                        Just
                            ("State what "
                                ++ info.target.name
                                ++ " keeps as checks in checks/ (proved checks are used as lemmas), "
                                ++ "adding to each the condition under which it holds, for example: "
                                ++ String.join "; " lines
                            )

        _ ->
            Nothing
