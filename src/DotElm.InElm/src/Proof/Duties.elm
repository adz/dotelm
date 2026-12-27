module Proof.Duties exposing
    ( CallInfo
    , Obligation
    , bindingBody
    , called
    , calledWithFixed
    , guardAssumptions
    , hypothesis
    , peel
    , rebuilt
    , reenters
    )

{-| Obligations about a function's result, the calls they make, and the lemmas that read a proved check as a
statement about that result.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        )
import Dict exposing (Dict)
import Proof.Contracts as Contracts
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Set exposing (Set)


type alias Obligation =
    { parameters : List Parameter
    , guards : List Expr
    , result : Binding
    , ensures : Expr
    }


type alias CallInfo =
    { callee : Definition
    , target : GlobalName
    , head : Expr
    , instantiation : List Type
    , parts : Obligation
    }


bindingBody : Binding -> Expr
bindingBody (Binding _ _ _ body) =
    body


localExpression : Int -> Parameter -> Expr
localExpression site parameter =
    Expr parameter.kind site (Local parameter.local [])


parameterLocalOfArgument : List Parameter -> Expr -> Maybe Int
parameterLocalOfArgument parameters argument =
    case Lemmas.formOf argument of
        Local local [] ->
            if List.any (\parameter -> parameter.local == local) parameters then
                Just local

            else
                Nothing

        _ ->
            Nothing


onParameters : List Parameter -> Expr -> Bool
onParameters parameters item =
    case Lemmas.formOf item of
        Apply head arguments ->
            case Lemmas.formOf head of
                Global _ _ ->
                    if Lemmas.isBoolType (Lemmas.kindOf item) then
                        False

                    else
                        let
                            locals =
                                List.filterMap (parameterLocalOfArgument parameters) arguments
                        in
                        List.length locals
                            == List.length arguments
                            && List.length (Checked.distinct locals)
                            == List.length locals

                _ ->
                    False

        _ ->
            False


callsOnParameters : List Parameter -> Expr -> List Expr
callsOnParameters parameters item =
    let
        own =
            if onParameters parameters item then
                [ item ]

            else
                []
    in
    own ++ List.concatMap (callsOnParameters parameters) (Core.children (Lemmas.formOf item))


replaceBoundResult : List Parameter -> Int -> Expr -> Expr
replaceBoundResult parameters resultLocal item =
    if onParameters parameters item then
        Expr (Lemmas.kindOf item) (Lemmas.siteOf item) (Local resultLocal [])

    else
        let
            form =
                Lemmas.formOf item
        in
        Expr (Lemmas.kindOf item)
            (Lemmas.siteOf item)
            (Core.withChildren form (List.map (replaceBoundResult parameters resultLocal) (Core.children form)))


boundResult : List Parameter -> Expr -> Maybe ( Binding, Expr )
boundResult parameters conclusion =
    case callsOnParameters parameters conclusion of
        [ call ] ->
            Just
                ( Binding 3900000 "result" [] call
                , replaceBoundResult parameters 3900000 conclusion
                )

        _ ->
            Nothing


peelInward : List Parameter -> List Expr -> Expr -> Maybe ( List Expr, Binding, Expr )
peelInward parameters guards item =
    case Lemmas.formOf item of
        If condition rest (Expr _ _ (Constant (Bool True))) ->
            peelInward parameters (condition :: guards) rest

        Let (Group False [ result ]) ensures ->
            if List.isEmpty guards then
                boundResult parameters item
                    |> Maybe.map (\( bound, ensuresNow ) -> ( List.reverse guards, bound, ensuresNow ))

            else
                Just ( List.reverse guards, result, ensures )

        _ ->
            boundResult parameters item
                |> Maybe.map (\( result, ensures ) -> ( List.reverse guards, result, ensures ))


peel : Definition -> Maybe Obligation
peel obligation =
    case Lemmas.formOf obligation.body of
        Lambda parameters body ->
            peelInward parameters [] body
                |> Maybe.map
                    (\( guards, result, ensures ) ->
                        { parameters = parameters
                        , guards = guards
                        , result = result
                        , ensures = ensures
                        }
                    )

        _ ->
            Nothing


rebuilt : Definition -> Obligation -> Expr -> Definition
rebuilt obligation parts requires =
    let
        inner =
            case Lemmas.formOf obligation.body of
                Lambda _ body ->
                    body

                _ ->
                    obligation.body

        binding =
            Expr (Lemmas.kindOf inner)
                (Lemmas.siteOf inner)
                (Let (Group False [ parts.result ]) parts.ensures)

        guarded =
            Expr (Lemmas.kindOf inner)
                (Lemmas.siteOf inner)
                (If requires binding (Lemmas.truth (Lemmas.siteOf inner)))
    in
    { obligation
        | body =
            Expr (Lemmas.kindOf obligation.body)
                (Lemmas.siteOf obligation.body)
                (Lambda parts.parameters guarded)
    }


nonNegative : Int -> Obligation -> Int -> Result String Expr
nonNegative site parts index =
    case Lemmas.itemAt parts.parameters index of
        Nothing ->
            Err "the inducted parameter is not there"

        Just inducted ->
            let
                compareKind =
                    Function Lemmas.intType (Function Lemmas.intType Lemmas.boolType)

                zero =
                    Expr Lemmas.intType site (Constant (Number "0"))
            in
            Lemmas.apply site
                (Expr compareKind site (External "Elm.Kernel.Utils.ge" []))
                [ localExpression site inducted, zero ]


guardAssumptions : Int -> List Parameter -> Maybe Expr -> Result String (List Expr)
guardAssumptions site original eligibility =
    case eligibility of
        Nothing ->
            Ok []

        Just guard ->
            Lemmas.apply site guard (List.map (localExpression site) original)
                |> Result.map List.singleton


hypothesis :
    Int
    -> Obligation
    -> List Parameter
    -> Maybe Expr
    -> Expr
    -> Bool
    -> Int
    -> Result String ( Expr, Expr )
hypothesis site parts original eligibility requires numeric index =
    let
        resultDetails =
            case parts.result of
                Binding resultLocal resultName _ resultExpr ->
                    ( resultLocal, resultName, Lemmas.kindOf resultExpr )

        nonNegativeResult =
            if numeric then
                nonNegative site parts index

            else
                Ok (Lemmas.truth site)
    in
    nonNegativeResult
        |> Result.andThen
            (\nonNegativeExpr ->
                guardAssumptions site original eligibility
                    |> Result.andThen
                        (\guardsNow ->
                            let
                                assumptions =
                                    guardsNow
                                        ++ [ requires ]
                                        ++ (if numeric then
                                                [ nonNegativeExpr ]

                                            else
                                                []
                                           )
                            in
                            Lemmas.conjoinAll site assumptions
                                |> Result.map
                                    (\allowed ->
                                        let
                                            ( resultLocal, resultName, resultKind ) =
                                                resultDetails
                                        in
                                        hypothesisPromises site parts resultLocal resultName resultKind allowed
                                    )
                        )
            )


hypothesisPromises : Int -> Obligation -> Int -> String -> Type -> Expr -> ( Expr, Expr )
hypothesisPromises site parts resultLocal resultName resultKind allowed =
    let
        types =
            List.map (\parameter -> parameter.kind) parts.parameters

        output =
            { local = resultLocal, name = resultName, kind = resultKind }

        promiseKind =
            Checked.arrows (types ++ [ resultKind ]) Lemmas.boolType

        allowedPromise =
            Expr (Checked.arrows types Lemmas.boolType) site (Lambda parts.parameters allowed)

        ensuresPromise =
            Expr promiseKind site (Lambda (parts.parameters ++ [ output ]) parts.ensures)
    in
    ( allowedPromise, ensuresPromise )


occurrences : GlobalName -> Expr -> Int
occurrences target item =
    let
        own =
            case Lemmas.formOf item of
                Global name _ ->
                    if name == target then
                        1

                    else
                        0

                _ ->
                    0
    in
    own
        + (Core.children (Lemmas.formOf item)
            |> List.foldl (\child total -> total + occurrences target child) 0
          )


reenters : Dict TypeName Definition -> GlobalName -> GlobalName -> Set TypeName -> Bool
reenters definitions start target allowed =
    Lemmas.reachable definitions (typeName start)
        |> Set.toList
        |> List.any
            (\name ->
                not (Set.member name allowed)
                    && (case Dict.get name definitions of
                            Just definition ->
                                Set.member (typeName target) (Contracts.references definition.body)

                            Nothing ->
                                False
                       )
            )


argumentIsParameter : Parameter -> Expr -> Bool
argumentIsParameter parameter argument =
    case Lemmas.formOf argument of
        Local local [] ->
            local == parameter.local

        _ ->
            False


matchesParameters : List Parameter -> List Expr -> Bool
matchesParameters parameters arguments =
    List.length arguments
        == List.length parameters
        && List.all
            (\( argument, parameter ) -> argumentIsParameter parameter argument)
            (List.map2 Tuple.pair arguments parameters)


calledOnce : Dict TypeName Definition -> Definition -> Obligation -> Maybe ( Definition, Expr, List Type )
calledOnce definitions obligation parts =
    case bindingBody parts.result of
        Expr _ _ (Apply ((Expr _ _ (Global target instantiation)) as head) arguments) ->
            let
                allowed =
                    Set.fromList [ typeName target, typeName obligation.name ]
            in
            if
                matchesParameters parts.parameters arguments
                    && occurrences target obligation.body
                    == 1
                    && not (reenters definitions obligation.name target allowed)
            then
                Dict.get (typeName target) definitions
                    |> Maybe.map (\callee -> ( callee, head, instantiation ))

            else
                Nothing

        _ ->
            Nothing


parameterOfArgument : List Parameter -> Expr -> Maybe Parameter
parameterOfArgument parameters argument =
    case Lemmas.formOf argument of
        Local local [] ->
            parameters
                |> List.filter (\parameter -> parameter.local == local)
                |> List.head

        _ ->
            Nothing


allDistinctParameters : List Parameter -> Bool
allDistinctParameters parameters =
    let
        locals =
            List.map (\parameter -> parameter.local) parameters
    in
    List.length (Set.toList (Set.fromList locals)) == List.length locals


sameParameterList : List Parameter -> List Parameter -> Bool
sameParameterList left right =
    List.map (\parameter -> parameter.local) left == List.map (\parameter -> parameter.local) right


passOnFixed : (Type -> Type) -> GlobalName -> Int -> List Expr -> Expr -> Expr
passOnFixed extended target calleeCount freshLocals item =
    let
        kind =
            Lemmas.kindOf item

        itemSite =
            Lemmas.siteOf item

        form =
            Lemmas.formOf item

        below () =
            Expr kind
                itemSite
                (Core.withChildren form
                    (List.map (passOnFixed extended target calleeCount freshLocals) (Core.children form))
                )
    in
    case form of
        Apply callHead arguments ->
            case Lemmas.formOf callHead of
                Global name _ ->
                    if name == target && List.length arguments == calleeCount then
                        let
                            extendedHead =
                                Expr (extended (Lemmas.kindOf callHead))
                                    (Lemmas.siteOf callHead)
                                    (Lemmas.formOf callHead)

                            newArguments =
                                freshLocals ++ List.map (passOnFixed extended target calleeCount freshLocals) arguments
                        in
                        Expr kind itemSite (Apply extendedHead newArguments)

                    else
                        below ()

                _ ->
                    below ()

        _ ->
            below ()


widenFixed :
    Definition
    -> GlobalName
    -> Expr
    -> List Type
    -> Definition
    -> Obligation
    -> List Parameter
    -> List Parameter
    -> Expr
    -> CallInfo
widenFixed callee target head instantiation obligation parts given calleeParameters body =
    let
        fixedParameters =
            List.filter
                (\parameter -> not (List.any (\item -> item.local == parameter.local) given))
                parts.parameters

        site =
            Lemmas.siteOf obligation.body

        fresh =
            fixedParameters
                |> List.indexedMap
                    (\index parameter -> { parameter | local = 3950000 + index })

        extended kind =
            Checked.arrows (List.map (\parameter -> parameter.kind) fixedParameters) kind

        newName =
            { target | name = target.name ++ "$fixed" }

        freshLocals =
            List.map (localExpression site) fresh

        newHead =
            Expr (extended (Lemmas.kindOf head)) (Lemmas.siteOf head) (Global newName instantiation)

        originalCallBody =
            bindingBody parts.result

        call =
            Expr (Lemmas.kindOf originalCallBody)
                (Lemmas.siteOf originalCallBody)
                (Apply
                    newHead
                    (List.map (localExpression site) fixedParameters ++ callArgumentsOf originalCallBody)
                )
    in
    { callee =
        widerDefinition extended target newName freshLocals fresh calleeParameters callee body
    , target = target
    , head = newHead
    , instantiation = instantiation
    , parts =
        { parts
            | parameters = fixedParameters ++ given
            , result = replaceBindingBody parts.result call
        }
    }


widerDefinition :
    (Type -> Type)
    -> GlobalName
    -> GlobalName
    -> List Expr
    -> List Parameter
    -> List Parameter
    -> Definition
    -> Expr
    -> Definition
widerDefinition extended target newName freshLocals fresh calleeParameters callee body =
    { callee
        | name = newName
        , body =
            Expr (extended (Lemmas.kindOf callee.body))
                (Lemmas.siteOf callee.body)
                (Lambda (fresh ++ calleeParameters)
                    (passOnFixed extended target (List.length calleeParameters) freshLocals body)
                )
    }


callArgumentsOf : Expr -> List Expr
callArgumentsOf item =
    case Lemmas.formOf item of
        Apply _ arguments ->
            arguments

        _ ->
            []


replaceBindingBody : Binding -> Expr -> Binding
replaceBindingBody (Binding local name quantified _) body =
    Binding local name quantified body


calledWithFixed : Dict TypeName Definition -> Definition -> Obligation -> Maybe CallInfo
calledWithFixed definitions obligation parts =
    case bindingBody parts.result of
        Expr _ _ (Apply ((Expr _ _ (Global target instantiation)) as head) arguments) ->
            let
                allowed =
                    Set.fromList [ typeName target, typeName obligation.name ]

                given =
                    List.filterMap (parameterOfArgument parts.parameters) arguments
            in
            if occurrences target obligation.body /= 1 || reenters definitions obligation.name target allowed then
                Nothing

            else
                selectFixed definitions target head instantiation obligation parts arguments given

        _ ->
            Nothing


selectFixed :
    Dict TypeName Definition
    -> GlobalName
    -> Expr
    -> List Type
    -> Definition
    -> Obligation
    -> List Expr
    -> List Parameter
    -> Maybe CallInfo
selectFixed definitions target head instantiation obligation parts arguments given =
    case Dict.get (typeName target) definitions of
        Nothing ->
            Nothing

        Just callee ->
            case Lemmas.formOf callee.body of
                Lambda calleeParameters body ->
                    if
                        List.length given
                            /= List.length arguments
                            || List.length arguments
                            /= List.length calleeParameters
                            || not (allDistinctParameters given)
                            || sameParameterList given parts.parameters
                    then
                        Nothing

                    else
                        Just (widenFixed callee target head instantiation obligation parts given calleeParameters body)

                _ ->
                    Nothing


called : Dict TypeName Definition -> Definition -> Obligation -> Maybe CallInfo
called definitions obligation parts =
    case calledOnce definitions obligation parts of
        Just ( callee, head, instantiation ) ->
            Just
                { callee = callee
                , target = callee.name
                , head = head
                , instantiation = instantiation
                , parts = parts
                }

        Nothing ->
            calledWithFixed definitions obligation parts
