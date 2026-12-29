module Proof.Translate exposing (Question, question)

{-| Evaluates one checked-core question as a symbolic value and gives the term that is true when the question fails.
-}

import Array
import Checked exposing (GlobalName, Type, TypeName, typeName)
import Core
import Dict exposing (Dict)
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Context, Plan)
import Proof.Primitives as Primitives exposing (Operation(..))
import Proof.Terms as Terms exposing (Term(..), Terms)
import Proof.Values as Values
import Proof.Values
    exposing
        ( Work
        , andThen
        , anyMayFault
        , arbitraryValue
        , chooseValue
        , eachWork
        , equalValues
        , freshOpaque
        , freshOpaqueKnown
        , fromConstant
        , gets
        , ignoreUnknown
        , impossiblePart
        , initial
        , inputTerm
        , isStringType
        , isText
        , listAt
        , map
        , mapChoices
        , modify
        , notePathAsImpossible
        , opened
        , patternMatches
        , project
        , proverBug
        , pure
        , readPlace
        , replaceListAt
        , restrictValue
        , solverAdd
        , solverAnd
        , solverAssume
        , solverCertainly
        , solverChooseBoolean
        , solverChooseInteger
        , solverDivide
        , solverEqualIntegers
        , solverExclusiveOr
        , solverFreshBoolean
        , solverLess
        , solverModulo
        , solverMultiply
        , solverNegate
        , solverOr
        , solverRemainder
        , solverSubtract
        , under
        , unknown
        , withFinally
        )
import Set exposing (Set)
import TypeText
import Types


expectBoolean : Values.Value -> Work Term
expectBoolean value =
    case value of
        Values.Boolean term ->
            pure term

        _ ->
            unknown "a non-Bool condition is not modelled"


expectNumber : Values.Value -> Work Term
expectNumber value =
    case value of
        Values.Number term ->
            pure term

        _ ->
            unknown "non-Int arithmetic is not modelled"


expectNumbers : Values.Value -> Values.Value -> Work ( Term, Term )
expectNumbers left right =
    expectNumber left
        |> andThen
            (\leftTerm ->
                expectNumber right
                    |> andThen (\rightTerm -> pure ( leftTerm, rightTerm ))
            )


bindArguments : Dict Int Values.Value -> List Core.Parameter -> List Values.Value -> Dict Int Values.Value
bindArguments environment parameters arguments =
    List.map2 (\parameter value -> ( parameter.local, value )) parameters arguments
        |> List.foldl (\( local, value ) scope -> Dict.insert local value scope) environment


updateAt : Int -> Values.Value -> List Values.Value -> List Values.Value
updateAt index replacement values =
    replaceListAt index replacement values |> Maybe.withDefault values


definitionBody : GlobalName -> Work Core.Definition
definitionBody callee =
    gets (\state -> Dict.get (typeName callee) state.context.definitions)
        |> andThen
            (\found ->
                case found of
                    Just definition ->
                        pure definition

                    Nothing ->
                        proverBug "a definition is missing"
            )


isOpaqueValue : Values.Value -> Bool
isOpaqueValue value =
    case value of
        Values.Opaque _ ->
            True

        _ ->
            False


findChoiceIndex : List Values.Value -> Maybe Int
findChoiceIndex values =
    findChoiceIndexFrom 0 values


findChoiceIndexFrom : Int -> List Values.Value -> Maybe Int
findChoiceIndexFrom index values =
    case values of
        [] ->
            Nothing

        first :: rest ->
            case first of
                Values.Choice _ _ _ ->
                    Just index

                _ ->
                    findChoiceIndexFrom (index + 1) rest


isListKind : GlobalName -> List Type -> Bool
isListKind name arguments =
    name.name == "List" && TypeText.primitive name && List.length arguments == 1


sameValueList : List Values.Value -> List Values.Value -> Work Bool
sameValueList left right =
    case ( left, right ) of
        ( [], [] ) ->
            pure True

        ( first :: rest, second :: others ) ->
            Values.areIdentical first second
                |> andThen
                    (\same ->
                        if same then
                            sameValueList rest others

                        else
                            pure False
                    )

        ( _, _ ) ->
            pure False


findPreviousCall :
    GlobalName
    -> List Values.Value
    -> List ( GlobalName, List Values.Value, Values.Value )
    -> Work (Maybe Values.Value)
findPreviousCall callee arguments calls =
    case calls of
        [] ->
            pure Nothing

        ( previousName, previousArguments, result ) :: rest ->
            if previousName == callee && List.length previousArguments == List.length arguments then
                sameValueList previousArguments arguments
                    |> andThen
                        (\same ->
                            if same then
                                pure (Just result)

                            else
                                findPreviousCall callee arguments rest
                        )

            else
                findPreviousCall callee arguments rest


equalArgumentPairs : List Values.Value -> List Values.Value -> Term -> Work Term
equalArgumentPairs previousArguments arguments holds =
    case ( previousArguments, arguments ) of
        ( [], [] ) ->
            pure holds

        ( previous :: previousRest, argument :: argumentRest ) ->
            equalValues previous argument
                |> andThen
                    (\equal ->
                        solverAnd holds equal
                            |> andThen (\next -> equalArgumentPairs previousRest argumentRest next)
                    )

        ( _, _ ) ->
            pure holds


congruenceStep :
    GlobalName
    -> List Values.Value
    -> Values.Value
    -> ( GlobalName, List Values.Value, Values.Value )
    -> Work ()
congruenceStep callee arguments result ( previousName, previousArguments, previousResult ) =
    if previousName == callee && List.length previousArguments == List.length arguments then
        under Yes (equalArgumentPairs previousArguments arguments Yes)
            |> andThen
                (\argumentsEqual ->
                    under Yes (equalValues previousResult result)
                        |> andThen
                            (\resultsEqual ->
                                solverNegate argumentsEqual
                                    |> andThen
                                        (\notArguments ->
                                            solverOr notArguments resultsEqual
                                                |> andThen solverAssume
                                        )
                            )
                )

    else
        pure ()


assumeCongruence :
    GlobalName
    -> List Values.Value
    -> Values.Value
    -> List ( GlobalName, List Values.Value, Values.Value )
    -> Work ()
assumeCongruence callee arguments result calls =
    case calls of
        [] ->
            pure ()

        previous :: rest ->
            congruenceStep callee arguments result previous
                |> ignoreUnknown
                |> andThen (\_ -> assumeCongruence callee arguments result rest)


evaluateCall : GlobalName -> List Values.Value -> Work Values.Value -> Work Values.Value
evaluateCall callee arguments compute =
    gets (\state -> state.evaluatedCalls)
        |> andThen
            (\calls ->
                findPreviousCall callee arguments (Array.toList calls)
                    |> andThen
                        (\found ->
                            case found of
                                Just result ->
                                    pure result

                                Nothing ->
                                    compute
                                        |> andThen
                                            (\result ->
                                                gets (\state -> Array.toList state.evaluatedCalls)
                                                    |> andThen
                                                        (\previous ->
                                                            assumeCongruence callee arguments result previous
                                                                |> andThen
                                                                    (\_ ->
                                                                        modify
                                                                            (\state ->
                                                                                { state
                                                                                    | evaluatedCalls =
                                                                                        Array.push ( callee, arguments, result )
                                                                                            state.evaluatedCalls
                                                                                }
                                                                            )
                                                                            |> andThen (\_ -> pure result)
                                                                    )
                                                        )
                                            )
                        )
            )


applyFunction : Values.Value -> List Values.Value -> Work ( Values.Value, Term )
applyFunction head arguments =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                restrictValue path head
                    |> andThen
                        (\restricted ->
                            case restricted of
                                Values.Choice condition whenTrue whenFalse ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath (applyFunction whenTrue arguments)
                                                    |> andThen
                                                        (\( trueValue, trueNever ) ->
                                                            solverNegate condition
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath (applyFunction whenFalse arguments)
                                                                                        |> andThen
                                                                                            (\( falseValue, falseNever ) ->
                                                                                                chooseValue condition trueValue falseValue
                                                                                                    |> andThen
                                                                                                        (\chosen ->
                                                                                                            solverChooseBoolean condition trueNever falseNever
                                                                                                                |> andThen
                                                                                                                    (\neverTerm ->
                                                                                                                        pure ( chosen, neverTerm )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )

                                other ->
                                    if List.isEmpty arguments then
                                        pure ( other, Yes )

                                    else
                                        case other of
                                            Values.Function arity total behavior ->
                                                if List.length arguments < arity then
                                                    partlyApplied arity total behavior arguments

                                                else
                                                    behavior (List.take arity arguments)
                                                        |> andThen
                                                            (\( value, neverFaults ) ->
                                                                applyFunction value (List.drop arity arguments)
                                                                    |> andThen
                                                                        (\( result, restNever ) ->
                                                                            solverAnd neverFaults restNever
                                                                                |> andThen (\combined -> pure ( result, combined ))
                                                                        )
                                                            )

                                            _ ->
                                                unknown "application is not modelled"
                        )
            )


unmodelledOperation : String -> Work ( Values.Value, Term )
unmodelledOperation view =
    unknown ("symbolic operation " ++ view ++ " is not modelled")


applyPrimitive : String -> List Values.Value -> Work ( Values.Value, Term )
applyPrimitive view arguments =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                eachWork (restrictValue path) arguments
                    |> andThen
                        (\restricted ->
                            case findChoiceIndex restricted of
                                Just index ->
                                    case listAt index restricted of
                                        Just (Values.Choice condition whenTrue whenFalse) ->
                                            solverAnd path condition
                                                |> andThen
                                                    (\truePath ->
                                                        under truePath
                                                            (applyPrimitive view (updateAt index whenTrue restricted))
                                                            |> andThen
                                                                (\( trueValue, trueNever ) ->
                                                                    solverNegate condition
                                                                        |> andThen
                                                                            (\notCondition ->
                                                                                solverAnd path notCondition
                                                                                    |> andThen
                                                                                        (\falsePath ->
                                                                                            under falsePath
                                                                                                (applyPrimitive view (updateAt index whenFalse restricted))
                                                                                                |> andThen
                                                                                                    (\( falseValue, falseNever ) ->
                                                                                                        chooseValue condition trueValue falseValue
                                                                                                            |> andThen
                                                                                                                (\chosen ->
                                                                                                                    solverChooseBoolean condition trueNever falseNever
                                                                                                                        |> andThen
                                                                                                                            (\neverTerm ->
                                                                                                                                pure ( chosen, neverTerm )
                                                                                                                            )
                                                                                                                )
                                                                                                    )
                                                                                        )
                                                                            )
                                                                )
                                                    )

                                        _ ->
                                            unknown "primitive choice was not a choice"

                                Nothing ->
                                    applyPrimitiveOperation view restricted
                        )
            )


applyPrimitiveOperation : String -> List Values.Value -> Work ( Values.Value, Term )
applyPrimitiveOperation view arguments =
    case Dict.get view Primitives.byView of
        Nothing ->
            unmodelledOperation view

        Just operation ->
            case operation of
                Add ->
                    case arguments of
                        [ left, right ] ->
                            expectNumbers left right
                                |> andThen
                                    (\( leftTerm, rightTerm ) ->
                                        solverAdd leftTerm rightTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Subtract ->
                    case arguments of
                        [ left, right ] ->
                            expectNumbers left right
                                |> andThen
                                    (\( leftTerm, rightTerm ) ->
                                        solverSubtract leftTerm rightTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Multiply ->
                    case arguments of
                        [ left, right ] ->
                            expectNumbers left right
                                |> andThen
                                    (\( leftTerm, rightTerm ) ->
                                        solverMultiply leftTerm rightTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Divide ->
                    case arguments of
                        [ left, right ] ->
                            expectNumbers left right
                                |> andThen
                                    (\( leftTerm, rightTerm ) ->
                                        solverDivide leftTerm rightTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Remainder ->
                    case arguments of
                        [ divisor, numerator ] ->
                            expectNumbers divisor numerator
                                |> andThen
                                    (\( divisorTerm, numeratorTerm ) ->
                                        solverRemainder divisorTerm numeratorTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Modulo ->
                    case arguments of
                        [ divisor, numerator ] ->
                            expectNumbers divisor numerator
                                |> andThen
                                    (\( divisorTerm, numeratorTerm ) ->
                                        solverModulo divisorTerm numeratorTerm
                                            |> map (\( value, neverFaults ) -> ( Values.Number value, neverFaults ))
                                    )

                        _ ->
                            unmodelledOperation view

                Not ->
                    case arguments of
                        [ value ] ->
                            expectBoolean value
                                |> andThen
                                    (\term ->
                                        solverNegate term
                                            |> map (\result -> ( Values.Boolean result, Yes ))
                                    )

                        _ ->
                            unmodelledOperation view

                And ->
                    case arguments of
                        [ left, right ] ->
                            expectBoolean left
                                |> andThen
                                    (\leftTerm ->
                                        expectBoolean right
                                            |> andThen
                                                (\rightTerm ->
                                                    solverAnd leftTerm rightTerm
                                                        |> map (\result -> ( Values.Boolean result, Yes ))
                                                )
                                    )

                        _ ->
                            unmodelledOperation view

                Or ->
                    case arguments of
                        [ left, right ] ->
                            expectBoolean left
                                |> andThen
                                    (\leftTerm ->
                                        expectBoolean right
                                            |> andThen
                                                (\rightTerm ->
                                                    solverOr leftTerm rightTerm
                                                        |> map (\result -> ( Values.Boolean result, Yes ))
                                                )
                                    )

                        _ ->
                            unmodelledOperation view

                Xor ->
                    case arguments of
                        [ left, right ] ->
                            expectBoolean left
                                |> andThen
                                    (\leftTerm ->
                                        expectBoolean right
                                            |> andThen
                                                (\rightTerm ->
                                                    solverExclusiveOr leftTerm rightTerm
                                                        |> map (\result -> ( Values.Boolean result, Yes ))
                                                )
                                    )

                        _ ->
                            unmodelledOperation view

                Equal ->
                    case arguments of
                        [ left, right ] ->
                            equalValues left right
                                |> map (\result -> ( Values.Boolean result, Yes ))

                        _ ->
                            unmodelledOperation view

                NotEqual ->
                    case arguments of
                        [ left, right ] ->
                            equalValues left right
                                |> andThen
                                    (\equal ->
                                        solverNegate equal
                                            |> map (\result -> ( Values.Boolean result, Yes ))
                                    )

                        _ ->
                            unmodelledOperation view

                Compare reverseArguments isInclusive ->
                    case arguments of
                        [ left, right ] ->
                            expectNumbers left right
                                |> andThen
                                    (\( leftTerm, rightTerm ) ->
                                        let
                                            compareTerms =
                                                if reverseArguments then
                                                    solverLess rightTerm leftTerm

                                                else
                                                    solverLess leftTerm rightTerm
                                        in
                                        compareTerms
                                            |> andThen
                                                (\isLess ->
                                                    if isInclusive then
                                                        solverNegate isLess
                                                            |> map (\result -> ( Values.Boolean result, Yes ))

                                                    else
                                                        pure ( Values.Boolean isLess, Yes )
                                                )
                                    )

                        _ ->
                            unmodelledOperation view

                Cons ->
                    case arguments of
                        [ head, Values.List tail ] ->
                            pure ( Values.List (head :: tail), Yes )

                        [ head, tail ] ->
                            pure ( Values.Cons head tail, Yes )

                        _ ->
                            unmodelledOperation view

                AnyResult ->
                    unmodelledOperation view

                SamplingOnly ->
                    unmodelledOperation view


{-| A function that has some of its arguments. It holds them, so it may fault when one of them may.
-}
partlyApplied :
    Int
    -> Bool
    -> (List Values.Value -> Work ( Values.Value, Term ))
    -> List Values.Value
    -> Work ( Values.Value, Term )
partlyApplied arity total behavior arguments =
    anyMayFault arguments
        |> map
            (\faults ->
                ( Values.Function (arity - List.length arguments)
                    (total && not faults)
                    (\remaining -> behavior (arguments ++ remaining))
                , Yes
                )
            )


{-| A reviewed kernel function that is given an opaque value and gives a value that is not opaque: when no argument may
fault, the result is any value of its type and there is no fault. Otherwise it is not modelled, as before.
-}
runOpaque : GlobalName -> String -> Type -> List Values.Value -> Work ( Values.Value, Term )
runOpaque callerName view result values =
    anyMayFault values
        |> andThen
            (\faults ->
                if faults then
                    unknown ("an argument to " ++ view ++ " may fault")

                else
                    let
                        called =
                            { callerName | name = view }
                    in
                    evaluateCall called values (arbitraryValue Set.empty result)
                        |> map (\value -> ( value, Yes ))
            )


evaluateExternal : GlobalName -> String -> Type -> Work Values.Value
evaluateExternal callerName view kind =
    gets (\state -> state.context)
        |> andThen
            (\context ->
                let
                    ( argumentTypes, result ) =
                        Types.split kind

                    argumentCount =
                        List.length argumentTypes

                    isOpaque =
                        case result of
                            Checked.Named name _ ->
                                Set.member (typeName name) context.opaque

                            _ ->
                                False

                    argumentIsOpaque argumentKind =
                        case argumentKind of
                            Checked.Named name _ ->
                                Set.member (typeName name) context.opaque

                            _ ->
                                False

                    hasOpaqueArgument =
                        List.any argumentIsOpaque argumentTypes
                in
                if Set.member view context.trusted then
                    case Dict.get view Primitives.byView of
                        Just AnyResult ->
                            let
                                called =
                                    { callerName | name = view }
                            in
                            pure
                                (Values.Function argumentCount
                                    True
                                    (\values ->
                                        evaluateCall called values (arbitraryValue Set.empty result)
                                            |> map (\value -> ( value, Yes ))
                                    )
                                )

                        _ ->
                            pure (Values.Function argumentCount False (applyPrimitive view))

                else if Set.member view context.reviewed && isOpaque then
                    if List.isEmpty argumentTypes then
                        freshOpaqueKnown False

                    else
                        pure
                            (Values.Function argumentCount
                                True
                                (\values ->
                                    anyMayFault values
                                        |> andThen
                                            (\faults ->
                                                freshOpaqueKnown faults |> map (\value -> ( value, Yes ))
                                            )
                                )
                            )

                else if Set.member view context.reviewed && hasOpaqueArgument then
                    pure (Values.Function argumentCount True (runOpaque callerName view result))

                else if isForeign context view && isAnyValue context argumentTypes result then
                    -- Written in .NET by somebody else: any value of its type, and another one each time.
                    if List.isEmpty argumentTypes then
                        arbitraryValue Set.empty result

                    else
                        pure
                            (Values.Function argumentCount
                                True
                                (\_ -> arbitraryValue Set.empty result |> map (\value -> ( value, Yes )))
                            )

                else
                    pure (Values.Function argumentCount False (applyPrimitive view))
            )


isForeign : Context -> String -> Bool
isForeign context view =
    not (Set.member view context.reviewed) && not (Dict.member view Primitives.byView)


{-| Whether a call can be taken as giving any value of its type, without a fault.
-}
isAnyValue : Context -> List Type -> Type -> Bool
isAnyValue context arguments result =
    not (isTask result) && List.all (isPlain context Set.empty) arguments


isTask : Type -> Bool
isTask kind =
    case kind of
        Checked.Named { home, name } _ ->
            name == "Task" && home.name == [ "Platform" ]

        _ ->
            False


{-| Whether a value of this type holds no function. With one, .NET could call it, and it could fault there.
-}
isPlain : Context -> Set String -> Type -> Bool
isPlain context active kind =
    case kind of
        Checked.Unit ->
            True

        Checked.Tuple items ->
            List.all (isPlain context active) items

        Checked.Record fields Nothing ->
            Dict.values fields |> List.all (isPlain context active)

        Checked.Named name arguments ->
            let
                now =
                    Set.insert (Model.typeKey kind) active

                plainCase definition ( _, fields ) =
                    List.all (Values.instantiate definition.parameters arguments >> isPlain context now) fields
            in
            Set.member (Model.typeKey kind) active
                || (List.all (isPlain context now) arguments
                        && not (Set.member (typeName name) context.opaque)
                        && (Dict.get (typeName name) context.types
                                |> Maybe.map (\definition -> List.all (plainCase definition) definition.cases)
                                |> Maybe.withDefault True
                           )
                   )

        _ ->
            False


evaluateFact : GlobalName -> List Values.Value -> Work ( Values.Value, Term )
evaluateFact fact values =
    if List.any isOpaqueValue values then
        evaluateCall fact values (solverFreshBoolean |> map Values.Boolean)
            |> andThen
                (\answer ->
                    gets (\state -> state.instantiating)
                        |> andThen
                            (\assembling ->
                                if assembling then
                                    pure ( answer, Yes )

                                else
                                    instantiate fact values
                                        |> andThen (\_ -> pure ( answer, Yes ))
                            )
                )

    else
        case findChoiceIndex values of
            Just index ->
                case listAt index values of
                    Just (Values.Choice condition whenTrue whenFalse) ->
                        gets (\state -> state.pathCondition)
                            |> andThen
                                (\path ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath
                                                    (evaluateFact fact (updateAt index whenTrue values))
                                                    |> andThen
                                                        (\( yes, yesNever ) ->
                                                            solverNegate condition
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath
                                                                                        (evaluateFact fact (updateAt index whenFalse values))
                                                                                        |> andThen
                                                                                            (\( no, noNever ) ->
                                                                                                chooseValue condition yes no
                                                                                                    |> andThen
                                                                                                        (\chosen ->
                                                                                                            solverChooseBoolean condition yesNever noNever
                                                                                                                |> andThen
                                                                                                                    (\neverTerm ->
                                                                                                                        pure ( chosen, neverTerm )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )
                                )

                    _ ->
                        unknown "a choice was expected"

            Nothing ->
                evaluateGlobal fact []
                    |> andThen
                        (\( head, headNever ) ->
                            applyFunction head values
                                |> andThen
                                    (\( value, applicationNever ) ->
                                        solverAnd headNever applicationNever
                                            |> andThen (\neverTerm -> pure ( value, neverTerm ))
                                    )
                        )


isWalk : Context -> GlobalName -> List Core.Expr -> Bool
isWalk context callee arguments =
    Dict.member (typeName callee) context.walks
        && not (Dict.member (typeName callee) context.contracts)
        && (case Dict.get (typeName callee) context.definitions of
                Just definition ->
                    case definition.body of
                        Core.Expr _ _ (Core.Lambda parameters _) ->
                            List.length parameters == List.length arguments

                        _ ->
                            False

                Nothing ->
                    False
           )


evaluateWalk :
    Model.Walk
    -> GlobalName
    -> Core.Expr
    -> Type
    -> List Values.Value
    -> Work ( Values.Value, Term )
evaluateWalk walk callee head kind values =
    case listAt walk.argument values of
        Nothing ->
            proverBug "a walk argument is missing"

        Just argumentValue ->
            gets (\state -> state.pathCondition)
                |> andThen
                    (\path ->
                        restrictValue path argumentValue
                            |> andThen
                                (\restricted ->
                                    case restricted of
                                        Values.Choice condition whenTrue whenFalse ->
                                            solverAnd path condition
                                                |> andThen
                                                    (\truePath ->
                                                        under truePath
                                                            (evaluateWalk walk callee head kind (updateAt walk.argument whenTrue values))
                                                            |> andThen
                                                                (\( yes, yesNever ) ->
                                                                    solverNegate condition
                                                                        |> andThen
                                                                            (\notCondition ->
                                                                                solverAnd path notCondition
                                                                                    |> andThen
                                                                                        (\falsePath ->
                                                                                            under falsePath
                                                                                                (evaluateWalk walk callee head kind (updateAt walk.argument whenFalse values))
                                                                                                |> andThen
                                                                                                    (\( no, noNever ) ->
                                                                                                        chooseValue condition yes no
                                                                                                            |> andThen
                                                                                                                (\chosen ->
                                                                                                                    solverChooseBoolean condition yesNever noNever
                                                                                                                        |> andThen
                                                                                                                            (\neverTerm ->
                                                                                                                                pure ( chosen, neverTerm )
                                                                                                                            )
                                                                                                                )
                                                                                                    )
                                                                                        )
                                                                            )
                                                                )
                                                    )

                                        Values.Opaque identity ->
                                            gets (\state -> Dict.get identity state.openedLists)
                                                |> andThen
                                                    (\known ->
                                                        case known of
                                                            Just openedValue ->
                                                                evaluateWalk walk
                                                                    callee
                                                                    head
                                                                    kind
                                                                    (updateAt walk.argument openedValue values)

                                                            Nothing ->
                                                                walkOpaque walk callee kind values
                                                    )

                                        _ ->
                                            evaluate callee Dict.empty head
                                                |> andThen
                                                    (\( headValue, headNever ) ->
                                                        applyFunction headValue values
                                                            |> andThen
                                                                (\( value, applicationNever ) ->
                                                                    solverAnd headNever applicationNever
                                                                        |> andThen
                                                                            (\neverTerm ->
                                                                                pure ( value, neverTerm )
                                                                            )
                                                                )
                                                    )
                                )
                    )


walkOpaque : Model.Walk -> GlobalName -> Type -> List Values.Value -> Work ( Values.Value, Term )
walkOpaque walk callee kind values =
    evaluateCall callee values (Values.anyOpened kind)
        |> andThen
            (\value ->
                if walk.isTotal then
                    pure ( value, Yes )

                else
                    evaluateCall
                        { callee | name = callee.name ++ "$ends" }
                        values
                        (solverFreshBoolean |> map Values.Boolean)
                        |> andThen expectBoolean
                        |> andThen (\neverTerm -> pure ( value, neverTerm ))
            )


instantiate : GlobalName -> List Values.Value -> Work ()
instantiate fact values =
    instantiateAt fact values 0


instantiateAt : GlobalName -> List Values.Value -> Int -> Work ()
instantiateAt fact values position =
    case listAt position values of
        Nothing ->
            pure ()

        Just value ->
            case value of
                Values.Opaque identity ->
                    gets (\state -> Dict.get identity state.produced)
                        |> andThen
                            (\found ->
                                case found of
                                    Just ( callee, arguments ) ->
                                        instantiateForCall fact values position value callee arguments
                                            |> andThen (\_ -> instantiateAt fact values (position + 1))

                                    Nothing ->
                                        instantiateAt fact values (position + 1)
                            )

                _ ->
                    instantiateAt fact values (position + 1)


instantiateForCall :
    GlobalName
    -> List Values.Value
    -> Int
    -> Values.Value
    -> GlobalName
    -> List Values.Value
    -> Work ()
instantiateForCall fact values position value callee arguments =
    let
        owner =
            if String.endsWith "$smaller" callee.name then
                { callee | name = String.dropRight 8 callee.name }

            else
                callee
    in
    gets (\state -> Dict.get (typeName owner) state.context.lemmas)
        |> andThen
            (\maybeLemmas ->
                case maybeLemmas of
                    Just lemmas ->
                        instantiateLemmas fact values position value arguments lemmas

                    Nothing ->
                        pure ()
            )


instantiateLemmas :
    GlobalName
    -> List Values.Value
    -> Int
    -> Values.Value
    -> List Values.Value
    -> List Model.Lemma
    -> Work ()
instantiateLemmas fact values position value arguments lemmas =
    case lemmas of
        [] ->
            pure ()

        lemma :: rest ->
            if lemma.predicate == fact && lemma.resultAt == position then
                instantiateLemma fact values value arguments lemma
                    |> andThen (\_ -> instantiateLemmas fact values position value arguments rest)

            else
                instantiateLemmas fact values position value arguments rest


instantiateLemma :
    GlobalName
    -> List Values.Value
    -> Values.Value
    -> List Values.Value
    -> Model.Lemma
    -> Work ()
instantiateLemma fact values value arguments lemma =
    let
        valueAt index =
            case listAt index values of
                Just found ->
                    pure found

                Nothing ->
                    proverBug "a lemma argument is missing"
    in
    eachWork valueAt lemma.fixedAt
        |> andThen
            (\fixedValues ->
                let
                    inputOf order =
                        case order of
                            Model.FixedValue index ->
                                fixedValues
                                    |> listAt index
                                    |> Maybe.map pure
                                    |> Maybe.withDefault (proverBug "a lemma argument is missing")

                            Model.CallArgument index ->
                                arguments
                                    |> listAt index
                                    |> Maybe.map pure
                                    |> Maybe.withDefault (proverBug "a lemma argument is missing")
                in
                eachWork inputOf lemma.order
                    |> andThen
                        (\inputs ->
                            modify (\state -> { state | instantiating = True })
                                |> andThen
                                    (\_ ->
                                        let
                                            check =
                                                under Yes
                                                    (evaluate lemma.name Dict.empty lemma.body
                                                        |> andThen
                                                            (\( body, _ ) ->
                                                                applyFunction body (inputs ++ [ value ])
                                                                    |> andThen
                                                                        (\( holds, _ ) ->
                                                                            expectBoolean holds
                                                                                |> andThen solverAssume
                                                                        )
                                                            )
                                                    )
                                        in
                                        ignoreUnknown check
                                            |> andThen (\_ -> pure ())
                                            |> withFinally (\state -> { state | instantiating = False })
                                    )
                        )
            )


evaluateContract :
    GlobalName
    -> Type
    -> List Values.Value
    -> Work ( Values.Value, Term )
evaluateContract callee result values =
    let
        key =
            typeName callee
    in
    gets (\state -> Set.member key state.contractsBeingOpened)
        |> andThen
            (\isOpen ->
                if isOpen then
                    unknown "a contract predicate depends cyclically on its function"

                else
                    modify (\state -> { state | contractsBeingOpened = Set.insert key state.contractsBeingOpened })
                        |> andThen
                            (\_ ->
                                evaluateContractBody callee result values
                                    |> withFinally
                                        (\state ->
                                            { state | contractsBeingOpened = Set.remove key state.contractsBeingOpened }
                                        )
                            )
            )


evaluateContractBody :
    GlobalName
    -> Type
    -> List Values.Value
    -> Work ( Values.Value, Term )
evaluateContractBody callee result values =
    evaluateCall callee values (arbitraryValue Set.empty result)
        |> andThen
            (\value ->
                let
                    recordProduced =
                        case value of
                            Values.Opaque identity ->
                                modify
                                    (\state ->
                                        { state | produced = Dict.insert identity ( callee, values ) state.produced }
                                    )

                            _ ->
                                pure ()
                in
                recordProduced
                    |> andThen
                        (\_ ->
                            gets (\state -> Dict.get (typeName callee) state.context.contracts |> Maybe.withDefault [])
                                |> andThen (\contracts -> contractLoop callee value values contracts Yes Yes Yes)
                        )
            )


contractLoop :
    GlobalName
    -> Values.Value
    -> List Values.Value
    -> List ( Core.Expr, Core.Expr )
    -> Term
    -> Term
    -> Term
    -> Work ( Values.Value, Term )
contractLoop callee value allValues contracts neverFaults requiresHold ensuresHold =
    case contracts of
        [] ->
            gets (\state -> state.pathCondition)
                |> andThen
                    (\path ->
                        solverAnd path requiresHold
                            |> andThen
                                (\pathRequires ->
                                    solverNegate pathRequires
                                        |> andThen
                                            (\notPathRequires ->
                                                solverOr notPathRequires ensuresHold
                                                    |> andThen
                                                        (\assumption ->
                                                            solverAssume assumption
                                                                |> andThen (\_ -> pure ( value, neverFaults ))
                                                        )
                                            )
                                )
                    )

        ( requires, ensures ) :: rest ->
            let
                (Core.Expr requiresType _ _) =
                    requires

                inputCount =
                    Types.split requiresType |> Tuple.first |> List.length

                inputs =
                    List.take inputCount allValues
            in
            evaluate callee Dict.empty requires
                |> andThen
                    (\( predicate, predicateNever ) ->
                        applyFunction predicate inputs
                            |> andThen
                                (\( conditionValue, applicationNever ) ->
                                    expectBoolean conditionValue
                                        |> andThen
                                            (\conditionTerm ->
                                                solverAnd applicationNever conditionTerm
                                                    |> andThen
                                                        (\innerFault ->
                                                            solverAnd predicateNever innerFault
                                                                |> andThen
                                                                    (\innerNever ->
                                                                        solverAnd neverFaults innerNever
                                                                            |> andThen
                                                                                (\nextNever ->
                                                                                    solverAnd requiresHold conditionTerm
                                                                                        |> andThen
                                                                                            (\nextRequires ->
                                                                                                evaluate callee Dict.empty ensures
                                                                                                    |> andThen
                                                                                                        (\( promise, promiseNever ) ->
                                                                                                            applyFunction promise (inputs ++ [ value ])
                                                                                                                |> andThen
                                                                                                                    (\( promiseValue, promiseApplicationNever ) ->
                                                                                                                        expectBoolean promiseValue
                                                                                                                            |> andThen
                                                                                                                                (\promiseTerm ->
                                                                                                                                    solverAnd promiseApplicationNever promiseTerm
                                                                                                                                        |> andThen
                                                                                                                                            (\promiseInner ->
                                                                                                                                                solverAnd promiseNever promiseInner
                                                                                                                                                    |> andThen
                                                                                                                                                        (\combinedPromiseNever ->
                                                                                                                                                            solverAnd ensuresHold combinedPromiseNever
                                                                                                                                                                |> andThen
                                                                                                                                                                    (\nextEnsures ->
                                                                                                                                                                        contractLoop callee value allValues rest nextNever nextRequires nextEnsures
                                                                                                                                                                    )
                                                                                                                                                        )
                                                                                                                                            )
                                                                                                                                )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                            )
                                )
                    )


{-| The body of a function, and for one that is written in another language the types that it is used with here. What it
gives is any value of its type, so the type has to be known.
-}
takenFor : List Type -> Core.Definition -> Core.Expr
takenFor instantiation { quantified, body } =
    let
        instantiated =
            Values.instantiate quantified instantiation

        (Core.Expr kind site form) =
            body
    in
    case form of
        Core.External _ _ ->
            Core.Expr (instantiated kind) site form

        -- One that the compiler gives something of the program, such as the constructors of a type.
        Core.Apply (Core.Expr headKind headSite ((Core.External _ _) as head)) arguments ->
            Core.Expr (instantiated kind) site (Core.Apply (Core.Expr (instantiated headKind) headSite head) arguments)

        _ ->
            body


evaluateGlobal : GlobalName -> List Type -> Work ( Values.Value, Term )
evaluateGlobal callee instantiation =
    let
        key =
            ( typeName callee, List.map Model.typeKey instantiation )
    in
    gets (\state -> Dict.get key state.globalValues)
        |> andThen
            (\known ->
                case known of
                    Just cached ->
                        pure cached

                    Nothing ->
                        definitionBody callee
                            |> andThen
                                (\definition ->
                                    under Yes (evaluate callee Dict.empty (takenFor instantiation definition))
                                        |> andThen
                                            (\value ->
                                                modify
                                                    (\state ->
                                                        { state | globalValues = Dict.insert key value state.globalValues }
                                                    )
                                                    |> andThen (\_ -> pure value)
                                            )
                                )
            )


evaluateConditional :
    (Core.Expr -> Work ( Values.Value, Term ))
    -> Core.Expr
    -> Core.Expr
    -> Core.Expr
    -> Work ( Values.Value, Term )
evaluateConditional evaluateExpression conditionExpr whenTrueExpr whenFalseExpr =
    evaluateExpression conditionExpr
        |> andThen
            (\( conditionValue, conditionNever ) ->
                expectBoolean conditionValue
                    |> andThen
                        (\conditionTerm ->
                            gets (\state -> state.pathCondition)
                                |> andThen
                                    (\path ->
                                        solverCertainly path conditionTerm
                                            |> andThen
                                                (\certain ->
                                                    case certain of
                                                        Just True ->
                                                            solverAnd path conditionTerm
                                                                |> andThen
                                                                    (\truePath ->
                                                                        under truePath (evaluateExpression whenTrueExpr)
                                                                            |> andThen
                                                                                (\( value, branchNever ) ->
                                                                                    solverAnd conditionNever branchNever
                                                                                        |> andThen
                                                                                            (\neverTerm ->
                                                                                                pure ( value, neverTerm )
                                                                                            )
                                                                                )
                                                                    )

                                                        Just False ->
                                                            solverNegate conditionTerm
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath (evaluateExpression whenFalseExpr)
                                                                                        |> andThen
                                                                                            (\( value, branchNever ) ->
                                                                                                solverAnd conditionNever branchNever
                                                                                                    |> andThen
                                                                                                        (\neverTerm ->
                                                                                                            pure ( value, neverTerm )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )

                                                        Nothing ->
                                                            solverAnd path conditionTerm
                                                                |> andThen
                                                                    (\truePath ->
                                                                        under truePath (evaluateExpression whenTrueExpr)
                                                                            |> andThen
                                                                                (\( whenTrue, trueNever ) ->
                                                                                    solverNegate conditionTerm
                                                                                        |> andThen
                                                                                            (\notCondition ->
                                                                                                solverAnd path notCondition
                                                                                                    |> andThen
                                                                                                        (\falsePath ->
                                                                                                            under falsePath (evaluateExpression whenFalseExpr)
                                                                                                                |> andThen
                                                                                                                    (\( whenFalse, falseNever ) ->
                                                                                                                        chooseValue conditionTerm whenTrue whenFalse
                                                                                                                            |> andThen
                                                                                                                                (\chosen ->
                                                                                                                                    solverChooseBoolean conditionTerm trueNever falseNever
                                                                                                                                        |> andThen
                                                                                                                                            (\chosenNever ->
                                                                                                                                                solverAnd conditionNever chosenNever
                                                                                                                                                    |> andThen
                                                                                                                                                        (\neverTerm ->
                                                                                                                                                            pure ( chosen, neverTerm )
                                                                                                                                                        )
                                                                                                                                            )
                                                                                                                                )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                )
                                    )
                        )
            )


evaluateUpdate :
    (Core.Expr -> Work ( Values.Value, Term ))
    -> Core.Expr
    -> List ( String, Core.Expr )
    -> Work ( Values.Value, Term )
evaluateUpdate evaluateExpression target fields =
    evaluateExpression target
        |> andThen
            (\( targetValue, targetNever ) ->
                evaluateAll evaluateExpression (List.map Tuple.second fields)
                    |> andThen
                        (\( values, fieldsNever ) ->
                            let
                                labels =
                                    List.map Tuple.first fields

                                replace previous =
                                    case previous of
                                        Values.Record old ->
                                            let
                                                updated =
                                                    List.map2
                                                        (\label value record -> Dict.insert label value record)
                                                        labels
                                                        values
                                                        |> List.foldl (\change record -> change record) old
                                            in
                                            pure (Values.Record updated)

                                        _ ->
                                            unknown "record replacement is not modelled"
                            in
                            mapChoices replace targetValue
                                |> andThen
                                    (\newTarget ->
                                        solverAnd targetNever fieldsNever
                                            |> andThen
                                                (\neverTerm -> pure ( newTarget, neverTerm ))
                                    )
                        )
            )


bindingDescriptions : List Core.Binding -> Maybe (List ( Int, List Core.Parameter, Core.Expr ))
bindingDescriptions bindings =
    case bindings of
        [] ->
            Just []

        (Core.Binding local _ _ bindingBody) :: rest ->
            case bindingBody of
                Core.Expr _ _ (Core.Lambda parameters body) ->
                    bindingDescriptions rest
                        |> Maybe.map ((::) ( local, parameters, body ))

                _ ->
                    Nothing


buildRecursiveScope :
    GlobalName
    -> Dict Int Values.Value
    -> List ( Int, List Core.Parameter, Core.Expr )
    -> Dict Int Values.Value
buildRecursiveScope name environment descriptions =
    descriptions
        |> List.foldl
            (\( local, parameters, body ) scope ->
                let
                    value =
                        Values.Function (List.length parameters)
                            False
                            (\values ->
                                evaluate name
                                    (bindArguments (buildRecursiveScope name environment descriptions) parameters values)
                                    body
                            )
                in
                Dict.insert local value scope
            )
            environment


bindSequence :
    GlobalName
    -> Dict Int Values.Value
    -> List Core.Binding
    -> Term
    -> Work ( Dict Int Values.Value, Term )
bindSequence name environment bindings neverSoFar =
    case bindings of
        [] ->
            pure ( environment, neverSoFar )

        (Core.Binding local _ _ bindingBody) :: rest ->
            evaluate name environment bindingBody
                |> andThen
                    (\( value, neverFaults ) ->
                        let
                            nextScope =
                                Dict.insert local value environment
                        in
                        solverAnd neverSoFar neverFaults
                            |> andThen
                                (\nextNever ->
                                    bindSequence name nextScope rest nextNever
                                )
                    )


evaluateBindings :
    GlobalName
    -> Dict Int Values.Value
    -> Core.Group
    -> Core.Expr
    -> Work ( Values.Value, Term )
evaluateBindings name environment group body =
    case group of
        Core.Group isRecursive bindings ->
            if isRecursive then
                case bindingDescriptions bindings of
                    Nothing ->
                        unknown "recursive local binding is not a function"

                    Just descriptions ->
                        let
                            scope =
                                buildRecursiveScope name environment descriptions
                        in
                        evaluate name scope body
                            |> andThen
                                (\( value, bodyNever ) ->
                                    solverAnd Yes bodyNever
                                        |> andThen (\neverTerm -> pure ( value, neverTerm ))
                                )

            else
                bindSequence name environment bindings Yes
                    |> andThen
                        (\( scope, bindingsNever ) ->
                            evaluate name scope body
                                |> andThen
                                    (\( value, bodyNever ) ->
                                        solverAnd bindingsNever bodyNever
                                            |> andThen (\neverTerm -> pure ( value, neverTerm ))
                                    )
                        )


otherwiseMissing : Maybe Core.Tree -> Bool
otherwiseMissing otherwise =
    case otherwise of
        Nothing ->
            True

        Just _ ->
            False


evaluateMatch :
    GlobalName
    -> Dict Int Values.Value
    -> Type
    -> Core.Expr
    -> Core.Tree
    -> List Core.Branch
    -> Work ( Values.Value, Term )
evaluateMatch name environment kind subjectExpr tree branches =
    evaluate name environment subjectExpr
        |> andThen
            (\( subjectValue, subjectNever ) ->
                gets (\state -> state.pathCondition)
                    |> andThen
                        (\path ->
                            decideMatch name environment kind subjectValue branches path tree
                                |> andThen
                                    (\( value, matchNever ) ->
                                        solverAnd subjectNever matchNever
                                            |> andThen (\neverTerm -> pure ( value, neverTerm ))
                                    )
                        )
            )


decideMatch :
    GlobalName
    -> Dict Int Values.Value
    -> Type
    -> Values.Value
    -> List Core.Branch
    -> Term
    -> Core.Tree
    -> Work ( Values.Value, Term )
decideMatch name environment kind subject branches condition tree =
    case tree of
        Core.Leaf index places ->
            case listAt index branches of
                Just (Core.Branch parameters branchBody) ->
                    under condition
                        (restrictValue condition subject
                            |> andThen
                                (\restricted ->
                                    eachWork (readPlace restricted) places
                                        |> andThen
                                            (\arguments ->
                                                evaluate name (bindArguments environment parameters arguments) branchBody
                                            )
                                )
                        )

                Nothing ->
                    proverBug "a match branch is missing"

        Core.Switch at cases otherwise ->
            matchAlternatives name environment kind subject branches condition at cases otherwise

        Core.Stuck fault ->
            proverBug ("a match is stuck: " ++ fault)


matchAlternatives :
    GlobalName
    -> Dict Int Values.Value
    -> Type
    -> Values.Value
    -> List Core.Branch
    -> Term
    -> Core.Place
    -> List ( Core.Test, Core.Tree )
    -> Maybe Core.Tree
    -> Work ( Values.Value, Term )
matchAlternatives name environment kind subject branches condition at cases otherwise =
    case cases of
        [] ->
            case otherwise of
                Just tree ->
                    decideMatch name environment kind subject branches condition tree

                Nothing ->
                    gets (\state -> state.context.isStep)
                        |> andThen
                            (\isStep ->
                                if not isStep then
                                    unknown "an exhaustive match had no reachable case"

                                else
                                    under condition
                                        (notePathAsImpossible
                                            |> andThen (\_ -> impossiblePart kind)
                                        )
                                        |> andThen (\value -> pure ( value, Yes ))
                            )

        ( test, tree ) :: remaining ->
            under condition
                (restrictValue condition subject
                    |> andThen
                        (\restricted ->
                            readPlace restricted at
                                |> andThen (\atValue -> patternMatches test atValue)
                        )
                )
                |> andThen
                    (\conditionHolds ->
                        solverCertainly condition conditionHolds
                            |> andThen
                                (\certain ->
                                    case certain of
                                        Just True ->
                                            solverAnd condition conditionHolds
                                                |> andThen
                                                    (\nextCondition ->
                                                        decideMatch name environment kind subject branches nextCondition tree
                                                    )

                                        Just False ->
                                            matchAlternatives name environment kind subject branches condition at remaining otherwise

                                        Nothing ->
                                            if List.isEmpty remaining && otherwiseMissing otherwise then
                                                solverAnd condition conditionHolds
                                                    |> andThen
                                                        (\nextCondition ->
                                                            decideMatch name environment kind subject branches nextCondition tree
                                                        )

                                            else
                                                solverAnd condition conditionHolds
                                                    |> andThen
                                                        (\trueCondition ->
                                                            decideMatch name environment kind subject branches trueCondition tree
                                                                |> andThen
                                                                    (\( whenTrue, trueNever ) ->
                                                                        solverNegate conditionHolds
                                                                            |> andThen
                                                                                (\notHolds ->
                                                                                    solverAnd condition notHolds
                                                                                        |> andThen
                                                                                            (\falseCondition ->
                                                                                                matchAlternatives name environment kind subject branches falseCondition at remaining otherwise
                                                                                                    |> andThen
                                                                                                        (\( whenFalse, falseNever ) ->
                                                                                                            chooseValue conditionHolds whenTrue whenFalse
                                                                                                                |> andThen
                                                                                                                    (\chosen ->
                                                                                                                        solverChooseBoolean conditionHolds trueNever falseNever
                                                                                                                            |> andThen
                                                                                                                                (\neverTerm ->
                                                                                                                                    pure ( chosen, neverTerm )
                                                                                                                                )
                                                                                                                    )
                                                                                                        )
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                )
                    )


assumeRulePairs : List Type -> List Values.Value -> Work ()
assumeRulePairs kinds values =
    case ( kinds, values ) of
        ( [], [] ) ->
            pure ()

        ( kind :: otherKinds, value :: otherValues ) ->
            assumeRules kind value
                |> andThen (\_ -> assumeRulePairs otherKinds otherValues)

        ( _, _ ) ->
            pure ()


assumeRecordFields : List ( String, Type ) -> Dict String Values.Value -> Work ()
assumeRecordFields fields values =
    case fields of
        [] ->
            pure ()

        ( label, kind ) :: rest ->
            case Dict.get label values of
                Just value ->
                    assumeRules kind value
                        |> andThen (\_ -> assumeRecordFields rest values)

                Nothing ->
                    assumeRecordFields rest values


assumeRules : Type -> Values.Value -> Work ()
assumeRules kind value =
    gets (\state -> state.pathCondition)
        |> andThen
            (\path ->
                restrictValue path value
                    |> andThen
                        (\restricted ->
                            case restricted of
                                Values.Choice condition whenTrue whenFalse ->
                                    solverAnd path condition
                                        |> andThen
                                            (\truePath ->
                                                under truePath (assumeRules kind whenTrue)
                                                    |> andThen
                                                        (\_ ->
                                                            solverNegate condition
                                                                |> andThen
                                                                    (\notCondition ->
                                                                        solverAnd path notCondition
                                                                            |> andThen
                                                                                (\falsePath ->
                                                                                    under falsePath (assumeRules kind whenFalse)
                                                                                        |> andThen (\_ -> pure ())
                                                                                )
                                                                    )
                                                        )
                                            )

                                other ->
                                    assumeRulesFor kind other
                        )
            )


assumeRulesFor : Type -> Values.Value -> Work ()
assumeRulesFor kind value =
    gets (\state -> ( state.context, state.root.name ))
        |> andThen
            (\( context, rootName ) ->
                let
                    rules =
                        Dict.get (Model.typeKey kind) context.inputRules |> Maybe.withDefault []
                in
                assumeEachRule rootName value rules
                    |> andThen
                        (\_ ->
                            case ( kind, value ) of
                                ( Checked.Tuple kinds, Values.Product values ) ->
                                    assumeRulePairs kinds values

                                ( Checked.Record fields _, Values.Record values ) ->
                                    assumeRecordFields (Dict.toList fields) values

                                ( Checked.Named name instantiation, Values.Case constructor values ) ->
                                    case Dict.get (typeName name) context.types of
                                        Just definition ->
                                            case
                                                definition.cases
                                                    |> List.filter (\( original, _ ) -> original == constructor)
                                                    |> List.head
                                            of
                                                Just ( _, fields ) ->
                                                    assumeRulePairs
                                                        (List.map
                                                            (Values.instantiate definition.parameters instantiation)
                                                            fields
                                                        )
                                                        values

                                                Nothing ->
                                                    proverBug "a constructor is missing"

                                        Nothing ->
                                            pure ()

                                ( _, _ ) ->
                                    pure ()
                        )
            )


assumeEachRule : GlobalName -> Values.Value -> List Core.Expr -> Work ()
assumeEachRule rootName value rules =
    case rules of
        [] ->
            pure ()

        rule :: rest ->
            evaluate rootName Dict.empty rule
                |> andThen
                    (\( predicate, predicateNever ) ->
                        applyFunction predicate [ value ]
                            |> andThen
                                (\( result, applicationNever ) ->
                                    gets (\state -> state.pathCondition)
                                        |> andThen
                                            (\path ->
                                                solverNegate path
                                                    |> andThen
                                                        (\notPath ->
                                                            expectBoolean result
                                                                |> andThen
                                                                    (\condition ->
                                                                        solverAnd applicationNever condition
                                                                            |> andThen
                                                                                (\inner ->
                                                                                    solverAnd predicateNever inner
                                                                                        |> andThen
                                                                                            (\right ->
                                                                                                solverOr notPath right
                                                                                                    |> andThen solverAssume
                                                                                            )
                                                                                )
                                                                    )
                                                        )
                                                    |> andThen (\_ -> assumeEachRule rootName value rest)
                                            )
                                )
                    )


fromInput : Model.Shape -> Work Values.Value
fromInput shape =
    case shape.form of
        Model.WholeSlot slot ->
            pure (Values.Number (inputTerm slot))

        Model.TextSlot slot ->
            let
                key =
                    -slot - 1
            in
            (case shape.kind of
                Checked.Named name [ item ] ->
                    if isListKind name [ item ] then
                        modify (\state -> { state | listsOf = Dict.insert key item state.listsOf })

                    else
                        pure ()

                Checked.Named name [] ->
                    if isStringType name then
                        isText key

                    else
                        pure ()

                _ ->
                    pure ()
            )
                |> andThen (\_ -> pure (Values.Opaque key))

        Model.BitSlot slot ->
            pure (Values.Boolean (inputTerm slot))

        Model.UnitShape ->
            pure Values.Unit

        Model.TupleShape items ->
            eachWork fromInput items |> map Values.Product

        Model.RecordShape fields ->
            eachWork
                (\( label, field ) ->
                    fromInput field |> map (\value -> ( label, value ))
                )
                fields
                |> map (\pairs -> Values.Record (Dict.fromList pairs))

        Model.CaseShape constructor _ items ->
            eachWork fromInput items |> map (Values.Case constructor)

        Model.NilShape ->
            pure (Values.List [])

        Model.ConsShape head tail ->
            fromInput tail
                |> andThen
                    (mapChoices
                        (\tailValue ->
                            fromInput head
                                |> map
                                    (\headValue ->
                                        case tailValue of
                                            Values.List rest ->
                                                Values.List (headValue :: rest)

                                            _ ->
                                                Values.Cons headValue tailValue
                                    )
                        )
                    )

        Model.SelectShape slot whenFalse whenTrue ->
            fromInput whenTrue
                |> andThen
                    (\trueValue ->
                        fromInput whenFalse
                            |> andThen
                                (\falseValue ->
                                    chooseValue (inputTerm slot) trueValue falseValue
                                )
                    )

        Model.PickShape _ _ ->
            unknown "recursive inputs are sampled, not proved by induction"

        Model.CallShape _ _ ->
            unknown "recursive inputs are sampled, not proved by induction"

        Model.FunctionShape keys result _ ->
            modify (\state -> { state | functionInputs = state.functionInputs + 1 })
                |> andThen
                    (\_ ->
                        gets (\state -> ( state.functionInputs, state.root.name ))
                            |> andThen
                                (\( count, rootName ) ->
                                    let
                                        identity =
                                            { rootName | name = "$inputFunction/" ++ String.fromInt count }
                                    in
                                    pure
                                        (Values.Function (List.length keys)
                                            False
                                            (\arguments ->
                                                evaluateCall identity arguments (arbitraryValue Set.empty result.kind)
                                                    |> andThen
                                                        (\value ->
                                                            assumeRules result.kind value
                                                                |> andThen (\_ -> pure ( value, Yes ))
                                                        )
                                            )
                                        )
                                )
                    )


evaluate : GlobalName -> Dict Int Values.Value -> Core.Expr -> Work ( Values.Value, Term )
evaluate name environment expression state =
    case expression of
        Core.Expr _ site _ ->
            let
                placed =
                    { state | currentPlace = ( name, site ) }

                used =
                    placed.workUsed + 1

                counted =
                    { placed | workUsed = used }
            in
            if used > 20000 then
                Err
                    ( { name = name
                      , site = site
                      , reason = Model.Unsupported "symbolic evaluation exceeds the 20000-step bound"
                      }
                    , counted
                    )

            else if
                counted.evaluationDepth
                    >= 256
                    || (counted.evaluationDepth >= 128 && not (isFunction expression))
            then
                tooDeep expression counted

            else
                let
                    entered =
                        { counted | evaluationDepth = counted.evaluationDepth + 1 }
                in
                case evaluateForm name environment expression entered of
                    Ok ( value, after ) ->
                        Ok ( value, { after | evaluationDepth = after.evaluationDepth - 1 } )

                    Err ( stop, after ) ->
                        Err ( stop, { after | evaluationDepth = after.evaluationDepth - 1 } )


{-| A function goes no deeper by itself. Its call does.
-}
isFunction : Core.Expr -> Bool
isFunction (Core.Expr kind _ _) =
    case kind of
        Checked.Function _ _ ->
            True

        _ ->
            False


{-| Calls that never seem to end. Under a condition they are not followed further: any value will do there, and the
question
is also whether that condition can ever hold. So a proof says that it can't.
-}
tooDeep : Core.Expr -> Work ( Values.Value, Term )
tooDeep (Core.Expr kind _ _) state =
    let
        ( name, site ) =
            state.currentPlace

        stop =
            { name = name
            , site = site
            , reason = Model.Unsupported "symbolic evaluation has no established bound (128 levels / 20000 steps)"
            }
    in
    if state.pathCondition == Yes then
        Err ( stop, state )

    else
        (notePathAsImpossible |> andThen (\_ -> impossiblePart kind) |> map (\value -> ( value, Yes )))
            { state | notFollowed = Just stop }


evaluateForm : GlobalName -> Dict Int Values.Value -> Core.Expr -> Work ( Values.Value, Term )
evaluateForm name environment expression =
    case expression of
        Core.Expr kind _ form ->
            case form of
                Core.Constant constant ->
                    fromConstant constant
                        |> andThen (\value -> pure ( value, Yes ))

                Core.Local local _ ->
                    gets (\state -> Dict.get local environment)
                        |> andThen
                            (\found ->
                                case found of
                                    Just value ->
                                        pure ( value, Yes )

                                    Nothing ->
                                        proverBug "a local is missing"
                            )

                Core.Global callee instantiation ->
                    gets (\state -> state.context)
                        |> andThen
                            (\context ->
                                if Dict.member (typeName callee) context.contracts then
                                    let
                                        ( argumentTypes, result ) =
                                            Types.split kind
                                    in
                                    pure
                                        ( Values.Function (List.length argumentTypes)
                                            False
                                            (evaluateContract callee result)
                                        , Yes
                                        )

                                else
                                    evaluateGlobal callee instantiation
                            )

                Core.External view _ ->
                    evaluateExternal name view kind
                        |> andThen (\value -> pure ( value, Yes ))

                Core.Constructor constructor _ ->
                    if constructor.arity == 0 then
                        pure ( Values.Case constructor [], Yes )

                    else
                        pure
                            ( Values.Function constructor.arity
                                True
                                (\values -> pure ( Values.Case constructor values, Yes ))
                            , Yes
                            )

                Core.Lambda parameters body ->
                    pure
                        ( Values.Function (List.length parameters)
                            False
                            (\values ->
                                evaluate name (bindArguments environment parameters values) body
                            )
                        , Yes
                        )

                Core.Apply headExpr argumentExprs ->
                    evaluateApplication name environment kind headExpr argumentExprs

                Core.If condition whenTrue whenFalse ->
                    evaluateConditional (evaluate name environment) condition whenTrue whenFalse

                Core.Negate target ->
                    evaluate name environment target
                        |> andThen
                            (\( targetValue, targetNever ) ->
                                expectNumber targetValue
                                    |> andThen
                                        (\number ->
                                            solverSubtract (Whole "0") number
                                                |> andThen
                                                    (\( result, negationNever ) ->
                                                        solverAnd targetNever negationNever
                                                            |> andThen
                                                                (\neverTerm ->
                                                                    pure ( Values.Number result, neverTerm )
                                                                )
                                                    )
                                        )
                            )

                Core.Tuple items ->
                    evaluateAll (evaluate name environment) items
                        |> map (\( values, neverFaults ) -> ( Values.Product values, neverFaults ))

                Core.ListOf items ->
                    evaluateAll (evaluate name environment) items
                        |> map (\( values, neverFaults ) -> ( Values.List values, neverFaults ))

                Core.Record fields ->
                    evaluateAll (evaluate name environment) (List.map Tuple.second fields)
                        |> map
                            (\( values, neverFaults ) ->
                                let
                                    labels =
                                        List.map Tuple.first fields

                                    record =
                                        List.map2 Tuple.pair labels values |> Dict.fromList
                                in
                                ( Values.Record record, neverFaults )
                            )

                Core.Update target fields ->
                    evaluateUpdate (evaluate name environment) target fields

                Core.Part target step ->
                    evaluate name environment target
                        |> andThen
                            (\( targetValue, targetNever ) ->
                                project kind targetValue step
                                    |> andThen (\projected -> pure ( projected, targetNever ))
                            )

                Core.Let group body ->
                    evaluateBindings name environment group body

                Core.Match subject tree branches ->
                    evaluateMatch name environment kind subject tree branches

                Core.Impossible fault ->
                    proverBug ("an expression is impossible: " ++ fault)


evaluateApplication :
    GlobalName
    -> Dict Int Values.Value
    -> Type
    -> Core.Expr
    -> List Core.Expr
    -> Work ( Values.Value, Term )
evaluateApplication name environment kind headExpr argumentExprs =
    gets (\state -> state.context)
        |> andThen
            (\context ->
                case headExpr of
                    Core.Expr _ _ (Core.Global callee _) ->
                        if Set.member (typeName callee) context.facts then
                            evaluateAll (evaluate name environment) argumentExprs
                                |> andThen
                                    (\( values, argumentsNever ) ->
                                        evaluateFact callee values
                                            |> andThen
                                                (\( value, applicationNever ) ->
                                                    solverAnd argumentsNever applicationNever
                                                        |> andThen
                                                            (\neverTerm ->
                                                                pure ( value, neverTerm )
                                                            )
                                                )
                                    )

                        else if isWalk context callee argumentExprs then
                            case Dict.get (typeName callee) context.walks of
                                Just walk ->
                                    evaluateAll (evaluate name environment) argumentExprs
                                        |> andThen
                                            (\( values, argumentsNever ) ->
                                                evaluateWalk walk callee headExpr kind values
                                                    |> andThen
                                                        (\( value, applicationNever ) ->
                                                            solverAnd argumentsNever applicationNever
                                                                |> andThen
                                                                    (\neverTerm ->
                                                                        pure ( value, neverTerm )
                                                                    )
                                                        )
                                            )

                                Nothing ->
                                    proverBug "a walk is missing"

                        else
                            evaluateGeneralApplication name environment headExpr argumentExprs

                    _ ->
                        evaluateGeneralApplication name environment headExpr argumentExprs
            )


evaluateGeneralApplication :
    GlobalName
    -> Dict Int Values.Value
    -> Core.Expr
    -> List Core.Expr
    -> Work ( Values.Value, Term )
evaluateGeneralApplication name environment headExpr argumentExprs =
    evaluate name environment headExpr
        |> andThen
            (\( head, headNever ) ->
                evaluateAll (evaluate name environment) argumentExprs
                    |> andThen
                        (\( arguments, argumentsNever ) ->
                            applyFunction head arguments
                                |> andThen
                                    (\( value, applicationNever ) ->
                                        solverAnd argumentsNever applicationNever
                                            |> andThen
                                                (\applicationAnd ->
                                                    solverAnd headNever applicationAnd
                                                        |> andThen
                                                            (\neverTerm ->
                                                                pure ( value, neverTerm )
                                                            )
                                                )
                                    )
                        )
            )


evaluateAll :
    (Core.Expr -> Work ( Values.Value, Term ))
    -> List Core.Expr
    -> Work ( List Values.Value, Term )
evaluateAll evaluateExpression expressions =
    eachWork evaluateExpression expressions
        |> andThen
            (\results ->
                let
                    values =
                        List.map Tuple.first results

                    faults =
                        List.map Tuple.second results
                in
                conjoinFaults faults Yes
                    |> map (\neverFaults -> ( values, neverFaults ))
            )


conjoinFaults : List Term -> Term -> Work Term
conjoinFaults faults holds =
    case faults of
        [] ->
            pure holds

        fault :: rest ->
            solverAnd holds fault
                |> andThen (\next -> conjoinFaults rest next)


{-| The rule fails when the violation holds. `notFollowed` is a place where the paths go on without end.
-}
type alias Question =
    { violation : Term, hasFunctionInputs : Bool, terms : Terms, notFollowed : Maybe Values.Stop }


question :
    Context
    -> Core.Definition
    -> Plan
    -> Result ( GlobalName, Int, Model.Reason ) Question
question context root plan =
    let
        bits =
            plan.bits
                |> List.map
                    (\isBit ->
                        if isBit then
                            1

                        else
                            64
                    )
                |> List.sum

        textCount =
            Set.size (Inputs.texts plan)

        work =
            if bits - 64 * textCount > 4096 then
                unknown "symbolic inputs exceed 4096 bits"

            else
                eachWork fromInput plan.arguments
                    |> andThen
                        (\values ->
                            evaluate root.name Dict.empty root.body
                                |> andThen
                                    (\( head, headNever ) ->
                                        applyFunction head values
                                            |> andThen
                                                (\( value, applicationNever ) ->
                                                    gets (\state -> state.takenAsImpossible)
                                                        |> andThen
                                                            (\taken ->
                                                                expectBoolean value
                                                                    |> andThen
                                                                        (\valueTerm ->
                                                                            solverAnd applicationNever valueTerm
                                                                                |> andThen
                                                                                    (\applicationAnd ->
                                                                                        solverAnd headNever applicationAnd
                                                                                            |> andThen
                                                                                                (\headAnd ->
                                                                                                    solverNegate headAnd
                                                                                                        |> andThen
                                                                                                            (\notHead ->
                                                                                                                solverOr taken notHead
                                                                                                                    |> andThen
                                                                                                                        (\violation ->
                                                                                                                            gets (\state -> state.functionInputs)
                                                                                                                                |> andThen
                                                                                                                                    (\functionInputs ->
                                                                                                                                        pure
                                                                                                                                            { violation = violation
                                                                                                                                            , hasFunctionInputs = functionInputs > 0
                                                                                                                                            }
                                                                                                                                    )
                                                                                                                        )
                                                                                                            )
                                                                                                )
                                                                                    )
                                                                        )
                                                            )
                                                )
                                    )
                        )
    in
    case work (initial context root) of
        Err ( stop, _ ) ->
            Err ( stop.name, stop.site, stop.reason )

        Ok ( answer, final ) ->
            Ok
                { violation = answer.violation
                , hasFunctionInputs = answer.hasFunctionInputs
                , terms = final.terms
                , notFollowed = final.notFollowed
                }
