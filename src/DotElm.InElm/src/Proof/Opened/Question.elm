module Proof.Opened.Question exposing (questionText)

import Checked exposing (GlobalName, Type(..), arrows)
import Core exposing (Binding(..), Constant(..), Definition, Expr(..), Form(..), Group(..), Step(..))
import Dict exposing (Dict)
import Proof.Opened.Evaluate
import Proof.Opened.Sorts
import Proof.Opened.Types
    exposing
        ( Evaluation
        , Failure
        , Goal(..)
        , Library
        , Pending
        , Promise
        , Shape(..)
        , State
        , Stop
        , Value(..)
        , Work
        , emptySorts
        , fail
        , sameType
        , typeNameOf
        )
import Proof.Opened.Values
import Set exposing (Set)
import Types


initialState : Library -> List Promise -> Goal -> State
initialState library proved goal =
    { library = library
    , proved = proved
    , goal = goal
    , sorts = emptySorts
    , lines = []
    , shared = Dict.empty
    , conjuncts = Dict.empty
    , negations = Dict.empty
    , testers = Dict.empty
    , ranged = Set.empty
    , declared = Set.empty
    , texts = Dict.empty
    , instances = Dict.empty
    , ending = Dict.empty
    , calls = Dict.empty
    , order = []
    , probed = Set.empty
    , known = Dict.empty
    , cases = Dict.empty
    , count = 0
    , work = 0
    , depth = 0
    , nesting = 0
    , smallerCallsOf = Nothing
    , openedWhen = "true"
    }


sameName : GlobalName -> GlobalName -> Bool
sameName left right =
    typeNameOf left == typeNameOf right


anyMany : String -> List Type -> State -> ( List Value, State )
anyMany prefix types state =
    case types of
        [] ->
            ( [], state )

        kind :: rest ->
            let
                ( value, afterOne ) =
                    Proof.Opened.Values.any prefix kind state

                ( others, afterRest ) =
                    anyMany prefix rest afterOne
            in
            ( value :: others, afterRest )


listAt : Int -> List value -> Maybe value
listAt index items =
    items |> List.drop index |> List.head


replaceAt : Int -> value -> List value -> List value
replaceAt index replacement items =
    case items of
        [] ->
            []

        item :: rest ->
            if index == 0 then
                replacement :: rest

            else
                item :: replaceAt (index - 1) replacement rest


smallerRule :
    Value
    -> List Value
    -> Int
    -> Value
    -> String
    -> Int
    -> Int
    -> Type
    -> Work ()
smallerRule head items index valueItem nameText number at fieldKind state =
    if sameType fieldKind (valueKind valueItem) then
        case Proof.Opened.Values.isCase valueItem number state of
            Err stop ->
                Err stop

            Ok ( isThis, afterCase ) ->
                case Proof.Opened.Values.part valueItem nameText number at fieldKind afterCase of
                    ( smaller, afterPart ) ->
                        Proof.Opened.Values.nowhere
                            (\current ->
                                case Proof.Opened.Evaluate.apply head (replaceAt index smaller items) current of
                                    Err stop ->
                                        Err stop

                                    Ok ( applied, afterApply ) ->
                                        case Proof.Opened.Values.negate isThis afterApply of
                                            ( negated, afterNegate ) ->
                                                case Proof.Opened.Values.text applied.value afterNegate of
                                                    Err stop ->
                                                        Err stop

                                                    Ok ( holdsText, afterText ) ->
                                                        let
                                                            ( bothText, afterBoth ) =
                                                                Proof.Opened.Values.both applied.fine holdsText afterText

                                                            ( eitherText, afterEither ) =
                                                                Proof.Opened.Values.either negated bothText afterBoth
                                                        in
                                                        Ok ( (), Proof.Opened.Values.claim eitherText afterEither )
                            )
                            afterPart

    else
        Ok ( (), state )


smallerFields :
    Value
    -> List Value
    -> Int
    -> Value
    -> String
    -> Int
    -> List Type
    -> Int
    -> Work ()
smallerFields head items index valueItem nameText number parts at state =
    case listAt at parts of
        Nothing ->
            Ok ( (), state )

        Just fieldKind ->
            case smallerRule head items index valueItem nameText number at fieldKind state of
                Err stop ->
                    Err stop

                Ok ( (), after ) ->
                    smallerFields head items index valueItem nameText number parts (at + 1) after


smallerCases :
    Value
    -> List Value
    -> Int
    -> Value
    -> String
    -> List (List Type)
    -> Int
    -> Work ()
smallerCases head items index valueItem nameText allCases number state =
    case listAt number allCases of
        Nothing ->
            Ok ( (), state )

        Just parts ->
            case smallerFields head items index valueItem nameText number parts 0 state of
                Err stop ->
                    Err stop

                Ok ( (), after ) ->
                    smallerCases head items index valueItem nameText allCases (number + 1) after


smallerItems : Value -> List Value -> Int -> Work ()
smallerItems head items index state =
    case listAt index items of
        Nothing ->
            Ok ( (), state )

        Just valueItem ->
            case valueItem of
                Value record ->
                    case record.shape of
                        TermShape nameText ->
                            case Proof.Opened.Sorts.cases state.library record.kind of
                                Just allCases ->
                                    case smallerCases head items index valueItem nameText allCases 0 state of
                                        Err stop ->
                                            Err stop

                                        Ok ( (), after ) ->
                                            smallerItems head items (index + 1) after

                                Nothing ->
                                    smallerItems head items (index + 1) state

                        _ ->
                            smallerItems head items (index + 1) state


valueKind : Value -> Type
valueKind (Value record) =
    record.kind


ruleStep : Bool -> Definition -> Work ()
ruleStep isInductive rule state =
    case rule.body of
        Expr bodyType _ _ ->
            let
                variables =
                    List.map (\variable -> Variable variable.id) rule.quantified
            in
            case Proof.Opened.Evaluate.refer rule.name variables bodyType state of
                Err stop ->
                    Err stop

                Ok ( headEvaluation, afterHead ) ->
                    let
                        ( arguments, _ ) =
                            Types.split bodyType

                        ( items, afterItems ) =
                            anyMany "x" arguments afterHead
                    in
                    case
                        if List.isEmpty items then
                            Ok ( headEvaluation.value, "true", afterItems )

                        else
                            case Proof.Opened.Evaluate.apply headEvaluation.value items afterItems of
                                Err stop ->
                                    Err stop

                                Ok ( applied, after ) ->
                                    Ok ( applied.value, applied.fine, after )
                    of
                        Err stop ->
                            Err stop

                        Ok ( value, fine, afterValue ) ->
                            case Proof.Opened.Values.text value afterValue of
                                Err stop ->
                                    Err stop

                                Ok ( valueText, afterText ) ->
                                    let
                                        ( inner, afterInner ) =
                                            Proof.Opened.Values.both fine valueText afterText

                                        ( bothHead, afterBothHead ) =
                                            Proof.Opened.Values.both headEvaluation.fine inner afterInner

                                        ( negated, afterNegate ) =
                                            Proof.Opened.Values.negate bothHead afterBothHead

                                        afterClaim =
                                            Proof.Opened.Values.claim negated afterNegate
                                    in
                                    if isInductive then
                                        smallerItems headEvaluation.value items 0 afterClaim

                                    else
                                        Ok ( (), afterClaim )


claimRequires :
    List Expr
    -> GlobalName
    -> List Type
    -> List Value
    -> State
    -> Result Stop State
claimRequires requires function types items state =
    let
        step predicate result =
            case result of
                Err stop ->
                    Err stop

                Ok current ->
                    case Proof.Opened.Evaluate.holdsFor predicate function types items current of
                        Err stop ->
                            Err stop

                        Ok ( held, after ) ->
                            Ok (Proof.Opened.Values.claim held after)
    in
    List.foldl step (Ok state) requires


computePromiseValue :
    GlobalName
    -> List Type
    -> List Value
    -> Type
    -> State
    -> Result Stop ( Value, String, State )
computePromiseValue function types items result state =
    if Set.member (typeNameOf function) state.library.recursive then
        case Proof.Opened.Evaluate.nameCall function types items result state of
            Err stop ->
                Err stop

            Ok ( named, afterName ) ->
                let
                    afterClear =
                        { afterName | order = state.order }

                    afterSmaller =
                        { afterClear | smallerCallsOf = Just function }
                in
                case Proof.Opened.Evaluate.openCall function types items afterSmaller of
                    Err stop ->
                        Err stop

                    Ok ( opened, afterOpen ) ->
                        let
                            afterNone =
                                { afterOpen | smallerCallsOf = Nothing }
                        in
                        case Proof.Opened.Values.equal named.value opened.value afterNone of
                            Err stop ->
                                Err stop

                            Ok ( sameText, afterEqual ) ->
                                let
                                    afterClaim =
                                        Proof.Opened.Values.claim sameText afterEqual
                                in
                                if named.fine /= "true" then
                                    let
                                        ( shared, afterShare ) =
                                            Proof.Opened.Values.share
                                                "Bool"
                                                ("(= " ++ named.fine ++ " " ++ opened.fine ++ ")")
                                                afterClaim
                                    in
                                    Ok ( named.value, opened.fine, Proof.Opened.Values.claim shared afterShare )

                                else
                                    Ok ( named.value, opened.fine, afterClaim )

    else
        case Proof.Opened.Evaluate.openCall function types items state of
            Err stop ->
                Err stop

            Ok ( opened, after ) ->
                Ok ( opened.value, opened.fine, after )


promiseNeeded : Pending -> List Expr -> State -> Result Stop ( String, State )
promiseNeeded pending requires state =
    let
        step predicate result =
            case result of
                Err stop ->
                    Err stop

                Ok ( fine, current ) ->
                    case Proof.Opened.Evaluate.holdsFor predicate pending.function pending.given pending.arguments current of
                        Err stop ->
                            Err stop

                        Ok ( held, after ) ->
                            let
                                ( next, afterBoth ) =
                                    Proof.Opened.Values.both fine held after
                            in
                            Ok ( next, afterBoth )
    in
    List.foldl step (Ok ( "true", state )) requires


promiseStep : String -> Pending -> Promise -> State -> Result Stop State
promiseStep when pending item state =
    let
        work =
            Proof.Opened.Values.nowhere
                (\current ->
                    case promiseNeeded pending item.requires current of
                        Err stop ->
                            Err stop

                        Ok ( needed, afterNeeded ) ->
                            case
                                Proof.Opened.Evaluate.holdsFor
                                    item.ensures
                                    pending.function
                                    pending.given
                                    (pending.arguments ++ [ pending.result ])
                                    afterNeeded
                            of
                                Err stop ->
                                    Err stop

                                Ok ( holds, afterHolds ) ->
                                    let
                                        ( assumed, afterAssumed ) =
                                            Proof.Opened.Values.both when needed afterHolds
                                    in
                                    case Proof.Opened.Values.negate assumed afterAssumed of
                                        ( negated, afterNegate ) ->
                                            let
                                                ( bothText, afterBoth ) =
                                                    Proof.Opened.Values.both pending.ends holds afterNegate

                                                ( eitherText, afterEither ) =
                                                    Proof.Opened.Values.either negated bothText afterBoth
                                            in
                                            Ok ( (), Proof.Opened.Values.claim eitherText afterEither )
                )
                state
    in
    case work of
        Ok ( (), after ) ->
            Ok after

        Err stop ->
            Ok stop.state


openPendingStep : String -> State -> Result Stop State
openPendingStep key state =
    case Dict.get key state.calls of
        Nothing ->
            Ok state

        Just pending ->
            let
                before =
                    state.smallerCallsOf

                marked =
                    { state | calls = Dict.insert key { pending | isOpened = True } state.calls }

                withSmaller =
                    if pending.isSmaller then
                        { marked | smallerCallsOf = Just pending.function, openedWhen = pending.smallerWhen }

                    else
                        marked

                work =
                    Proof.Opened.Values.nowhere
                        (\current ->
                            case Proof.Opened.Evaluate.openCall pending.function pending.given pending.arguments current of
                                Err stop ->
                                    Err stop

                                Ok ( opened, afterOpen ) ->
                                    case Proof.Opened.Values.equal pending.result opened.value afterOpen of
                                        Err stop ->
                                            Err stop

                                        Ok ( sameText, afterEqual ) ->
                                            let
                                                afterClaim =
                                                    Proof.Opened.Values.claim sameText afterEqual
                                            in
                                            if pending.ends /= "true" then
                                                let
                                                    ( shared, afterShare ) =
                                                        Proof.Opened.Values.share
                                                            "Bool"
                                                            ("(= " ++ pending.ends ++ " " ++ opened.fine ++ ")")
                                                            afterClaim
                                                in
                                                Ok ( (), Proof.Opened.Values.claim shared afterShare )

                                            else
                                                Ok ( (), afterClaim )
                        )
                        withSmaller
            in
            case work of
                Ok ( (), after ) ->
                    Ok { after | smallerCallsOf = before, openedWhen = "true" }

                Err stop ->
                    let
                        afterStop =
                            stop.state
                    in
                    Ok { afterStop | smallerCallsOf = before, openedWhen = "true" }


promisesForProved : Pending -> List Promise -> State -> Result Stop State
promisesForProved pending promises state =
    case promises of
        [] ->
            Ok state

        item :: rest ->
            if sameName item.function pending.function then
                case promiseStep "true" pending item state of
                    Err stop ->
                        Err stop

                    Ok after ->
                        promisesForProved pending rest after

            else
                promisesForProved pending rest state


promisesFor : Pending -> State -> Result Stop State
promisesFor pending state =
    case promisesForProved pending state.proved state of
        Err stop ->
            Err stop

        Ok afterProved ->
            case state.goal of
                PromiseGoal item ->
                    if pending.isSmaller && sameName item.function pending.function then
                        promiseStep pending.smallerWhen pending item afterProved

                    else
                        Ok afterProved

                _ ->
                    Ok afterProved


stepRound : Int -> State -> Result Stop State
stepRound round state =
    let
        keys =
            state.order
                |> List.filter
                    (\key ->
                        case Dict.get key state.calls of
                            Just pending ->
                                pending.depth <= round && not pending.isOpened

                            Nothing ->
                                False
                    )

        afterDepth =
            { state | depth = round + 1 }
    in
    runStepKeys keys afterDepth


runStepKeys : List String -> State -> Result Stop State
runStepKeys keys state =
    case keys of
        [] ->
            Ok state

        key :: rest ->
            case Dict.get key state.calls of
                Nothing ->
                    runStepKeys rest state

                Just pending ->
                    case promisesFor pending state of
                        Err stop ->
                            Err stop

                        Ok afterPromises ->
                            case openPendingStep key afterPromises of
                                Err stop ->
                                    Err stop

                                Ok afterOpen ->
                                    runStepKeys rest afterOpen


stateOfPromise : Promise -> Work ()
stateOfPromise item state =
    case Dict.get (typeNameOf item.function) state.library.definitions of
        Nothing ->
            fail "a promise of a value" state

        Just definition ->
            case definition.body of
                Expr bodyType _ bodyForm ->
                    let
                        ( arguments, resultType ) =
                            Types.split bodyType

                        parameterCount =
                            case bodyForm of
                                Lambda parameters _ ->
                                    Ok (List.length parameters)

                                _ ->
                                    Err "a promise of a value"
                    in
                    case parameterCount of
                        Err reason ->
                            fail reason state

                        Ok count ->
                            let
                                ( items, afterItems ) =
                                    anyMany "x" (List.take count arguments) state

                                result =
                                    arrows (List.drop count arguments) resultType

                                types =
                                    List.map (\variable -> Variable variable.id) definition.quantified
                            in
                            case claimRequires item.requires item.function types items afterItems of
                                Err stop ->
                                    Err stop

                                Ok afterRequires ->
                                    case computePromiseValue item.function types items result afterRequires of
                                        Err stop ->
                                            Err stop

                                        Ok ( value, fine, afterValue ) ->
                                            case
                                                Proof.Opened.Evaluate.holdsFor
                                                    item.ensures
                                                    item.function
                                                    types
                                                    (items ++ [ value ])
                                                    afterValue
                                            of
                                                Err stop ->
                                                    Err stop

                                                Ok ( holds, afterHolds ) ->
                                                    let
                                                        ( bothText, afterBoth ) =
                                                            Proof.Opened.Values.both fine holds afterHolds

                                                        ( negated, afterNegate ) =
                                                            Proof.Opened.Values.negate bothText afterBoth

                                                        afterClaim =
                                                            Proof.Opened.Values.claim negated afterNegate
                                                    in
                                                    Ok ( (), afterClaim )


startGoal : Goal -> Work ()
startGoal goal state =
    case goal of
        RuleGoal rule ->
            ruleStep False rule state

        InductiveGoal rule ->
            ruleStep True rule state

        PromiseGoal item ->
            stateOfPromise item state


runRounds : Int -> Int -> State -> Result Failure State
runRounds steps round state =
    if round >= steps then
        Ok state

    else
        case stepRound round state of
            Err stop ->
                Err stop.reason

            Ok afterStep ->
                runRounds steps (round + 1) (Proof.Opened.Values.addLine "(check-sat)" afterStep)


questionText : Library -> List Promise -> Goal -> Int -> Result Failure String
questionText library proved goal steps =
    case startGoal goal (initialState library proved goal) of
        Err stop ->
            Err stop.reason

        Ok ( (), afterStart ) ->
            let
                afterCheck =
                    Proof.Opened.Values.addLine "(check-sat)" afterStart
            in
            case runRounds steps 0 afterCheck of
                Err reason ->
                    Err reason

                Ok final ->
                    let
                        declarations =
                            Proof.Opened.Sorts.declarations final.sorts

                        lines =
                            List.reverse final.lines
                    in
                    Ok (String.join "\n" (declarations ++ lines))
