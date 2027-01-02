module Proof.Opened.Evaluate exposing
    ( apply
    , evaluate
    , holdsFor
    , nameCall
    , openCall
    , refer
    )

import Checked exposing (GlobalName, Type(..), arrows, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Constant(..)
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Proof.Opened.Big
import Proof.Opened.Placed
import Proof.Opened.PlainLists
import Proof.Opened.Sorts
import Proof.Opened.Types
    exposing
        ( Bound(..)
        , Closure(..)
        , Evaluation
        , Failure
        , Given
        , Library
        , Pending
        , Scope
        , Shape(..)
        , State
        , Stop
        , Value(..)
        , Work
        , andThen
        , fail
        , intType
        , sameType
        , typeNameOf
        )
import Proof.Opened.Values
import Set exposing (Set)
import Types


maximumCalls : Int
maximumCalls =
    400


concrete : Given -> Type -> Type
concrete given kind =
    if Dict.isEmpty given then
        kind

    else
        Types.substitute
            (\id -> Dict.get id given |> Maybe.withDefault (Variable id))
            kind


zipPairs : List first -> List second -> List ( first, second )
zipPairs first second =
    List.map2 Tuple.pair first second


sortState : Type -> State -> ( String, State )
sortState kind state =
    let
        ( sort, next ) =
            Proof.Opened.Sorts.ofKind state.library kind state.sorts
    in
    ( sort, { state | sorts = next } )


scopeOf : GlobalName -> List Type -> Library -> Result Failure Scope
scopeOf name types library =
    case Dict.get (typeNameOf name) library.definitions of
        Nothing ->
            Err "a function that is not known"

        Just definition ->
            let
                pairs =
                    zipPairs (List.map (\variable -> variable.id) definition.quantified) types

                given =
                    List.foldl (\( id, kind ) found -> Dict.insert id kind found) Dict.empty pairs
            in
            Ok { locals = Dict.empty, given = given }


bind : Scope -> List Parameter -> List Value -> Scope
bind scope parameters values =
    List.foldl
        (\( parameter, value ) current ->
            { current | locals = Dict.insert parameter.local (BoundValue value) current.locals }
        )
        scope
        (zipPairs parameters values)


evaluateLocal : Scope -> Bound -> List Type -> Work Evaluation
evaluateLocal _ bound types state =
    case bound of
        BoundValue value ->
            Ok ( { value = value, fine = "true" }, state )

        GenericBound home binding ->
            case binding of
                Binding _ _ quantified body ->
                    let
                        given =
                            zipPairs quantified types
                                |> List.foldl
                                    (\( variable, kind ) found -> Dict.insert variable.id kind found)
                                    home.given
                    in
                    evaluate { home | given = given } body state


evaluateAll : Scope -> List Expr -> State -> Result Stop ( ( List Value, String ), State )
evaluateAll scope items state =
    case Proof.Opened.Values.eachWork (\item current -> evaluate scope item current) items state of
        Err stop ->
            Err stop

        Ok ( evaluations, afterArguments ) ->
            let
                step evaluation ( combinedFine, currentState ) =
                    let
                        ( nextFine, afterBoth ) =
                            Proof.Opened.Values.both combinedFine evaluation.fine currentState
                    in
                    ( nextFine, afterBoth )

                ( finalFine, finalState ) =
                    List.foldl step ( "true", afterArguments ) evaluations

                values =
                    List.map .value evaluations
            in
            Ok ( ( values, finalFine ), finalState )


evaluate : Scope -> Expr -> Work Evaluation
evaluate scope expression state =
    case expression of
        Expr typeHere _ form ->
            let
                kind =
                    concrete scope.given typeHere
            in
            evaluateForm scope kind form state


evaluateForm : Scope -> Type -> Form -> Work Evaluation
evaluateForm scope kind form state =
    case form of
        Constant constant ->
            case Proof.Opened.Values.written kind constant state of
                Err stop ->
                    Err stop

                Ok ( value, afterArguments ) ->
                    Ok ( { value = value, fine = "true" }, afterArguments )

        Local local types ->
            case Dict.get local scope.locals of
                Just bound ->
                    evaluateLocal scope bound (List.map (concrete scope.given) types) state

                Nothing ->
                    fail "a local that is not known" state

        Global name types ->
            refer name (List.map (concrete scope.given) types) kind state

        External view _ ->
            if List.isEmpty (Tuple.first (Types.split kind)) then
                Proof.Opened.Values.primitive view [] kind state

            else
                Ok
                    ( { value = Value { kind = kind, shape = FunctionShape (ExternalClosure view) }
                      , fine = "true"
                      }
                    , state
                    )

        Constructor constructor _ ->
            if constructor.arity == 0 then
                Ok
                    ( { value = Value { kind = kind, shape = CaseShape constructor [] }
                      , fine = "true"
                      }
                    , state
                    )

            else
                Ok
                    ( { value = Value { kind = kind, shape = FunctionShape (ConstructorClosure constructor) }
                      , fine = "true"
                      }
                    , state
                    )

        Core.Tuple items ->
            case evaluateAll scope items state of
                Err stop ->
                    Err stop

                Ok ( ( values, fine ), afterArguments ) ->
                    Ok ( { value = Value { kind = kind, shape = ProductShape values }, fine = fine }, afterArguments )

        ListOf items ->
            case evaluateAll scope items state of
                Err stop ->
                    Err stop

                Ok ( ( values, fine ), afterArguments ) ->
                    let
                        listValue =
                            List.foldr
                                (\headValue tailValue -> Value { kind = kind, shape = ConsShape headValue tailValue })
                                (Value { kind = kind, shape = NilShape })
                                values
                    in
                    Ok ( { value = listValue, fine = fine }, afterArguments )

        Core.Record fields ->
            case evaluateAll scope (List.map Tuple.second fields) state of
                Err stop ->
                    Err stop

                Ok ( ( values, fine ), afterArguments ) ->
                    let
                        labels =
                            List.map Tuple.first fields

                        recordValue =
                            Dict.fromList (zipPairs labels values)

                        built =
                            Value { kind = kind, shape = RecordShape recordValue }
                    in
                    Ok ( { value = built, fine = fine }, afterArguments )

        Update target fields ->
            update scope target fields state

        Part target step ->
            case evaluate scope target state of
                Err stop ->
                    Err stop

                Ok ( targetEvaluation, afterTarget ) ->
                    case Proof.Opened.Values.select targetEvaluation.value step kind afterTarget of
                        Err stop ->
                            Err stop

                        Ok ( selected, afterSelect ) ->
                            Ok ( { value = selected, fine = targetEvaluation.fine }, afterSelect )

        Lambda parameters body ->
            Ok
                ( { value = Value { kind = kind, shape = FunctionShape (LambdaClosure scope parameters body) }
                  , fine = "true"
                  }
                , state
                )

        Apply head items ->
            case evaluate scope head state of
                Err stop ->
                    Err stop

                Ok ( headEvaluation, afterHead ) ->
                    case evaluateAll scope items afterHead of
                        Err stop ->
                            Err stop

                        Ok ( ( argumentValues, itemsFine ), afterItems ) ->
                            case apply headEvaluation.value argumentValues afterItems of
                                Err stop ->
                                    Err stop

                                Ok ( applied, afterApply ) ->
                                    let
                                        ( inner, afterInner ) =
                                            Proof.Opened.Values.both itemsFine applied.fine afterApply

                                        ( fine, afterFine ) =
                                            Proof.Opened.Values.both headEvaluation.fine inner afterInner
                                    in
                                    Ok ( { value = applied.value, fine = fine }, afterFine )

        Negate target ->
            case evaluate scope target state of
                Err stop ->
                    Err stop

                Ok ( targetEvaluation, afterTarget ) ->
                    case targetEvaluation.value of
                        Value record ->
                            if sameType record.kind intType then
                                case Proof.Opened.Values.text targetEvaluation.value afterTarget of
                                    Err stop ->
                                        Err stop

                                    Ok ( writtenTarget, afterText ) ->
                                        case Proof.Opened.Values.calculate "-" Proof.Opened.Big.subtract "0" writtenTarget afterText of
                                            Err stop ->
                                                Err stop

                                            Ok ( ( calculated, fits ), afterCalculate ) ->
                                                let
                                                    ( fine, afterFine ) =
                                                        Proof.Opened.Values.both targetEvaluation.fine fits afterCalculate
                                                in
                                                Ok ( { value = calculated, fine = fine }, afterFine )

                            else
                                fail "a number that is no Int" afterTarget

        If condition yes no ->
            case evaluate scope condition state of
                Err stop ->
                    Err stop

                Ok ( conditionEvaluation, afterCondition ) ->
                    case Proof.Opened.Values.text conditionEvaluation.value afterCondition of
                        Err stop ->
                            Err stop

                        Ok ( conditionText, afterText ) ->
                            case
                                branch conditionText
                                    (\current -> evaluate scope yes current)
                                    (\current -> evaluate scope no current)
                                    afterText
                            of
                                Err stop ->
                                    Err stop

                                Ok ( chosen, afterBranch ) ->
                                    let
                                        ( fine, afterFine ) =
                                            Proof.Opened.Values.both conditionEvaluation.fine chosen.fine afterBranch
                                    in
                                    Ok ( { value = chosen.value, fine = fine }, afterFine )

        Let group body ->
            case group of
                Group True _ ->
                    fail "a function inside another one that calls itself" state

                Group False bindings ->
                    case bindLocals bindings scope "true" state of
                        Err stop ->
                            Err stop

                        Ok ( ( boundScope, bindFine ), afterBind ) ->
                            case evaluate boundScope body afterBind of
                                Err stop ->
                                    Err stop

                                Ok ( bodyEvaluation, afterBody ) ->
                                    let
                                        ( fine, afterFine ) =
                                            Proof.Opened.Values.both bindFine bodyEvaluation.fine afterBody
                                    in
                                    Ok ( { value = bodyEvaluation.value, fine = fine }, afterFine )

        Match subject tree branches ->
            case evaluate scope subject state of
                Err stop ->
                    Err stop

                Ok ( subjectEvaluation, afterSubject ) ->
                    case decide scope subjectEvaluation.value branches tree afterSubject of
                        Err stop ->
                            Err stop

                        Ok ( decided, afterDecide ) ->
                            let
                                ( fine, afterFine ) =
                                    Proof.Opened.Values.both subjectEvaluation.fine decided.fine afterDecide
                            in
                            Ok ( { value = decided.value, fine = fine }, afterFine )

        Impossible fault ->
            fail fault state


bindLocals :
    List Binding
    -> Scope
    -> String
    -> State
    -> Result Stop ( ( Scope, String ), State )
bindLocals bindings scope fine state =
    case bindings of
        [] ->
            Ok ( ( scope, fine ), state )

        binding :: rest ->
            case bindLocal scope binding state of
                Err stop ->
                    Err stop

                Ok ( ( nextScope, nextFine ), afterArguments ) ->
                    let
                        ( combined, afterBoth ) =
                            Proof.Opened.Values.both fine nextFine afterArguments
                    in
                    bindLocals rest nextScope combined afterBoth


bindLocal : Scope -> Binding -> State -> Result Stop ( ( Scope, String ), State )
bindLocal scope binding state =
    case binding of
        Binding local _ quantified body ->
            if List.isEmpty quantified then
                case evaluate scope body state of
                    Err stop ->
                        Err stop

                    Ok ( evaluation, afterArguments ) ->
                        Ok
                            ( ( { scope | locals = Dict.insert local (BoundValue evaluation.value) scope.locals }
                              , evaluation.fine
                              )
                            , afterArguments
                            )

            else
                case body of
                    Expr _ _ (Lambda _ _) ->
                        Ok
                            ( ( { scope | locals = Dict.insert local (GenericBound scope binding) scope.locals }
                              , "true"
                              )
                            , state
                            )

                    _ ->
                        fail "a local value of any type" state


branch : String -> Work Evaluation -> Work Evaluation -> Work Evaluation
branch condition yes no state =
    case Proof.Opened.Values.settled condition state of
        "true" ->
            yes state

        "false" ->
            no state

        _ ->
            case Proof.Opened.Values.under condition True yes state of
                Err stop ->
                    Err stop

                Ok ( yesEvaluation, afterYes ) ->
                    case Proof.Opened.Values.under condition False no afterYes of
                        Err stop ->
                            Err stop

                        Ok ( noEvaluation, afterNo ) ->
                            case Proof.Opened.Values.merge condition yesEvaluation.value noEvaluation.value afterNo of
                                Err stop ->
                                    Err stop

                                Ok ( merged, afterMerge ) ->
                                    let
                                        ( fine, afterFine ) =
                                            Proof.Opened.Values.choose "Bool" condition yesEvaluation.fine noEvaluation.fine afterMerge
                                    in
                                    Ok ( { value = merged, fine = fine }, afterFine )


update : Scope -> Expr -> List ( String, Expr ) -> Work Evaluation
update scope target fields state =
    case evaluate scope target state of
        Err stop ->
            Err stop

        Ok ( targetEvaluation, afterTarget ) ->
            case evaluateAll scope (List.map Tuple.second fields) afterTarget of
                Err stop ->
                    Err stop

                Ok ( ( values, othersFine ), afterValues ) ->
                    case oldRecordFields targetEvaluation.value afterValues of
                        Err stop ->
                            Err stop

                        Ok ( old, afterOld ) ->
                            let
                                step ( ( label, _ ), value ) found =
                                    Dict.insert label value found

                                all =
                                    List.foldl step old (zipPairs fields values)

                                built =
                                    case targetEvaluation.value of
                                        Value record ->
                                            Value { record | shape = RecordShape all }

                                ( fine, afterFine ) =
                                    Proof.Opened.Values.both targetEvaluation.fine othersFine afterOld
                            in
                            Ok ( { value = built, fine = fine }, afterFine )


oldRecordFields : Value -> State -> Result Stop ( Dict String Value, State )
oldRecordFields value state =
    case value of
        Value record ->
            case ( record.shape, record.kind ) of
                ( RecordShape fields, _ ) ->
                    Ok ( fields, state )

                ( _, Checked.Record labels Nothing ) ->
                    let
                        step ( label, _ ) result =
                            case result of
                                Err stop ->
                                    Err stop

                                Ok ( fields, current ) ->
                                    case Proof.Opened.Values.field value label current of
                                        Err stop ->
                                            Err stop

                                        Ok ( fieldValue, afterArguments ) ->
                                            Ok ( Dict.insert label fieldValue fields, afterArguments )
                    in
                    List.foldl step (Ok ( Dict.empty, state )) (Dict.toList labels)

                ( _, _ ) ->
                    fail "a record of which the fields are not all known" state


atPlace : Scope -> Value -> Place -> Work Value
atPlace scope subject place state =
    case place of
        SubjectPlace ->
            Ok ( subject, state )

        PartPlace inner step kind ->
            case atPlace scope subject inner state of
                Err stop ->
                    Err stop

                Ok ( found, afterArguments ) ->
                    Proof.Opened.Values.select found step (concrete scope.given kind) afterArguments


holds : Scope -> Value -> Place -> Test -> Work String
holds scope subject place test state =
    case test of
        CaseTest constructor ->
            case atPlace scope subject place state of
                Err stop ->
                    Err stop

                Ok ( found, afterArguments ) ->
                    Proof.Opened.Values.isCase found constructor.index afterArguments

        NilTest ->
            case atPlace scope subject place state of
                Err stop ->
                    Err stop

                Ok ( found, afterArguments ) ->
                    Proof.Opened.Values.isCase found 0 afterArguments

        ConsTest ->
            case atPlace scope subject place state of
                Err stop ->
                    Err stop

                Ok ( found, afterArguments ) ->
                    Proof.Opened.Values.isCase found 1 afterArguments

        ConstantTest constant ->
            case atPlace scope subject place state of
                Err stop ->
                    Err stop

                Ok ( found, afterFound ) ->
                    case found of
                        Value record ->
                            case Proof.Opened.Values.written record.kind constant afterFound of
                                Err stop ->
                                    Err stop

                                Ok ( written, afterWritten ) ->
                                    Proof.Opened.Values.equal found written afterWritten


decide : Scope -> Value -> List Branch -> Tree -> Work Evaluation
decide scope subject branches tree state =
    case tree of
        Leaf index places ->
            case listAt index branches of
                Nothing ->
                    fail "a branch that is not known" state

                Just (Branch parameters body) ->
                    case Proof.Opened.Values.eachWork (\place current -> atPlace scope subject place current) places state of
                        Err stop ->
                            Err stop

                        Ok ( argumentValues, afterPlaces ) ->
                            evaluate (bind scope parameters argumentValues) body afterPlaces

        Switch _ [ ( _, lastTree ) ] Nothing ->
            decide scope subject branches lastTree state

        Switch _ [] (Just otherwise) ->
            decide scope subject branches otherwise state

        Switch _ [] Nothing ->
            fail "a match without cases" state

        Switch place (( test, chosen ) :: others) otherwise ->
            case holds scope subject place test state of
                Err stop ->
                    Err stop

                Ok ( condition, afterHolds ) ->
                    branch condition
                        (\current -> decide scope subject branches chosen current)
                        (\current -> decide scope subject branches (Switch place others otherwise) current)
                        afterHolds

        Stuck fault ->
            fail fault state


listAt : Int -> List value -> Maybe value
listAt index items =
    items |> List.drop index |> List.head


refer : GlobalName -> List Type -> Type -> Work Evaluation
refer name types kind state =
    case Dict.get (typeNameOf name) state.library.definitions of
        Nothing ->
            fail "a function that is not known" state

        Just definition ->
            case definition.body of
                Expr _ _ (Lambda _ _) ->
                    Ok
                        ( { value = Value { kind = kind, shape = FunctionShape (GlobalClosure name types) }
                          , fine = "true"
                          }
                        , state
                        )

                _ ->
                    if Set.member (typeNameOf name) state.library.recursive then
                        fail "a value that needs itself" state

                    else
                        case scopeOf name types state.library of
                            Err reason ->
                                fail reason state

                            Ok scope ->
                                evaluate scope definition.body state


skipArguments : List item -> Type -> Type
skipArguments items kind =
    let
        ( arguments, result ) =
            Types.split kind

        remaining =
            List.drop (min (List.length items) (List.length arguments)) arguments
    in
    arrows remaining result


arity : Closure -> Type -> State -> Result Failure Int
arity closure kind state =
    case closure of
        LambdaClosure _ parameters _ ->
            Ok (List.length parameters)

        ConstructorClosure constructor ->
            Ok constructor.arity

        PartialClosure (Value headRecord) items ->
            case headRecord.shape of
                FunctionShape head ->
                    case arity head headRecord.kind state of
                        Err reason ->
                            Err reason

                        Ok needed ->
                            Ok (needed - List.length items)

                _ ->
                    Ok (List.length (Tuple.first (Types.split kind)))

        GlobalClosure name _ ->
            case Dict.get (typeNameOf name) state.library.definitions of
                Nothing ->
                    Err "a function that is not known"

                Just definition ->
                    case definition.body of
                        Expr _ _ (Lambda parameters _) ->
                            Ok (List.length parameters)

                        _ ->
                            Ok (List.length (Tuple.first (Types.split kind)))

        ExternalClosure _ ->
            Ok (List.length (Tuple.first (Types.split kind)))

        UnknownClosure _ ->
            Ok (List.length (Tuple.first (Types.split kind)))


splitAt : Int -> List value -> ( List value, List value )
splitAt count items =
    if count <= 0 then
        ( [], items )

    else
        case items of
            [] ->
                ( [], [] )

            item :: rest ->
                let
                    ( first, second ) =
                        splitAt (count - 1) rest
                in
                ( item :: first, second )


apply : Value -> List Value -> Work Evaluation
apply head items state =
    case head of
        Value record ->
            case record.shape of
                FunctionShape closure ->
                    case arity closure record.kind state of
                        Err reason ->
                            fail reason state

                        Ok needed ->
                            if List.length items < needed then
                                let
                                    resultType =
                                        skipArguments items record.kind

                                    built =
                                        Value { kind = resultType, shape = FunctionShape (PartialClosure head items) }
                                in
                                Ok ( { value = built, fine = "true" }, state )

                            else if List.length items > needed then
                                let
                                    ( first, rest ) =
                                        splitAt needed items
                                in
                                case apply head first state of
                                    Err stop ->
                                        Err stop

                                    Ok ( next, afterFirst ) ->
                                        case apply next.value rest afterFirst of
                                            Err stop ->
                                                Err stop

                                            Ok ( final, afterRest ) ->
                                                let
                                                    ( fine, afterBoth ) =
                                                        Proof.Opened.Values.both next.fine final.fine afterRest
                                                in
                                                Ok ( { value = final.value, fine = fine }, afterBoth )

                            else
                                call closure record.kind items state

                _ ->
                    fail "a call of something that is no known function" state


call : Closure -> Type -> List Value -> Work Evaluation
call closure kind items state =
    case closure of
        LambdaClosure scope parameters body ->
            evaluate (bind scope parameters items) body state

        ExternalClosure view ->
            case ( view, itemsOfLists items ) of
                ( "Elm.Kernel.Utils.append", Just ( listKind, item ) ) ->
                    callGlobal Proof.Opened.PlainLists.append [ item ] items listKind state

                _ ->
                    Proof.Opened.Values.primitive view items kind state

        ConstructorClosure constructor ->
            let
                ( _, result ) =
                    Types.split kind
            in
            Ok
                ( { value = Value { kind = result, shape = CaseShape constructor items }
                  , fine = "true"
                  }
                , state
                )

        PartialClosure head before ->
            apply head (before ++ items) state

        UnknownClosure name ->
            callUnknown name items (skipArguments items kind) state

        GlobalClosure name types ->
            callGlobal name types items (skipArguments items kind) state


{-| The type of these values, and of the items in them, when they are lists.
-}
itemsOfLists : List Value -> Maybe ( Type, Type )
itemsOfLists values =
    case values of
        (Value { kind }) :: _ ->
            case kind of
                Named name [ item ] ->
                    if Proof.Opened.Sorts.isList name then
                        Just ( kind, item )

                    else
                        Nothing

                _ ->
                    Nothing

        [] ->
            Nothing


callUnknown : String -> List Value -> Type -> Work Evaluation
callUnknown name items result state =
    case Proof.Opened.Values.eachWork Proof.Opened.Values.text items state of
        Err stop ->
            Err stop

        Ok ( written, afterTexts ) ->
            let
                given =
                    String.join " " written

                isNew =
                    not (Set.member name afterTexts.declared)

                afterDeclared =
                    { afterTexts | declared = Set.insert name afterTexts.declared }
            in
            case declarationsFor name items result isNew afterDeclared of
                Err stop ->
                    Err stop

                Ok afterDeclarations ->
                    case sortState result afterDeclarations of
                        ( resultSort, afterResultSort ) ->
                            let
                                ( shared, afterShare ) =
                                    Proof.Opened.Values.share resultSort
                                        ("("
                                            ++ name
                                            ++ " "
                                            ++ given
                                            ++ ")"
                                        )
                                        afterResultSort

                                ( value, afterTerm ) =
                                    Proof.Opened.Values.term result shared afterShare

                                ( ends, afterEnds ) =
                                    Proof.Opened.Values.share "Bool" ("(" ++ name ++ "_ends " ++ given ++ ")") afterTerm
                            in
                            Ok ( { value = value, fine = ends }, afterEnds )


declarationsFor : String -> List Value -> Type -> Bool -> State -> Result Stop State
declarationsFor name items result isNew state =
    if not isNew then
        Ok state

    else
        case Proof.Opened.Values.sortTexts (List.map (\(Value record) -> record.kind) items) state of
            ( inputsList, afterInputs ) ->
                let
                    inputs =
                        String.join " " inputsList
                in
                case sortState result afterInputs of
                    ( resultSort, afterSort ) ->
                        let
                            afterFirst =
                                Proof.Opened.Values.addLine
                                    ("(declare-fun " ++ name ++ " (" ++ inputs ++ ") " ++ resultSort ++ ")")
                                    afterSort

                            afterSecond =
                                Proof.Opened.Values.addLine
                                    ("(declare-fun " ++ name ++ "_ends (" ++ inputs ++ ") Bool)")
                                    afterFirst
                        in
                        Ok afterSecond


callGlobal : GlobalName -> List Type -> List Value -> Type -> Work Evaluation
callGlobal name types items result state =
    let
        predicates =
            Dict.get (typeNameOf name) state.library.requires
                |> Maybe.withDefault []

        allowed =
            List.foldl
                (\predicate found ->
                    case found of
                        Err stop ->
                            Err stop

                        Ok ( fine, current ) ->
                            case holdsFor predicate name types items current of
                                Err stop ->
                                    Err stop

                                Ok ( held, afterArguments ) ->
                                    let
                                        ( next, afterBoth ) =
                                            Proof.Opened.Values.both fine held afterArguments
                                    in
                                    Ok ( next, afterBoth )
                )
                (Ok ( "true", state ))
                predicates
    in
    case allowed of
        Err stop ->
            Err stop

        Ok ( allowedFine, afterAllowed ) ->
            let
                computed =
                    if not (Set.member (typeNameOf name) state.library.recursive) then
                        openCall name types items afterAllowed

                    else
                        case Dict.get (typeNameOf name) state.library.walks of
                            Nothing ->
                                openCall name types items afterAllowed

                            Just at ->
                                case listAt at items of
                                    Just (Value argumentRecord) ->
                                        case argumentRecord.shape of
                                            TermShape _ ->
                                                nameCall name types items result afterAllowed

                                            _ ->
                                                openCall name types items afterAllowed

                                    Nothing ->
                                        fail "a walk argument that is not there" afterAllowed
            in
            case computed of
                Err stop ->
                    Err stop

                Ok ( evaluation, afterArguments ) ->
                    let
                        ( fine, afterBoth ) =
                            Proof.Opened.Values.both allowedFine evaluation.fine afterArguments
                    in
                    Ok ( { value = evaluation.value, fine = fine }, afterBoth )


openCall : GlobalName -> List Type -> List Value -> Work Evaluation
openCall name types items state =
    let
        incremented =
            { state | nesting = state.nesting + 1 }
    in
    if incremented.nesting > 60 then
        fail (name.name ++ " calls itself without an end in sight") incremented

    else
        let
            computed =
                case Dict.get (typeNameOf name) incremented.library.definitions of
                    Nothing ->
                        fail "a function that is not known" incremented

                    Just definition ->
                        case definition.body of
                            Expr _ _ (Lambda parameters body) ->
                                case scopeOf name types incremented.library of
                                    Err reason ->
                                        fail reason incremented

                                    Ok scope ->
                                        evaluate (bind scope parameters items) body incremented

                            _ ->
                                fail "a function that is worked out first" incremented
        in
        case computed of
            Ok ( evaluation, afterArguments ) ->
                Ok ( evaluation, { afterArguments | nesting = afterArguments.nesting - 1 } )

            Err stop ->
                let
                    afterStop =
                        stop.state
                in
                Err { stop | state = { afterStop | nesting = afterStop.nesting - 1 } }


holdsFor : Expr -> GlobalName -> List Type -> List Value -> Work String
holdsFor predicate name types items state =
    case scopeOf name types state.library of
        Err reason ->
            fail reason state

        Ok scope ->
            case evaluate scope predicate state of
                Err stop ->
                    Err stop

                Ok ( headEvaluation, afterHead ) ->
                    case apply headEvaluation.value items afterHead of
                        Err stop ->
                            Err stop

                        Ok ( applied, afterApply ) ->
                            case Proof.Opened.Values.text applied.value afterApply of
                                Err stop ->
                                    Err stop

                                Ok ( written, afterText ) ->
                                    let
                                        ( inner, afterInner ) =
                                            Proof.Opened.Values.both applied.fine written afterText

                                        ( fine, afterFine ) =
                                            Proof.Opened.Values.both headEvaluation.fine inner afterInner
                                    in
                                    Ok ( fine, afterFine )


nameCall : GlobalName -> List Type -> List Value -> Type -> Work Evaluation
nameCall name types items result state =
    case Proof.Opened.Values.eachWork Proof.Opened.Values.describe items state of
        Err stop ->
            Err stop

        Ok ( described, afterDescribe ) ->
            let
                ( keys, heldLists ) =
                    List.unzip described

                held =
                    List.concat heldLists

                ( inputsList, afterInputs ) =
                    Proof.Opened.Values.sortTexts (List.map (\(Value record) -> record.kind) held) afterDescribe

                ( instanceKey, afterInstance ) =
                    Proof.Opened.Values.instance name types afterInputs

                key =
                    instanceKey
                        ++ "("
                        ++ String.join "," keys
                        ++ ")"
                        ++ String.join "," inputsList
            in
            case shortName key afterInstance of
                ( short, known, afterShort ) ->
                    case declareShort short key known inputsList name types items result afterShort of
                        Err stop ->
                            Err stop

                        Ok afterDeclared ->
                            case Proof.Opened.Values.eachWork Proof.Opened.Values.text held afterDeclared of
                                Err stop ->
                                    Err stop

                                Ok ( writtenHeld, afterTexts ) ->
                                    let
                                        given =
                                            String.join " " writtenHeld
                                    in
                                    case sortState result afterTexts of
                                        ( resultSort, afterResultSort ) ->
                                            let
                                                ( shared, afterShare ) =
                                                    Proof.Opened.Values.share
                                                        resultSort
                                                        ("(" ++ short ++ " " ++ given ++ ")")
                                                        afterResultSort

                                                ( value, afterTerm ) =
                                                    Proof.Opened.Values.term result shared afterShare

                                                ending =
                                                    Dict.get short afterTerm.ending
                                                        |> Maybe.withDefault False

                                                ( ends, afterEnds ) =
                                                    if ending then
                                                        ( "true", afterTerm )

                                                    else
                                                        Proof.Opened.Values.share
                                                            "Bool"
                                                            ("(" ++ short ++ "_ends " ++ given ++ ")")
                                                            afterTerm
                                            in
                                            case rememberIfNeeded name types items value ends afterEnds of
                                                Err stop ->
                                                    Err stop

                                                Ok ( (), finalState ) ->
                                                    Ok ( { value = value, fine = ends }, finalState )


shortName : String -> State -> ( String, Bool, State )
shortName key state =
    case Dict.get key state.instances of
        Just existing ->
            ( existing, True, state )

        Nothing ->
            let
                ( fresh, afterArguments ) =
                    Proof.Opened.Values.fresh "g" state
            in
            ( fresh, False, afterArguments )


declareShort :
    String
    -> String
    -> Bool
    -> List String
    -> GlobalName
    -> List Type
    -> List Value
    -> Type
    -> State
    -> Result Stop State
declareShort short key known inputsList name types items result state =
    if known then
        Ok state

    else
        let
            withInstance =
                { state | instances = Dict.insert key short state.instances }

            inputs =
                String.join " " inputsList
        in
        case sortState result withInstance of
            ( resultSort, afterSort ) ->
                let
                    afterFirst =
                        Proof.Opened.Values.addLine
                            ("(declare-fun " ++ short ++ " (" ++ inputs ++ ") " ++ resultSort ++ ")")
                            afterSort

                    afterSecond =
                        Proof.Opened.Values.addLine
                            ("(declare-fun " ++ short ++ "_ends (" ++ inputs ++ ") Bool)")
                            afterFirst
                in
                case neverFaults short name types items afterSecond of
                    ( ends, afterNever ) ->
                        Ok { afterNever | ending = Dict.insert short ends afterNever.ending }


neverFaults : String -> GlobalName -> List Type -> List Value -> State -> ( Bool, State )
neverFaults short name types items state =
    let
        started =
            { state
                | ending = Dict.insert short True state.ending
                , probed = Set.insert short state.probed
            }

        probe =
            Proof.Opened.Values.nowhere
                (\current ->
                    let
                        ( generalItems, afterGeneral ) =
                            generalList items current

                        result =
                            openCall name types generalItems afterGeneral
                    in
                    case result of
                        Err stop ->
                            Err stop

                        Ok ( evaluation, afterArguments ) ->
                            Ok ( evaluation.fine == "true", afterArguments )
                )
                started
    in
    case probe of
        Ok ( result, afterArguments ) ->
            ( result, { afterArguments | probed = Set.remove short afterArguments.probed } )

        Err stop ->
            let
                afterStop =
                    stop.state
            in
            ( False, { afterStop | probed = Set.remove short afterStop.probed } )


generalList : List Value -> State -> ( List Value, State )
generalList items state =
    case items of
        [] ->
            ( [], state )

        item :: rest ->
            let
                ( value, afterOne ) =
                    general item state

                ( others, afterRest ) =
                    generalList rest afterOne
            in
            ( value :: others, afterRest )


general : Value -> State -> ( Value, State )
general value state =
    case value of
        Value record ->
            case record.shape of
                FunctionShape (PartialClosure head held) ->
                    let
                        ( values, afterArguments ) =
                            generalList held state
                    in
                    ( Value { record | shape = FunctionShape (PartialClosure head values) }, afterArguments )

                FunctionShape (LambdaClosure scope parameters body) ->
                    let
                        taken =
                            Proof.Opened.Placed.inPlace state.library.definitions scope.given parameters body
                                |> Maybe.map .taken
                                |> Maybe.withDefault []

                        step local ( locals, current ) =
                            case Dict.get local locals of
                                Just (BoundValue held) ->
                                    general held current
                                        |> Tuple.mapFirst (\any -> Dict.insert local (BoundValue any) locals)

                                _ ->
                                    ( locals, current )

                        ( generalLocals, afterLocals ) =
                            List.foldl step ( scope.locals, state ) taken
                    in
                    ( Value
                        { record
                            | shape = FunctionShape (LambdaClosure { scope | locals = generalLocals } parameters body)
                        }
                    , afterLocals
                    )

                FunctionShape _ ->
                    ( value, state )

                _ ->
                    Proof.Opened.Values.constant record.kind "a" state


rememberIfNeeded :
    GlobalName
    -> List Type
    -> List Value
    -> Value
    -> String
    -> State
    -> Result Stop ( (), State )
rememberIfNeeded name types items value ends state =
    if Set.isEmpty state.probed then
        remember name types items value ends state

    else
        Ok ( (), state )


remember : GlobalName -> List Type -> List Value -> Value -> String -> Work ()
remember name types items value ends state =
    case Proof.Opened.Values.text value state of
        Err stop ->
            Err stop

        Ok ( key, afterText ) ->
            let
                isSmaller =
                    state.smallerCallsOf == Just name

                -- Only where the function really makes the call is its argument a part of what came in.
                ( smallerWhen, afterHere ) =
                    if isSmaller then
                        Proof.Opened.Values.orHere
                            (Dict.get key afterText.calls |> Maybe.map .smallerWhen |> Maybe.withDefault "false")
                            afterText

                    else
                        ( "false", afterText )
            in
            case Dict.get key afterHere.calls of
                Just found ->
                    if isSmaller then
                        Ok
                            ( ()
                            , { afterHere
                                | calls =
                                    Dict.insert key
                                        { found | isSmaller = True, smallerWhen = smallerWhen }
                                        afterHere.calls
                              }
                            )

                    else
                        Ok ( (), afterHere )

                Nothing ->
                    if List.length afterHere.order >= maximumCalls then
                        fail "too many different calls" afterHere

                    else
                        let
                            pending =
                                { function = name
                                , given = types
                                , arguments = items
                                , result = value
                                , ends = ends
                                , depth = afterHere.depth
                                , isSmaller = isSmaller
                                , smallerWhen = smallerWhen
                                , isOpened = False
                                }

                            next =
                                { afterHere
                                    | calls = Dict.insert key pending afterHere.calls
                                    , order = afterHere.order ++ [ key ]
                                }
                        in
                        Ok ( (), next )
