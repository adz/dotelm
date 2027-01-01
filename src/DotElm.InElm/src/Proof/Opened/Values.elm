module Proof.Opened.Values exposing
    ( addLine
    , any
    , assume
    , boolean
    , both
    , calculate
    , choose
    , claim
    , constant
    , counted
    , describe
    , eachWork
    , either
    , equal
    , field
    , fresh
    , instance
    , isCase
    , merge
    , negate
    , nowhere
    , orHere
    , part
    , primitive
    , sameDescribed
    , select
    , settled
    , share
    , sortTexts
    , term
    , text
    , truth
    , under
    , whole
    , written
    )

import Checked exposing (GlobalName, Type(..), typeName)
import Core exposing (Case, Constant(..), Step(..))
import Dict exposing (Dict)
import Proof.Model
import Proof.Opened.Big
import Proof.Opened.Placed
import Proof.Opened.Sorts
import Proof.Opened.Types
    exposing
        ( Bound(..)
        , Closure(..)
        , Evaluation
        , Library
        , Shape(..)
        , State
        , Stop
        , Value(..)
        , Work
        , boolType
        , fail
        , intType
        , sameType
        , unique
        )
import Proof.Primitives exposing (Operation(..))
import Set exposing (Set)
import Types


maximumWork : Int
maximumWork =
    40000


lowest : String
lowest =
    "(- 9223372036854775808)"


highest : String
highest =
    "9223372036854775807"


fresh : String -> State -> ( String, State )
fresh prefix state =
    let
        next =
            state.count + 1
    in
    ( prefix ++ String.fromInt next, { state | count = next } )


addLine : String -> State -> State
addLine line state =
    { state | lines = line :: state.lines }


countWork : State -> Result Stop State
countWork state =
    let
        next =
            state.work + 1
    in
    if next > maximumWork then
        Err { reason = "the rule takes too many steps to write out", state = { state | work = next } }

    else
        Ok { state | work = next }


counted : (State -> Result Stop ( value, State )) -> Work value
counted action state =
    case countWork state of
        Err stop ->
            Err stop

        Ok after ->
            action after


eachWork : (item -> Work value) -> List item -> State -> Result Stop ( List value, State )
eachWork step items state =
    case items of
        [] ->
            Ok ( [], state )

        item :: rest ->
            case step item state of
                Err stop ->
                    Err stop

                Ok ( made, after ) ->
                    case eachWork step rest after of
                        Err stop ->
                            Err stop

                        Ok ( others, final ) ->
                            Ok ( made :: others, final )


share : String -> String -> State -> ( String, State )
share sort shown state =
    if String.length shown < 48 then
        ( shown, state )

    else
        case Dict.get shown state.shared of
            Just name ->
                ( name, state )

            Nothing ->
                let
                    ( name, afterFresh ) =
                        fresh "t" state

                    afterLine =
                        addLine ("(define-fun " ++ name ++ " () " ++ sort ++ " " ++ shown ++ ")") afterFresh
                in
                ( name, { afterLine | shared = Dict.insert shown name afterLine.shared } )


truth : String -> State -> Maybe Bool
truth textValue state =
    if textValue == "true" then
        Just True

    else if textValue == "false" then
        Just False

    else
        Dict.get textValue state.known


settled : String -> State -> String
settled textValue state =
    case truth textValue state of
        Just True ->
            "true"

        Just False ->
            "false"

        Nothing ->
            textValue


negate : String -> State -> ( String, State )
negate textValue state =
    case settled textValue state of
        "true" ->
            ( "false", state )

        "false" ->
            ( "true", state )

        _ ->
            case Dict.get textValue state.negations of
                Just other ->
                    ( other, state )

                Nothing ->
                    let
                        ( other, afterShare ) =
                            share "Bool" ("(not " ++ textValue ++ ")") state

                        afterInsert =
                            { afterShare | negations = Dict.insert other textValue afterShare.negations }

                        afterOther =
                            { afterInsert | negations = Dict.insert textValue other afterInsert.negations }
                    in
                    ( other, afterOther )


both : String -> String -> State -> ( String, State )
both left right state =
    let
        settledLeft =
            settled left state

        settledRight =
            settled right state
    in
    case ( settledLeft, settledRight ) of
        ( "false", _ ) ->
            ( "false", state )

        ( _, "false" ) ->
            ( "false", state )

        ( "true", other ) ->
            ( other, state )

        ( other, "true" ) ->
            ( other, state )

        ( same, _ ) ->
            if same == settledRight then
                ( same, state )

            else
                let
                    ( textValue, afterShare ) =
                        share "Bool" ("(and " ++ settledLeft ++ " " ++ settledRight ++ ")") state
                in
                ( textValue
                , { afterShare | conjuncts = Dict.insert textValue ( settledLeft, settledRight ) afterShare.conjuncts }
                )


either : String -> String -> State -> ( String, State )
either left right state =
    let
        ( notLeft, afterLeft ) =
            negate left state

        ( notRight, afterRight ) =
            negate right afterLeft

        ( combined, afterBoth ) =
            both notLeft notRight afterRight
    in
    negate combined afterBoth


choose : String -> String -> String -> String -> State -> ( String, State )
choose sort condition yes no state =
    case settled condition state of
        "true" ->
            ( yes, state )

        "false" ->
            ( no, state )

        conditionNow ->
            if yes == no then
                ( yes, state )

            else if sort == "Bool" then
                case ( yes, no ) of
                    ( "true", _ ) ->
                        either conditionNow no state

                    ( "false", _ ) ->
                        let
                            ( notCondition, afterNegate ) =
                                negate conditionNow state
                        in
                        both notCondition no afterNegate

                    ( _, "true" ) ->
                        let
                            ( notCondition, afterNegate ) =
                                negate conditionNow state
                        in
                        either notCondition yes afterNegate

                    ( _, "false" ) ->
                        both conditionNow yes state

                    ( _, _ ) ->
                        share sort ("(ite " ++ conditionNow ++ " " ++ yes ++ " " ++ no ++ ")") state

            else
                share sort ("(ite " ++ conditionNow ++ " " ++ yes ++ " " ++ no ++ ")") state


assume : String -> Bool -> State -> State
assume textValue holds state =
    if Dict.member textValue state.known then
        state

    else
        let
            inserted =
                { state | known = Dict.insert textValue holds state.known }

            afterOpposites =
                case Dict.get textValue inserted.negations of
                    Just other ->
                        assume other (not holds) inserted

                    Nothing ->
                        inserted

            afterConjuncts =
                case Dict.get textValue afterOpposites.conjuncts of
                    Just ( left, right ) ->
                        if holds then
                            assume left True (assume right True afterOpposites)

                        else
                            let
                                first =
                                    case truth left afterOpposites of
                                        Just True ->
                                            assume right False afterOpposites

                                        _ ->
                                            afterOpposites
                            in
                            case truth right first of
                                Just True ->
                                    assume left False first

                                _ ->
                                    first

                    Nothing ->
                        afterOpposites
        in
        case Dict.get textValue afterConjuncts.testers of
            Just ( termName, index, count ) ->
                if holds then
                    { afterConjuncts | cases = Dict.insert termName index afterConjuncts.cases }

                else if count == 2 then
                    { afterConjuncts | cases = Dict.insert termName (1 - index) afterConjuncts.cases }

                else
                    afterConjuncts

            Nothing ->
                afterConjuncts


under : String -> Bool -> Work value -> Work value
under condition holds work state =
    let
        beforeKnown =
            state.known

        beforeCases =
            state.cases

        started =
            assume condition holds state
    in
    case work started of
        Ok ( value, after ) ->
            Ok ( value, { after | known = beforeKnown, cases = beforeCases } )

        Err stop ->
            let
                afterStop =
                    stop.state
            in
            Err { stop | state = { afterStop | known = beforeKnown, cases = beforeCases } }


nowhere : Work value -> Work value
nowhere work state =
    let
        beforeKnown =
            state.known

        beforeCases =
            state.cases

        started =
            { state | known = Dict.empty, cases = Dict.empty }
    in
    case work started of
        Ok ( value, after ) ->
            Ok ( value, { after | known = beforeKnown, cases = beforeCases } )

        Err stop ->
            let
                afterStop =
                    stop.state
            in
            Err { stop | state = { afterStop | known = beforeKnown, cases = beforeCases } }


{-| `before`, or what holds at this place: the tests on the way, and those on the way to the call that is being opened.
-}
orHere : String -> State -> ( String, State )
orHere before state =
    let
        add condition holds ( found, current ) =
            if holds then
                both found condition current

            else
                let
                    ( negated, afterNegate ) =
                        negate condition current
                in
                both found negated afterNegate

        -- What is known would leave out exactly what has to be said.
        ( here, afterHere ) =
            Dict.foldl add ( state.openedWhen, { state | known = Dict.empty } ) state.known

        ( together, afterEither ) =
            either before here afterHere
    in
    ( together, { afterEither | known = state.known } )


claim : String -> State -> State
claim textValue state =
    if textValue == "true" then
        state

    else
        addLine ("(assert " ++ textValue ++ ")") state


term : Type -> String -> State -> ( Value, State )
term kind textValue state =
    let
        isWhole =
            sameType kind intType

        afterRange =
            if isWhole && not (Set.member textValue state.ranged) then
                addLine
                    ("(assert (and (<= "
                        ++ lowest
                        ++ " "
                        ++ textValue
                        ++ ") (<= "
                        ++ textValue
                        ++ " "
                        ++ highest
                        ++ ")))"
                    )
                    { state | ranged = Set.insert textValue state.ranged }

            else
                state
    in
    ( Value { kind = kind, shape = TermShape textValue }, afterRange )


boolean : String -> State -> ( Value, State )
boolean textValue state =
    ( Value { kind = boolType, shape = TermShape textValue }, state )


whole : String -> State -> ( Value, State )
whole textValue state =
    ( Value { kind = intType, shape = TermShape textValue }, state )


sortWith : Type -> State -> ( String, State )
sortWith kind state =
    let
        ( sort, next ) =
            Proof.Opened.Sorts.ofKind state.library kind state.sorts
    in
    ( sort, { state | sorts = next } )


selectorWith : Type -> Int -> Int -> State -> ( String, State )
selectorWith kind index at state =
    let
        ( selector, next ) =
            Proof.Opened.Sorts.selector state.library kind index at state.sorts
    in
    ( selector, { state | sorts = next } )


makerWith : Type -> Int -> State -> ( String, State )
makerWith kind index state =
    let
        ( maker, next ) =
            Proof.Opened.Sorts.maker state.library kind index state.sorts
    in
    ( maker, { state | sorts = next } )


constant : Type -> String -> State -> ( Value, State )
constant kind prefix state =
    let
        ( name, afterFresh ) =
            fresh prefix state

        ( sort, afterSort ) =
            sortWith kind afterFresh

        afterLine =
            addLine ("(declare-const " ++ name ++ " " ++ sort ++ ")") afterSort
    in
    term kind name afterLine


any : String -> Type -> State -> ( Value, State )
any prefix kind state =
    case kind of
        Function _ _ ->
            let
                ( name, afterFresh ) =
                    fresh "f" state
            in
            ( Value { kind = kind, shape = FunctionShape (UnknownClosure name) }, afterFresh )

        Record fields Nothing ->
            let
                step label fieldKind ( made, current ) =
                    let
                        ( value, next ) =
                            any prefix fieldKind current
                    in
                    ( Dict.insert label value made, next )

                ( values, after ) =
                    Dict.toList fields
                        |> List.foldl (\( label, fieldKind ) result -> step label fieldKind result) ( Dict.empty, state )
            in
            ( Value { kind = kind, shape = RecordShape values }, after )

        Tuple items ->
            let
                ( values, after ) =
                    List.foldl
                        (\item ( made, current ) ->
                            let
                                ( value, next ) =
                                    any prefix item current
                            in
                            ( made ++ [ value ], next )
                        )
                        ( [], state )
                        items
            in
            ( Value { kind = kind, shape = ProductShape values }, after )

        _ ->
            constant kind prefix state


text : Value -> Work String
text (Value record) =
    counted
        (\state ->
            let
                make index items current =
                    let
                        ( makerText, afterMaker ) =
                            makerWith record.kind index current
                    in
                    case items of
                        [] ->
                            Ok ( makerText, afterMaker )

                        _ ->
                            case eachWork text items afterMaker of
                                Err stop ->
                                    Err stop

                                Ok ( writtenParts, afterTexts ) ->
                                    let
                                        ( sortText, afterSort ) =
                                            sortWith record.kind afterTexts

                                        ( shared, afterShare ) =
                                            share sortText
                                                ("("
                                                    ++ makerText
                                                    ++ " "
                                                    ++ String.join " " writtenParts
                                                    ++ ")"
                                                )
                                                afterSort
                                    in
                                    Ok ( shared, afterShare )
            in
            case record.shape of
                TermShape writtenText ->
                    Ok ( writtenText, state )

                CaseShape constructor items ->
                    make constructor.index items state

                NilShape ->
                    make 0 [] state

                ConsShape first rest ->
                    make 1 [ first, rest ] state

                ProductShape items ->
                    make 0 items state

                RecordShape fields ->
                    make 0 (Dict.values fields) state

                FunctionShape _ ->
                    fail "a function inside data" state
        )


part : Value -> String -> Int -> Int -> Type -> State -> ( Value, State )
part (Value record) nameText index at kind state =
    let
        ( kindSort, afterKind ) =
            sortWith kind state

        ( selectorText, afterSelector ) =
            selectorWith record.kind index at afterKind

        ( shared, afterShare ) =
            share kindSort ("(" ++ selectorText ++ " " ++ nameText ++ ")") afterSelector
    in
    term kind shared afterShare


field : Value -> String -> State -> Result Stop ( Value, State )
field (Value record) label state =
    case ( record.shape, record.kind ) of
        ( RecordShape fields, _ ) ->
            case Dict.get label fields of
                Just value ->
                    Ok ( value, state )

                Nothing ->
                    fail "a record of which the fields are not all known" state

        ( TermShape nameText, Record typeFields Nothing ) ->
            case fieldsIndex label (Dict.toList typeFields) of
                Just ( at, fieldKind ) ->
                    Ok (part (Value record) nameText 0 at fieldKind state)

                Nothing ->
                    fail "a record of which the fields are not all known" state

        ( _, _ ) ->
            fail "a record of which the fields are not all known" state


fieldsIndex : String -> List ( String, Type ) -> Maybe ( Int, Type )
fieldsIndex label fields =
    fields
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, ( fieldName, _ ) ) -> fieldName == label)
        |> List.head
        |> Maybe.map (\( at, ( _, fieldKind ) ) -> ( at, fieldKind ))


listAt : Int -> List value -> Maybe value
listAt index items =
    items |> List.drop index |> List.head


select : Value -> Step -> Type -> State -> Result Stop ( Value, State )
select (Value record) step kind state =
    case ( step, record.shape ) of
        ( Item index, ProductShape items ) ->
            case listAt index items of
                Just found ->
                    Ok ( found, state )

                Nothing ->
                    fail "a part of a value that has no such part" state

        ( Head, ConsShape first _ ) ->
            Ok ( first, state )

        ( Tail, ConsShape _ rest ) ->
            Ok ( rest, state )

        ( Argument _ index, CaseShape _ items ) ->
            case listAt index items of
                Just found ->
                    Ok ( found, state )

                Nothing ->
                    fail "a part of a value that has no such part" state

        ( Label label, _ ) ->
            field (Value record) label state

        ( Item index, TermShape nameText ) ->
            Ok (part (Value record) nameText 0 index kind state)

        ( Head, TermShape nameText ) ->
            Ok (part (Value record) nameText 1 0 kind state)

        ( Tail, TermShape nameText ) ->
            Ok (part (Value record) nameText 1 1 kind state)

        ( Argument constructor index, TermShape nameText ) ->
            Ok (part (Value record) nameText constructor.index index kind state)

        ( _, _ ) ->
            fail "a part of a value that has no such part" state


isCase : Value -> Int -> Work String
isCase (Value record) index state =
    case record.shape of
        CaseShape constructor _ ->
            Ok
                ( if constructor.index == index then
                    "true"

                  else
                    "false"
                , state
                )

        NilShape ->
            Ok
                ( if index == 0 then
                    "true"

                  else
                    "false"
                , state
                )

        ConsShape _ _ ->
            Ok
                ( if index == 1 then
                    "true"

                  else
                    "false"
                , state
                )

        TermShape nameText ->
            case Dict.get nameText state.cases of
                Just found ->
                    Ok
                        ( if found == index then
                            "true"

                          else
                            "false"
                        , state
                        )

                Nothing ->
                    case Proof.Opened.Sorts.cases state.library record.kind of
                        Just [ _ ] ->
                            Ok ( "true", state )

                        Just allCases ->
                            let
                                ( makerText, afterMaker ) =
                                    makerWith record.kind index state

                                ( shared, afterShare ) =
                                    share "Bool" ("((_ is " ++ makerText ++ ") " ++ nameText ++ ")") afterMaker
                            in
                            Ok
                                ( shared
                                , { afterShare
                                    | testers =
                                        Dict.insert shared ( nameText, index, List.length allCases ) afterShare.testers
                                  }
                                )

                        Nothing ->
                            fail "a match on a type of which the cases are not known" state

        ProductShape _ ->
            fail "a match on a value without cases" state

        RecordShape _ ->
            fail "a match on a value without cases" state

        FunctionShape _ ->
            fail "a match on a value without cases" state


equal : Value -> Value -> Work String
equal (Value left) (Value right) =
    counted
        (\state ->
            case ( left.shape, right.shape ) of
                ( CaseShape one first, CaseShape other second ) ->
                    if one.index == other.index then
                        equalPairs (zipPairs first second) "true" state

                    else
                        Ok ( "false", state )

                ( NilShape, NilShape ) ->
                    Ok ( "true", state )

                ( NilShape, ConsShape _ _ ) ->
                    Ok ( "false", state )

                ( ConsShape _ _, NilShape ) ->
                    Ok ( "false", state )

                ( ConsShape first rest, ConsShape other others ) ->
                    case equal first other state of
                        Err stop ->
                            Err stop

                        Ok ( one, afterOne ) ->
                            case equal rest others afterOne of
                                Err stop ->
                                    Err stop

                                Ok ( two, afterTwo ) ->
                                    let
                                        ( result, afterBoth ) =
                                            both one two afterTwo
                                    in
                                    Ok ( result, afterBoth )

                ( ProductShape first, ProductShape second ) ->
                    equalPairs (zipPairs first second) "true" state

                ( RecordShape first, RecordShape second ) ->
                    equalPairs (zipPairs (Dict.values first) (Dict.values second)) "true" state

                ( CaseShape one [], TermShape _ ) ->
                    isCase (Value right) one.index state

                ( TermShape _, CaseShape one [] ) ->
                    isCase (Value left) one.index state

                ( NilShape, TermShape _ ) ->
                    isCase (Value right) 0 state

                ( TermShape _, NilShape ) ->
                    isCase (Value left) 0 state

                ( _, _ ) ->
                    equalTexts (Value left) (Value right) state
        )


zipPairs : List first -> List second -> List ( first, second )
zipPairs first second =
    List.map2 Tuple.pair first second


equalPairs : List ( Value, Value ) -> String -> State -> Result Stop ( String, State )
equalPairs pairs found state =
    case pairs of
        [] ->
            Ok ( found, state )

        ( left, right ) :: rest ->
            case equal left right state of
                Err stop ->
                    Err stop

                Ok ( same, afterEqual ) ->
                    let
                        ( next, afterBoth ) =
                            both found same afterEqual
                    in
                    equalPairs rest next afterBoth


equalTexts : Value -> Value -> State -> Result Stop ( String, State )
equalTexts left right state =
    case text left state of
        Err stop ->
            Err stop

        Ok ( leftText, afterLeft ) ->
            case text right afterLeft of
                Err stop ->
                    Err stop

                Ok ( rightText, afterRight ) ->
                    if leftText == rightText then
                        Ok ( "true", afterRight )

                    else if leftText == "true" then
                        Ok ( settled rightText afterRight, afterRight )

                    else if rightText == "true" then
                        Ok ( settled leftText afterRight, afterRight )

                    else if leftText == "false" then
                        let
                            ( result, final ) =
                                negate rightText afterRight
                        in
                        Ok ( result, final )

                    else if rightText == "false" then
                        let
                            ( result, final ) =
                                negate leftText afterRight
                        in
                        Ok ( result, final )

                    else
                        let
                            ( first, second ) =
                                if ordinalBefore rightText leftText then
                                    ( rightText, leftText )

                                else
                                    ( leftText, rightText )

                            ( result, final ) =
                                share "Bool" ("(= " ++ first ++ " " ++ second ++ ")") afterRight
                        in
                        Ok ( result, final )


ordinalBefore : String -> String -> Bool
ordinalBefore left right =
    compareCodes (String.toList left) (String.toList right)


compareCodes : List Char -> List Char -> Bool
compareCodes left right =
    case ( left, right ) of
        ( [], [] ) ->
            False

        ( [], _ :: _ ) ->
            True

        ( _ :: _, [] ) ->
            False

        ( leftChar :: leftRest, rightChar :: rightRest ) ->
            if Char.toCode leftChar == Char.toCode rightChar then
                compareCodes leftRest rightRest

            else
                Char.toCode leftChar < Char.toCode rightChar


sortTexts : List Type -> State -> ( List String, State )
sortTexts types state =
    let
        step kind ( found, current ) =
            let
                ( sort, next ) =
                    sortWith kind current
            in
            ( found ++ [ sort ], next )
    in
    List.foldl step ( [], state ) types


instance : GlobalName -> List Type -> State -> ( String, State )
instance name types state =
    let
        ( sorts, after ) =
            sortTexts types state
    in
    ( unique name ++ "<" ++ String.join " " sorts ++ ">", after )


describe : Value -> Work ( String, List Value )
describe (Value record) state =
    case record.shape of
        FunctionShape closure ->
            describeClosure closure state

        _ ->
            Ok ( ( "_", [ Value record ] ), state )


describeClosure : Closure -> State -> Result Stop ( ( String, List Value ), State )
describeClosure closure state =
    case closure of
        GlobalClosure name types ->
            let
                ( key, after ) =
                    instance name types state
            in
            Ok ( ( key, [] ), after )

        ExternalClosure view ->
            Ok ( ( view, [] ), state )

        ConstructorClosure constructor ->
            Ok ( ( unique constructor.owner ++ "#" ++ String.fromInt constructor.index, [] ), state )

        UnknownClosure name ->
            Ok ( ( name, [] ), state )

        PartialClosure head items ->
            case describe head state of
                Err stop ->
                    Err stop

                Ok ( ( key, held ), afterHead ) ->
                    case eachWork describe items afterHead of
                        Err stop ->
                            Err stop

                        Ok ( described, afterItems ) ->
                            let
                                ( keys, others ) =
                                    List.unzip described

                                allHeld =
                                    held ++ List.concat others
                            in
                            Ok ( ( key ++ "(" ++ String.join "," keys ++ ")", allHeld ), afterItems )

        LambdaClosure scope parameters body ->
            let
                valueOf local =
                    case Dict.get local scope.locals of
                        Just (BoundValue value) ->
                            Just value

                        _ ->
                            Nothing
            in
            case Proof.Opened.Placed.inPlace state.library.definitions scope.given parameters body of
                Just { key, taken } ->
                    let
                        values =
                            List.filterMap valueOf taken
                    in
                    if List.length values == List.length taken then
                        case eachWork describe values state of
                            Err stop ->
                                Err stop

                            Ok ( described, after ) ->
                                let
                                    ( keys, held ) =
                                        List.unzip described
                                in
                                Ok ( ( key ++ "(" ++ String.join "," keys ++ ")", List.concat held ), after )

                    else
                        fail "a function written in place that needs a local value of any type" state

                Nothing ->
                    fail "a function written in place with one that calls itself" state


sameDescribed : ( String, List Value ) -> ( String, List Value ) -> Bool
sameDescribed ( leftKey, leftHeld ) ( rightKey, rightHeld ) =
    leftKey == rightKey && sameValues leftHeld rightHeld


sameValues : List Value -> List Value -> Bool
sameValues left right =
    case ( left, right ) of
        ( [], [] ) ->
            True

        ( leftValue :: leftRest, rightValue :: rightRest ) ->
            sameValue leftValue rightValue && sameValues leftRest rightRest

        ( _, _ ) ->
            False


sameValue : Value -> Value -> Bool
sameValue (Value left) (Value right) =
    if not (sameType left.kind right.kind) then
        False

    else
        case ( left.shape, right.shape ) of
            ( TermShape one, TermShape other ) ->
                one == other

            ( CaseShape one first, CaseShape other second ) ->
                one.owner
                    == other.owner
                    && one.index
                    == other.index
                    && sameValues first second

            ( NilShape, NilShape ) ->
                True

            ( ConsShape first rest, ConsShape other others ) ->
                sameValue first other && sameValue rest others

            ( ProductShape first, ProductShape second ) ->
                sameValues first second

            ( RecordShape first, RecordShape second ) ->
                Dict.toList first
                    |> List.all
                        (\( label, item ) ->
                            case Dict.get label second of
                                Just other ->
                                    sameValue item other

                                Nothing ->
                                    False
                        )

            ( FunctionShape one, FunctionShape other ) ->
                sameClosure one other

            ( _, _ ) ->
                False


sameClosure : Closure -> Closure -> Bool
sameClosure left right =
    case ( left, right ) of
        ( GlobalClosure leftName leftTypes, GlobalClosure rightName rightTypes ) ->
            leftName == rightName && List.map Proof.Model.typeKey leftTypes == List.map Proof.Model.typeKey rightTypes

        ( ExternalClosure one, ExternalClosure other ) ->
            one == other

        ( ConstructorClosure one, ConstructorClosure other ) ->
            one.owner == other.owner && one.index == other.index

        ( UnknownClosure one, UnknownClosure other ) ->
            one == other

        ( PartialClosure leftHead leftItems, PartialClosure rightHead rightItems ) ->
            sameValue leftHead rightHead && sameValues leftItems rightItems

        ( LambdaClosure _ _ _, LambdaClosure _ _ _ ) ->
            False

        ( _, _ ) ->
            False


merge : String -> Value -> Value -> Work Value
merge condition yes no =
    counted
        (\state ->
            case settled condition state of
                "true" ->
                    Ok ( yes, state )

                "false" ->
                    Ok ( no, state )

                _ ->
                    mergeShapes condition yes no state
        )


mergeShapes : String -> Value -> Value -> State -> Result Stop ( Value, State )
mergeShapes condition (Value yesRecord) (Value noRecord) state =
    case ( yesRecord.shape, noRecord.shape ) of
        ( CaseShape one first, CaseShape other second ) ->
            if one.index == other.index then
                case mergePairs condition first second state of
                    Err stop ->
                        Err stop

                    Ok ( items, after ) ->
                        Ok ( Value { yesRecord | shape = CaseShape one items }, after )

            else
                mergeFallback condition (Value yesRecord) (Value noRecord) state

        ( NilShape, NilShape ) ->
            Ok ( Value yesRecord, state )

        ( ConsShape first rest, ConsShape other others ) ->
            case merge condition first other state of
                Err stop ->
                    Err stop

                Ok ( mergedFirst, afterFirst ) ->
                    case merge condition rest others afterFirst of
                        Err stop ->
                            Err stop

                        Ok ( mergedRest, afterRest ) ->
                            Ok ( Value { yesRecord | shape = ConsShape mergedFirst mergedRest }, afterRest )

        ( ProductShape first, ProductShape second ) ->
            case mergePairs condition first second state of
                Err stop ->
                    Err stop

                Ok ( items, after ) ->
                    Ok ( Value { yesRecord | shape = ProductShape items }, after )

        ( RecordShape first, RecordShape second ) ->
            mergeRecordRecord condition (Value yesRecord) first second state

        ( RecordShape first, TermShape _ ) ->
            mergeRecordField condition (Value yesRecord) first (Value noRecord) state

        ( TermShape _, RecordShape second ) ->
            mergeFieldRecord condition (Value yesRecord) second (Value noRecord) state

        ( FunctionShape _, FunctionShape _ ) ->
            case describe (Value yesRecord) state of
                Err stop ->
                    Err stop

                Ok ( describedYes, afterYes ) ->
                    case describe (Value noRecord) afterYes of
                        Err stop ->
                            Err stop

                        Ok ( describedNo, afterNo ) ->
                            if sameDescribed describedYes describedNo then
                                Ok ( Value yesRecord, afterNo )

                            else
                                fail "a choice between functions" afterNo

        ( _, _ ) ->
            mergeFallback condition (Value yesRecord) (Value noRecord) state


mergePairs : String -> List Value -> List Value -> State -> Result Stop ( List Value, State )
mergePairs condition first second state =
    case ( first, second ) of
        ( [], [] ) ->
            Ok ( [], state )

        ( left :: leftRest, right :: rightRest ) ->
            case merge condition left right state of
                Err stop ->
                    Err stop

                Ok ( merged, after ) ->
                    case mergePairs condition leftRest rightRest after of
                        Err stop ->
                            Err stop

                        Ok ( others, final ) ->
                            Ok ( merged :: others, final )

        ( _, _ ) ->
            fail "the same shape was expected" state


mergeRecordRecord :
    String
    -> Value
    -> Dict String Value
    -> Dict String Value
    -> State
    -> Result Stop ( Value, State )
mergeRecordRecord condition yes first second state =
    case mergeRecordPairs condition (Dict.toList first) second state of
        Err stop ->
            Err stop

        Ok ( fields, after ) ->
            case yes of
                Value record ->
                    Ok ( Value { record | shape = RecordShape fields }, after )


mergeRecordPairs :
    String
    -> List ( String, Value )
    -> Dict String Value
    -> State
    -> Result Stop ( Dict String Value, State )
mergeRecordPairs condition pairs second state =
    case pairs of
        [] ->
            Ok ( Dict.empty, state )

        ( label, value ) :: rest ->
            case Dict.get label second of
                Nothing ->
                    fail "a record of which the fields are not all known" state

                Just other ->
                    case merge condition value other state of
                        Err stop ->
                            Err stop

                        Ok ( merged, after ) ->
                            case mergeRecordPairs condition rest second after of
                                Err stop ->
                                    Err stop

                                Ok ( fields, final ) ->
                                    Ok ( Dict.insert label merged fields, final )


mergeRecordField :
    String
    -> Value
    -> Dict String Value
    -> Value
    -> State
    -> Result Stop ( Value, State )
mergeRecordField condition yes first no state =
    case recordFieldPairs condition (Dict.toList first) no state of
        Err stop ->
            Err stop

        Ok ( fields, after ) ->
            case yes of
                Value record ->
                    Ok ( Value { record | shape = RecordShape fields }, after )


recordFieldPairs :
    String
    -> List ( String, Value )
    -> Value
    -> State
    -> Result Stop ( Dict String Value, State )
recordFieldPairs condition pairs no state =
    case pairs of
        [] ->
            Ok ( Dict.empty, state )

        ( label, value ) :: rest ->
            case field no label state of
                Err stop ->
                    Err stop

                Ok ( other, afterField ) ->
                    case merge condition value other afterField of
                        Err stop ->
                            Err stop

                        Ok ( merged, afterMerge ) ->
                            case recordFieldPairs condition rest no afterMerge of
                                Err stop ->
                                    Err stop

                                Ok ( fields, final ) ->
                                    Ok ( Dict.insert label merged fields, final )


mergeFieldRecord :
    String
    -> Value
    -> Dict String Value
    -> Value
    -> State
    -> Result Stop ( Value, State )
mergeFieldRecord condition yes second no state =
    case fieldRecordPairs condition (Dict.toList second) yes state of
        Err stop ->
            Err stop

        Ok ( fields, after ) ->
            case yes of
                Value record ->
                    Ok ( Value { record | shape = RecordShape fields }, after )


fieldRecordPairs :
    String
    -> List ( String, Value )
    -> Value
    -> State
    -> Result Stop ( Dict String Value, State )
fieldRecordPairs condition pairs yes state =
    case pairs of
        [] ->
            Ok ( Dict.empty, state )

        ( label, value ) :: rest ->
            case field yes label state of
                Err stop ->
                    Err stop

                Ok ( other, afterField ) ->
                    case merge condition other value afterField of
                        Err stop ->
                            Err stop

                        Ok ( merged, afterMerge ) ->
                            case fieldRecordPairs condition rest yes afterMerge of
                                Err stop ->
                                    Err stop

                                Ok ( fields, final ) ->
                                    Ok ( Dict.insert label merged fields, final )


mergeFallback : String -> Value -> Value -> State -> Result Stop ( Value, State )
mergeFallback condition (Value yesRecord) no state =
    let
        ( sortText, afterSort ) =
            sortWith yesRecord.kind state
    in
    case text (Value yesRecord) afterSort of
        Err stop ->
            Err stop

        Ok ( yesText, afterYes ) ->
            case text no afterYes of
                Err stop ->
                    Err stop

                Ok ( noText, afterNo ) ->
                    let
                        ( chosen, afterChoose ) =
                            choose sortText condition yesText noText afterNo
                    in
                    Ok ( Value { yesRecord | shape = TermShape chosen }, afterChoose )


written : Type -> Constant -> Work Value
written kind item state =
    case item of
        Bool value ->
            Ok
                ( Value
                    { kind = kind
                    , shape =
                        TermShape
                            (if value then
                                "true"

                             else
                                "false"
                            )
                    }
                , state
                )

        Number digits ->
            if sameType kind intType then
                case Proof.Opened.Big.wholeFromSource digits of
                    Just canonical ->
                        Ok ( Value { kind = kind, shape = TermShape (Proof.Opened.Big.formatInteger canonical) }, state )

                    Nothing ->
                        fail "a number that is no Int" state

            else
                fail "a number that is no Int" state

        Char letter ->
            let
                code =
                    String.foldl (\character _ -> Char.toCode character) 0 letter
            in
            Ok ( Value { kind = kind, shape = TermShape (String.fromInt code) }, state )

        Core.Unit ->
            Ok ( Value { kind = kind, shape = ProductShape [] }, state )

        Text value ->
            case Dict.get value state.texts of
                Just name ->
                    Ok ( Value { kind = kind, shape = TermShape name }, state )

                Nothing ->
                    let
                        ( name, afterFresh ) =
                            fresh "w" state

                        ( sort, afterSort ) =
                            sortWith kind afterFresh

                        afterLine =
                            addLine ("(declare-const " ++ name ++ " " ++ sort ++ ")") afterSort

                        afterOthers =
                            Dict.values afterLine.texts
                                |> List.foldl
                                    (\other current ->
                                        addLine ("(assert (not (= " ++ name ++ " " ++ other ++ ")))") current
                                    )
                                    afterLine

                        afterTexts =
                            { afterOthers | texts = Dict.insert value name afterOthers.texts }
                    in
                    Ok ( Value { kind = kind, shape = TermShape name }, afterTexts )


primitive : String -> List Value -> Type -> Work Evaluation
primitive view arguments kind state =
    if not (Set.member view state.library.trusted) then
        fail ("foreign function " ++ view) state

    else
        case Dict.get view Proof.Primitives.byView of
            Nothing ->
                fail ("foreign function " ++ view) state

            Just operation ->
                primitiveOperation view operation arguments kind state


primitiveOperation : String -> Operation -> List Value -> Type -> State -> Result Stop ( Evaluation, State )
primitiveOperation view operation arguments kind state =
    let
        isWhole =
            List.all (\(Value record) -> sameType record.kind intType) arguments

        number (Value record) current =
            if isWhole then
                case text (Value record) current of
                    Err stop ->
                        Err stop

                    Ok ( writtenText, after ) ->
                        Ok ( writtenText, after )

            else
                fail "arithmetic on something else than Int" current
    in
    case ( operation, arguments ) of
        ( Add, [ left, right ] ) ->
            numbersBinary "+" Proof.Opened.Big.add left right number kind state

        ( Subtract, [ left, right ] ) ->
            numbersBinary "-" Proof.Opened.Big.subtract left right number kind state

        ( Multiply, [ left, right ] ) ->
            numbersBinary "*" Proof.Opened.Big.multiply left right number kind state

        ( Divide, [ left, right ] ) ->
            case number left state of
                Err stop ->
                    Err stop

                Ok ( leftText, afterLeft ) ->
                    case number right afterLeft of
                        Err stop ->
                            Err stop

                        Ok ( rightText, afterRight ) ->
                            divide leftText rightText afterRight

        ( Remainder, [ divisor, item ] ) ->
            case number divisor state of
                Err stop ->
                    Err stop

                Ok ( divisorText, afterDivisor ) ->
                    case number item afterDivisor of
                        Err stop ->
                            Err stop

                        Ok ( itemText, afterItem ) ->
                            leftover False divisorText itemText afterItem

        ( Modulo, [ divisor, item ] ) ->
            case number divisor state of
                Err stop ->
                    Err stop

                Ok ( divisorText, afterDivisor ) ->
                    case number item afterDivisor of
                        Err stop ->
                            Err stop

                        Ok ( itemText, afterItem ) ->
                            leftover True divisorText itemText afterItem

        ( Not, [ item ] ) ->
            case text item state of
                Err stop ->
                    Err stop

                Ok ( itemText, after ) ->
                    let
                        ( negated, final ) =
                            negate itemText after

                        ( value, afterValue ) =
                            boolean negated final
                    in
                    Ok ( { value = value, fine = "true" }, afterValue )

        ( And, [ left, right ] ) ->
            case text left state of
                Err stop ->
                    Err stop

                Ok ( leftText, afterLeft ) ->
                    case text right afterLeft of
                        Err stop ->
                            Err stop

                        Ok ( rightText, afterRight ) ->
                            let
                                ( bothText, final ) =
                                    both leftText rightText afterRight

                                ( value, afterValue ) =
                                    boolean bothText final
                            in
                            Ok ( { value = value, fine = "true" }, afterValue )

        ( Or, [ left, right ] ) ->
            case text left state of
                Err stop ->
                    Err stop

                Ok ( leftText, afterLeft ) ->
                    case text right afterLeft of
                        Err stop ->
                            Err stop

                        Ok ( rightText, afterRight ) ->
                            let
                                ( eitherText, final ) =
                                    either leftText rightText afterRight

                                ( value, afterValue ) =
                                    boolean eitherText final
                            in
                            Ok ( { value = value, fine = "true" }, afterValue )

        ( Xor, [ left, right ] ) ->
            case equal left right state of
                Err stop ->
                    Err stop

                Ok ( same, afterEqual ) ->
                    let
                        ( different, final ) =
                            negate same afterEqual

                        ( value, afterValue ) =
                            boolean different final
                    in
                    Ok ( { value = value, fine = "true" }, afterValue )

        ( Equal, [ left, right ] ) ->
            if not (equalityHolds state.library left) then
                fail "equality of a type that can hold functions or Float" state

            else
                case equal left right state of
                    Err stop ->
                        Err stop

                    Ok ( same, after ) ->
                        case boolean same after of
                            ( value, afterValue ) ->
                                Ok ( { value = value, fine = "true" }, afterValue )

        ( NotEqual, [ left, right ] ) ->
            if not (equalityHolds state.library left) then
                fail "equality of a type that can hold functions or Float" state

            else
                case equal left right state of
                    Err stop ->
                        Err stop

                    Ok ( same, after ) ->
                        let
                            ( different, final ) =
                                negate same after

                            ( value, afterValue ) =
                                boolean different final
                        in
                        Ok ( { value = value, fine = "true" }, afterValue )

        ( Compare reverse inclusive, [ left, right ] ) ->
            let
                ( first, second ) =
                    if reverse then
                        ( right, left )

                    else
                        ( left, right )
            in
            if inclusive then
                case number second state of
                    Err stop ->
                        Err stop

                    Ok ( secondText, afterSecond ) ->
                        case number first afterSecond of
                            Err stop ->
                                Err stop

                            Ok ( firstText, afterFirst ) ->
                                case compareTexts "<=" (\one other -> Proof.Opened.Big.compare one other /= GT) secondText firstText afterFirst of
                                    Err stop ->
                                        Err stop

                                    Ok ( result, after ) ->
                                        case boolean result after of
                                            ( value, afterValue ) ->
                                                Ok ( { value = value, fine = "true" }, afterValue )

            else
                case number first state of
                    Err stop ->
                        Err stop

                    Ok ( firstText, afterFirst ) ->
                        case number second afterFirst of
                            Err stop ->
                                Err stop

                            Ok ( secondText, afterSecond ) ->
                                case compareTexts "<" (\one other -> Proof.Opened.Big.compare one other == LT) firstText secondText afterSecond of
                                    Err stop ->
                                        Err stop

                                    Ok ( result, after ) ->
                                        case boolean result after of
                                            ( value, afterValue ) ->
                                                Ok ( { value = value, fine = "true" }, afterValue )

        ( Cons, [ first, rest ] ) ->
            case ( kind, rest ) of
                ( _, Value record ) ->
                    Ok ( { value = Value { record | shape = ConsShape first rest }, fine = "true" }, state )

        ( AnyResult, _ ) ->
            case anyResult view arguments kind state of
                Err stop ->
                    Err stop

                Ok ( ( value, fine ), after ) ->
                    Ok ( { value = value, fine = fine }, after )

        ( SamplingOnly, _ ) ->
            fail ("foreign function " ++ view) state

        ( _, _ ) ->
            fail ("foreign function " ++ view) state


equalityHolds : Library -> Value -> Bool
equalityHolds library (Value record) =
    Proof.Opened.Sorts.hasEquality library record.kind


numbersBinary :
    String
    -> (String -> String -> String)
    -> Value
    -> Value
    -> (Value -> State -> Result Stop ( String, State ))
    -> Type
    -> State
    -> Result Stop ( Evaluation, State )
numbersBinary operation exact left right number kind state =
    case number left state of
        Err stop ->
            Err stop

        Ok ( leftText, afterLeft ) ->
            case number right afterLeft of
                Err stop ->
                    Err stop

                Ok ( rightText, afterRight ) ->
                    case calculate operation exact leftText rightText afterRight of
                        Err stop ->
                            Err stop

                        Ok ( ( value, fine ), after ) ->
                            Ok ( { value = value, fine = fine }, after )


calculate :
    String
    -> (String -> String -> String)
    -> String
    -> String
    -> State
    -> Result Stop ( ( Value, String ), State )
calculate operation exact leftText rightText state =
    case ( Proof.Opened.Big.literal leftText, Proof.Opened.Big.literal rightText ) of
        ( Just one, Just other ) ->
            let
                value =
                    exact one other
            in
            if Proof.Opened.Big.isWithinInt64 value then
                let
                    ( wholeValue, after ) =
                        whole (Proof.Opened.Big.formatInteger value) state
                in
                Ok ( ( wholeValue, "true" ), after )

            else
                let
                    ( wholeValue, after ) =
                        whole "0" state
                in
                Ok ( ( wholeValue, "false" ), after )

        ( _, _ ) ->
            let
                ( shown, afterShare ) =
                    share "Int" ("(" ++ operation ++ " " ++ leftText ++ " " ++ rightText ++ ")") state
            in
            case fitted shown afterShare of
                ( value, fits, after ) ->
                    Ok ( ( value, fits ), after )


fitted : String -> State -> ( Value, String, State )
fitted value state =
    let
        ( fitsText, afterFits ) =
            share "Bool" ("(and (<= " ++ lowest ++ " " ++ value ++ ") (<= " ++ value ++ " " ++ highest ++ "))") state

        ( chosen, afterChoose ) =
            choose "Int" fitsText value "0" afterFits

        ( wholeValue, afterWhole ) =
            whole chosen afterChoose
    in
    ( wholeValue, fitsText, afterWhole )


compareTexts :
    String
    -> (String -> String -> Bool)
    -> String
    -> String
    -> State
    -> Result Stop ( String, State )
compareTexts operation exact leftText rightText state =
    case ( Proof.Opened.Big.literal leftText, Proof.Opened.Big.literal rightText ) of
        ( Just one, Just other ) ->
            Ok
                ( if exact one other then
                    "true"

                  else
                    "false"
                , state
                )

        ( _, _ ) ->
            if leftText == rightText then
                Ok
                    ( if exact "0" "0" then
                        "true"

                      else
                        "false"
                    , state
                    )

            else
                let
                    ( shared, after ) =
                        share "Bool" ("(" ++ operation ++ " " ++ leftText ++ " " ++ rightText ++ ")") state
                in
                Ok ( settled shared after, after )


divide : String -> String -> State -> Result Stop ( Evaluation, State )
divide left right state =
    let
        ( size, afterSize ) =
            share "Int" ("(ite (< " ++ right ++ " 0) (- " ++ right ++ ") " ++ right ++ ")") state

        ( amount, afterAmount ) =
            share "Int" ("(ite (< " ++ left ++ " 0) (- " ++ left ++ ") " ++ left ++ ")") afterSize

        ( positive, afterPositive ) =
            share "Int" ("(div " ++ amount ++ " " ++ size ++ ")") afterAmount

        finalText =
            "(ite (= "
                ++ right
                ++ " 0) 0 (ite (= (< "
                ++ left
                ++ " 0) (< "
                ++ right
                ++ " 0)) "
                ++ positive
                ++ " (- "
                ++ positive
                ++ ")))"

        ( shared, afterShare ) =
            share "Int" finalText afterPositive

        ( value, fits, afterFitted ) =
            fitted shared afterShare
    in
    Ok ( { value = value, fine = fits }, afterFitted )


leftover : Bool -> String -> String -> State -> Result Stop ( Evaluation, State )
leftover isModulo divisor numberText state =
    let
        value =
            if isModulo then
                "(ite (< "
                    ++ divisor
                    ++ " 0) (- (mod (- "
                    ++ numberText
                    ++ ") "
                    ++ divisor
                    ++ ")) (mod "
                    ++ numberText
                    ++ " "
                    ++ divisor
                    ++ "))"

            else
                "(ite (< "
                    ++ numberText
                    ++ " 0) (- (mod (- "
                    ++ numberText
                    ++ ") "
                    ++ divisor
                    ++ ")) (mod "
                    ++ numberText
                    ++ " "
                    ++ divisor
                    ++ "))"

        ( isZero, afterZero ) =
            share "Bool" ("(= " ++ divisor ++ " 0)") state

        ( valueText, afterValue ) =
            share "Int" value afterZero

        ( chosen, afterChoose ) =
            choose "Int" isZero "0" valueText afterValue

        ( wholeValue, afterWhole ) =
            whole chosen afterChoose

        ( negated, afterNegate ) =
            negate isZero afterWhole
    in
    Ok ( { value = wholeValue, fine = negated }, afterNegate )


anyResult : String -> List Value -> Type -> State -> Result Stop ( ( Value, String ), State )
anyResult view arguments kind state =
    let
        ( _, result ) =
            Types.split kind

        stepArguments (Value record) ( found, current ) =
            let
                ( sort, next ) =
                    sortWith record.kind current
            in
            ( found ++ [ sort ], next )

        ( inputsList, afterInputs ) =
            List.foldl stepArguments ( [], state ) arguments

        inputs =
            String.join " " inputsList

        key =
            view ++ " " ++ inputs

        ( name, afterName ) =
            case Dict.get key afterInputs.instances of
                Just existing ->
                    ( existing, afterInputs )

                Nothing ->
                    let
                        ( candidate, afterFresh ) =
                            fresh "p" afterInputs

                        ( resultSort, afterResultSort ) =
                            sortWith result afterFresh

                        declared =
                            addLine
                                ("(declare-fun "
                                    ++ candidate
                                    ++ " ("
                                    ++ inputs
                                    ++ ") "
                                    ++ resultSort
                                    ++ ")"
                                )
                                afterResultSort

                        afterInstances =
                            { declared | instances = Dict.insert key candidate declared.instances }
                    in
                    ( candidate, afterInstances )
    in
    case eachWork text arguments afterName of
        Err stop ->
            Err stop

        Ok ( writtenItems, afterTexts ) ->
            let
                ( sortNow, afterSortNow ) =
                    sortWith result afterTexts

                given =
                    String.join " " writtenItems

                ( shared, afterShare ) =
                    share sortNow ("(" ++ name ++ " " ++ given ++ ")") afterSortNow

                ( value, afterTerm ) =
                    term result shared afterShare
            in
            Ok ( ( value, "true" ), afterTerm )
