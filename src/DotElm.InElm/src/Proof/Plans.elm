module Proof.Plans exposing (casePlans, mapResultList, openedPlan, wholePlan)

{-| The finite shapes that stand for the values of the parameters in one induction case.
-}

import Checked exposing (GlobalName, Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Case, Parameter, TypeDefinition)
import Dict exposing (Dict)
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Types


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate variables arguments kind =
    if List.isEmpty variables then
        kind

    else
        let
            given =
                List.map2 (\variable argument -> ( variable.id, argument )) variables arguments
                    |> Dict.fromList
        in
        Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Variable id)) kind


mapResultList :
    (item -> state -> Result String ( value, state ))
    -> List item
    -> state
    -> Result String ( List value, state )
mapResultList step items state =
    case items of
        [] ->
            Ok ( [], state )

        item :: rest ->
            step item state
                |> Result.andThen
                    (\( one, nextState ) ->
                        mapResultList step rest nextState
                            |> Result.map (\( others, finalState ) -> ( one :: others, finalState ))
                    )


combineResults : List (Result error value) -> Result error (List value)
combineResults results =
    let
        step result ( done, failure ) =
            case ( result, failure ) of
                ( Err problem, _ ) ->
                    ( done, Just problem )

                ( Ok value, Nothing ) ->
                    ( value :: done, Nothing )

                ( Ok _, Just problem ) ->
                    ( done, Just problem )
    in
    case List.foldl step ( [], Nothing ) results of
        ( done, Nothing ) ->
            Ok (List.reverse done)

        ( _, Just problem ) ->
            Err problem



-- SLOTS AND PLANS


{-| A value of a recursive type is shown for so many `levels`. Of what is deeper it is only known that it is there.
-}
type alias Slots =
    { types : Dict TypeName TypeDefinition
    , inducted : Maybe Type
    , opened : Bool
    , bits : List Bool
    , parts : Int
    , looked : Bool
    , levels : Int
    }


slotIndex : Bool -> Slots -> ( Int, Slots )
slotIndex isBit slots =
    ( List.length slots.bits, { slots | bits = slots.bits ++ [ isBit ] } )


inductedMatches : Maybe Type -> Type -> Bool
inductedMatches inducted kind =
    case inducted of
        Nothing ->
            False

        Just targetKind ->
            Lemmas.sameType targetKind kind


isDeepEnough : String -> Dict String Int -> Int -> Bool
isDeepEnough key active levels =
    Dict.get key active |> Maybe.map (\count -> count >= levels) |> Maybe.withDefault False


slotsInput : Dict String Int -> Type -> Slots -> Result String ( Model.Shape, Slots )
slotsInput active kind slots =
    let
        counted =
            { slots | parts = slots.parts + 1 }
    in
    if counted.parts > 256 then
        Err "an input shape exceeds 256 parts"

    else if Lemmas.isIntType kind then
        let
            ( index, next ) =
                slotIndex False counted
        in
        Ok ( { kind = kind, form = Model.WholeSlot index }, next )

    else if Lemmas.isBoolType kind then
        let
            ( index, next ) =
                slotIndex True counted
        in
        Ok ( { kind = kind, form = Model.BitSlot index }, next )

    else if inductedMatches counted.inducted kind || isDeepEnough (Model.typeKey kind) active counted.levels then
        let
            ( index, next ) =
                slotIndex False counted
        in
        Ok ( { kind = kind, form = Model.TextSlot index }, { next | looked = True } )

    else
        slotsComposite (Dict.update (Model.typeKey kind) (Maybe.withDefault 0 >> (+) 1 >> Just) active) kind counted


slotsComposite : Dict String Int -> Type -> Slots -> Result String ( Model.Shape, Slots )
slotsComposite active kind slots =
    case kind of
        Checked.Unit ->
            Ok ( { kind = kind, form = Model.UnitShape }, slots )

        Checked.Tuple items ->
            mapResultList (slotsInput active) items slots
                |> Result.map (\( shapes, next ) -> ( { kind = kind, form = Model.TupleShape shapes }, next ))

        Checked.Record fields Nothing ->
            mapResultList
                (\( label, fieldKind ) fieldSlots ->
                    slotsInput active fieldKind fieldSlots
                        |> Result.map (\( shape, next ) -> ( ( label, shape ), next ))
                )
                (Dict.toList fields)
                slots
                |> Result.map (\( shapes, next ) -> ( { kind = kind, form = Model.RecordShape shapes }, next ))

        Named name [ element ] ->
            if slots.opened && Lemmas.isListName name then
                slotsOpenedList active kind element slots

            else if Lemmas.isStringName name || Lemmas.isListName name then
                slotsText kind slots

            else
                slotsNamedWith active kind name [ element ] slots

        Named name given ->
            if Lemmas.isStringName name || Lemmas.isListName name then
                slotsText kind slots

            else
                slotsNamedWith active kind name given slots

        Function _ _ ->
            Err "a function input has no induction shape"

        Variable _ ->
            Err "a variable input has no induction shape"

        Poison _ ->
            Err "an unknown input has no induction shape"

        Checked.Record _ (Just _) ->
            Err "an extensible record has no induction shape"


slotsOpenedList : Dict String Int -> Type -> Type -> Slots -> Result String ( Model.Shape, Slots )
slotsOpenedList active kind element slots =
    let
        ( some, afterSome ) =
            slotIndex True slots

        ( restIndex, afterRest ) =
            slotIndex False afterSome

        restShape =
            { kind = kind, form = Model.TextSlot restIndex }

        nilShape =
            { kind = kind, form = Model.NilShape }
    in
    slotsInput active element afterRest
        |> Result.map
            (\( elementShape, next ) ->
                let
                    filled =
                        { kind = kind, form = Model.ConsShape elementShape restShape }
                in
                ( { kind = kind, form = Model.SelectShape some nilShape filled }
                , { next | looked = True }
                )
            )


slotsText : Type -> Slots -> Result String ( Model.Shape, Slots )
slotsText kind slots =
    let
        ( index, next ) =
            slotIndex False slots
    in
    Ok ( { kind = kind, form = Model.TextSlot index }, next )


slotsNamedWith : Dict String Int -> Type -> GlobalName -> List Type -> Slots -> Result String ( Model.Shape, Slots )
slotsNamedWith active kind name given slots =
    case Dict.get (typeName name) slots.types of
        Just definition ->
            if List.isEmpty definition.cases then
                Err "a named input type has no cases"

            else
                slotsChoices active kind definition.parameters given definition.cases [] slots
                    |> Result.andThen
                        (\( choices, next ) ->
                            chooseShapes kind choices next
                                |> Result.map (\( form, final ) -> ( { kind = kind, form = form }, final ))
                        )

        Nothing ->
            Err "a named input type is not known"


slotsChoices :
    Dict String Int
    -> Type
    -> List VariableInfo
    -> List Type
    -> List ( Case, List Type )
    -> List Model.Shape
    -> Slots
    -> Result String ( List Model.Shape, Slots )
slotsChoices active kind parameters given cases done slots =
    case cases of
        [] ->
            Ok ( List.reverse done, slots )

        ( constructor, fields ) :: rest ->
            let
                instantiated =
                    List.map (instantiate parameters given) fields
            in
            mapResultList (slotsInput active) instantiated slots
                |> Result.andThen
                    (\( fieldShapes, next ) ->
                        let
                            choice =
                                { kind = kind
                                , form = Model.CaseShape constructor given fieldShapes
                                }
                        in
                        slotsChoices active kind parameters given rest (choice :: done) next
                    )


chooseShapes : Type -> List Model.Shape -> Slots -> Result String ( Model.Form, Slots )
chooseShapes kind choices slots =
    case choices of
        [] ->
            Err "a type has no constructors"

        [ one ] ->
            Ok ( one.form, slots )

        first :: rest ->
            let
                ( index, afterSlot ) =
                    slotIndex True slots
            in
            chooseShapes kind rest afterSlot
                |> Result.map
                    (\( restForm, next ) ->
                        ( Model.SelectShape index first { kind = kind, form = restForm }
                        , next
                        )
                    )


type Alternative
    = NumericAlternative
    | EmptyListAlternative
    | FirstAndRestAlternative
    | ConstructorAlternative Case (List Type)


caseShape : Dict TypeName TypeDefinition -> Slots -> Type -> Alternative -> Result String ( Model.Shape, Slots )
caseShape types slots kind alternative =
    case alternative of
        NumericAlternative ->
            Err "a numeric case has no shape"

        EmptyListAlternative ->
            Ok ( { kind = kind, form = Model.NilShape }, slots )

        FirstAndRestAlternative ->
            case kind of
                Named _ [ element ] ->
                    let
                        ( restIndex, afterRest ) =
                            slotIndex False slots

                        restShape =
                            { kind = kind, form = Model.TextSlot restIndex }
                    in
                    slotsInput Dict.empty element afterRest
                        |> Result.map
                            (\( elementShape, next ) ->
                                ( { kind = kind, form = Model.ConsShape elementShape restShape }, next )
                            )

                _ ->
                    Err "a list case is not a list"

        ConstructorAlternative constructor fields ->
            case kind of
                Named _ given ->
                    case Dict.get (typeName constructor.owner) types of
                        Just definition ->
                            let
                                instantiated =
                                    List.map (instantiate definition.parameters given) fields
                            in
                            mapResultList (slotsInput Dict.empty) instantiated slots
                                |> Result.map
                                    (\( fieldShapes, next ) ->
                                        ( { kind = kind
                                          , form = Model.CaseShape constructor given fieldShapes
                                          }
                                        , next
                                        )
                                    )

                        Nothing ->
                            Err "a constructor's type is not known"

                _ ->
                    Err "a constructor case is not a named type"


alternativesFor : Dict TypeName TypeDefinition -> Parameter -> Bool -> Result String (List Alternative)
alternativesFor types parameter numeric =
    if numeric then
        Ok [ NumericAlternative ]

    else
        case parameter.kind of
            Named name _ ->
                if Lemmas.isListName name then
                    Ok [ EmptyListAlternative, FirstAndRestAlternative ]

                else
                    case Dict.get (typeName name) types of
                        Just definition ->
                            Ok
                                (List.map
                                    (\( constructor, fields ) -> ConstructorAlternative constructor fields)
                                    definition.cases
                                )

                        Nothing ->
                            Err "the inducted type is not known"

            _ ->
                Err "the parameter cannot be inducted"


buildCasePlan :
    Dict TypeName TypeDefinition
    -> List Parameter
    -> Int
    -> Bool
    -> Parameter
    -> Alternative
    -> Result String Model.Plan
buildCasePlan types parameters index numeric parameter alternative =
    let
        slots =
            { types = types
            , inducted = Just parameter.kind
            , opened = False
            , bits = []
            , parts = 0
            , looked = False
            , levels = 1
            }
    in
    mapResultList
        (\( position, item ) state ->
            if position /= index || numeric then
                slotsInput Dict.empty item.kind state

            else
                caseShape types state item.kind alternative
        )
        (List.indexedMap Tuple.pair parameters)
        slots
        |> Result.map
            (\( arguments, next ) ->
                { arguments = arguments
                , bits = next.bits
                , isBounded = False
                , sizes = []
                }
            )


casePlans :
    Dict TypeName TypeDefinition
    -> List Parameter
    -> Int
    -> Bool
    -> Result String (List Model.Plan)
casePlans types parameters index numeric =
    case Lemmas.itemAt parameters index of
        Nothing ->
            Err "the inducted parameter is not there"

        Just parameter ->
            alternativesFor types parameter numeric
                |> Result.andThen
                    (\alternatives ->
                        if List.length alternatives > 16 then
                            Err "the inducted type has too many cases"

                        else
                            combineResults
                                (List.map (buildCasePlan types parameters index numeric parameter) alternatives)
                    )


openedPlan : Dict TypeName TypeDefinition -> List Parameter -> Result String Model.Plan
openedPlan types parameters =
    let
        slots =
            { types = types
            , inducted = Nothing
            , opened = True
            , bits = []
            , parts = 0
            , looked = False
            , levels = 1
            }
    in
    mapResultList (\parameter state -> slotsInput Dict.empty parameter.kind state) parameters slots
        |> Result.andThen
            (\( arguments, next ) ->
                if not next.looked then
                    Err "there is no list or recursive type to open"

                else
                    Ok
                        { arguments = arguments
                        , bits = next.bits
                        , isBounded = False
                        , sizes = []
                        }
            )


{-| Every value of the parameters at once. Of a list or a text it is only known that it is one.
-}
wholePlan : Int -> Dict TypeName TypeDefinition -> List Parameter -> Result String Model.Plan
wholePlan levels types parameters =
    { types = types, inducted = Nothing, opened = False, bits = [], parts = 0, looked = False, levels = levels }
        |> mapResultList (.kind >> slotsInput Dict.empty) parameters
        |> Result.map
            (\( arguments, { bits } ) ->
                { arguments = arguments, bits = bits, isBounded = False, sizes = [] }
            )
