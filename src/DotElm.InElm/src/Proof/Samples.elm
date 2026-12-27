module Proof.Samples exposing
    ( Readers
    , Writing
    , arguments
    , decode
    , definitions
    , isWord
    , numbers
    , parts
    , readers
    , writing
    )

{-| Reading the values of a generated case from its numbers, with one function for each type.
-}

import Array exposing (Array)
import Checked exposing (GlobalName, ModuleId, Type, TypeName, VariableInfo, typeName)
import Core
    exposing
        ( Binding(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Group(..)
        , Parameter
        , Step(..)
        )
import Dict exposing (Dict)
import Proof.Inputs as Inputs exposing (boolType, fromListOf, functionResults, intType, listType, samplesOf)
import Proof.Model exposing (Form(..), Plan, Shape, typeKey)
import Set exposing (Set)


type alias Readers =
    { home : ModuleId
    , forms : Dict String (List ( String, Shape ))
    , order : List Type
    , definitions : List Definition
    , nextLocal : Int
    }


expr : Type -> Core.Form -> Expr
expr kind form =
    Expr kind 0 form


exprType : Expr -> Type
exprType expression =
    case expression of
        Expr kind _ _ ->
            kind


exprForm : Expr -> Core.Form
exprForm expression =
    case expression of
        Expr _ _ form ->
            form


qualifiedName : GlobalName -> String
qualifiedName global =
    String.join "." (global.home.name ++ [ global.name ])


typesGiven : Type -> List Type
typesGiven kind =
    case fromListOf kind of
        Just _ ->
            case kind of
                Checked.Named _ given ->
                    given

                _ ->
                    []

        Nothing ->
            []


parts : Shape -> List Shape
parts shape =
    case shape.form of
        TupleShape items ->
            items

        CaseShape _ _ items ->
            items

        CallShape _ items ->
            items

        RecordShape fields ->
            List.map Tuple.second fields

        ConsShape head tail ->
            [ head, tail ]

        FunctionShape keys yes no ->
            keys ++ [ yes, no ]

        WholeSlot _ ->
            []

        BitSlot _ ->
            []

        TextSlot _ ->
            []

        UnitShape ->
            []

        NilShape ->
            []

        SelectShape _ _ _ ->
            []

        PickShape _ _ ->
            []


isWord : Expr -> Int -> Expr
isWord input number =
    wordIs input 0 number


wordIs : Expr -> Int -> Int -> Expr
wordIs input slotIndex number =
    let
        equalKind =
            Checked.Function intType (Checked.Function intType boolType)

        equal =
            expr equalKind (Core.External "Elm.Kernel.Utils.equal" [ intType ])

        first =
            decodeWord input slotIndex

        wanted =
            expr intType (Core.Constant (Number (String.fromInt number)))
    in
    expr boolType (Core.Apply equal [ first, wanted ])


decodeWord : Expr -> Int -> Expr
decodeWord input index =
    if index == 0 then
        expr intType (Core.Part input Head)

    else
        wordFrom index input


wordFrom : Int -> Expr -> Expr
wordFrom index target =
    if index == 0 then
        expr intType (Core.Part target Head)

    else
        wordFrom (index - 1) (expr listType (Core.Part target Tail))


bitExpr : Expr -> Int -> Expr
bitExpr input index =
    let
        equalKind =
            Checked.Function intType (Checked.Function intType boolType)

        equal =
            expr equalKind (Core.External "Elm.Kernel.Utils.equal" [ intType ])

        wanted =
            expr intType (Core.Constant (Number "1"))
    in
    expr boolType (Core.Apply equal [ decodeWord input index, wanted ])


assemble : Int -> Shape -> List Expr -> ( Expr, Int )
assemble nextLocal shape values =
    case shape.form of
        UnitShape ->
            ( expr shape.kind (Core.Constant Unit), nextLocal )

        TupleShape _ ->
            ( expr shape.kind (Core.Tuple values), nextLocal )

        RecordShape fields ->
            ( expr shape.kind
                (Core.Record (List.map2 (\( fieldName, _ ) value -> ( fieldName, value )) fields values))
            , nextLocal
            )

        CallShape globalName _ ->
            ( expr shape.kind (made shape values (Core.Global globalName (typesGiven shape.kind)))
            , nextLocal
            )

        CaseShape constructor types _ ->
            ( expr shape.kind (made shape values (Core.Constructor constructor types))
            , nextLocal
            )

        NilShape ->
            ( expr shape.kind (Core.ListOf []), nextLocal )

        ConsShape head _ ->
            ( expr shape.kind (made shape values (Core.External "Elm.Kernel.List.cons" [ head.kind ]))
            , nextLocal
            )

        FunctionShape keys _ _ ->
            assembleFunction shape keys values nextLocal

        WholeSlot _ ->
            ( expr shape.kind (Core.Impossible "A slot and a choice have no parts."), nextLocal )

        BitSlot _ ->
            ( expr shape.kind (Core.Impossible "A slot and a choice have no parts."), nextLocal )

        TextSlot _ ->
            ( expr shape.kind (Core.Impossible "A slot and a choice have no parts."), nextLocal )

        SelectShape _ _ _ ->
            ( expr shape.kind (Core.Impossible "A slot and a choice have no parts."), nextLocal )

        PickShape _ _ ->
            ( expr shape.kind (Core.Impossible "A slot and a choice have no parts."), nextLocal )


made : Shape -> List Expr -> Core.Form -> Core.Form
made shape values head =
    let
        headExpr =
            expr (Checked.arrows (List.map exprType values) shape.kind) head
    in
    if List.isEmpty values then
        exprForm headExpr

    else
        Core.Apply headExpr values


splitAt : Int -> List item -> ( List item, List item )
splitAt count items =
    ( List.take count items, List.drop count items )


assembleFunction : Shape -> List Shape -> List Expr -> Int -> ( Expr, Int )
assembleFunction shape keys values nextLocal =
    let
        ( expectedValues, resultValues ) =
            splitAt (List.length keys) values

        parameters =
            List.indexedMap
                (\index key ->
                    { local = nextLocal + index + 1
                    , name = "arg" ++ String.fromInt (index + 1)
                    , kind = key.kind
                    }
                )
                keys

        nextAfter =
            nextLocal + List.length keys

        given =
            parameters
                |> List.map (\item -> expr item.kind (Core.Local item.local []))

        tuple items =
            case items of
                [ one ] ->
                    one

                _ ->
                    expr (Checked.Tuple (List.map exprType items)) (Core.Tuple items)

        actual =
            tuple given

        expected =
            tuple expectedValues

        equalKind =
            Checked.Function (exprType actual) (Checked.Function (exprType actual) boolType)

        equal =
            expr equalKind (Core.External "Elm.Kernel.Utils.equal" [ exprType actual ])

        condition =
            expr boolType (Core.Apply equal [ actual, expected ])
    in
    case resultValues of
        yes :: no :: _ ->
            ( expr shape.kind
                (Core.Lambda parameters (expr (exprType yes) (Core.If condition yes no)))
            , nextAfter
            )

        _ ->
            ( expr shape.kind (Core.Impossible "A function shape has no result."), nextAfter )


decode : Expr -> Shape -> Expr
decode input shape =
    decodeWith 4000000 input shape |> Tuple.first


decodeWith : Int -> Expr -> Shape -> ( Expr, Int )
decodeWith nextLocal input shape =
    case shape.form of
        WholeSlot index ->
            ( expr shape.kind (exprForm (decodeWord input index)), nextLocal )

        BitSlot index ->
            ( expr shape.kind (exprForm (bitExpr input index)), nextLocal )

        TextSlot index ->
            ( decodeText input shape.kind index (samplesOf shape.kind), nextLocal )

        SelectShape index yesShape noShape ->
            let
                condition =
                    bitExpr input index

                ( noExpr, afterNo ) =
                    decodeWith nextLocal input noShape

                ( yesExpr, afterYes ) =
                    decodeWith afterNo input yesShape
            in
            ( expr shape.kind (Core.If condition noExpr yesExpr), afterYes )

        PickShape index items ->
            decodePick input shape.kind index items 0 nextLocal

        UnitShape ->
            decodePartsAssemble nextLocal input shape

        TupleShape _ ->
            decodePartsAssemble nextLocal input shape

        RecordShape _ ->
            decodePartsAssemble nextLocal input shape

        CaseShape _ _ _ ->
            decodePartsAssemble nextLocal input shape

        NilShape ->
            decodePartsAssemble nextLocal input shape

        ConsShape _ _ ->
            decodePartsAssemble nextLocal input shape

        CallShape _ _ ->
            decodePartsAssemble nextLocal input shape

        FunctionShape _ _ _ ->
            decodePartsAssemble nextLocal input shape


decodeText : Expr -> Type -> Int -> List Constant -> Expr
decodeText input kind index choices =
    chooseText input kind index choices 0


chooseText : Expr -> Type -> Int -> List Constant -> Int -> Expr
chooseText input kind index choices number =
    case choices of
        [] ->
            expr kind (Core.Impossible "A text type has no samples.")

        [ only ] ->
            expr kind (Core.Constant only)

        first :: rest ->
            let
                condition =
                    wordIs input index number

                firstExpr =
                    expr kind (Core.Constant first)

                restExpr =
                    chooseText input kind index rest (number + 1)
            in
            expr kind (Core.If condition firstExpr restExpr)


decodePick : Expr -> Type -> Int -> List Shape -> Int -> Int -> ( Expr, Int )
decodePick input kind index items number nextLocal =
    case items of
        [] ->
            ( expr kind (Core.Impossible "A choice has no shapes."), nextLocal )

        [ only ] ->
            decodeWith nextLocal input only

        first :: rest ->
            let
                condition =
                    wordIs input index number

                ( firstExpr, afterFirst ) =
                    decodeWith nextLocal input first

                ( restExpr, afterRest ) =
                    decodePick input kind index rest (number + 1) afterFirst
            in
            ( expr kind (Core.If condition firstExpr restExpr), afterRest )


decodePartsAssemble : Int -> Expr -> Shape -> ( Expr, Int )
decodePartsAssemble nextLocal input shape =
    let
        ( values, afterParts ) =
            decodeParts input nextLocal (parts shape)
    in
    assemble afterParts shape values


decodeParts : Expr -> Int -> List Shape -> ( List Expr, Int )
decodeParts input nextLocal shapes =
    case shapes of
        [] ->
            ( [], nextLocal )

        first :: rest ->
            let
                ( one, afterFirst ) =
                    decodeWith nextLocal input first

                ( more, last ) =
                    decodeParts input afterFirst rest
            in
            ( one :: more, last )



-- READERS


formName : Shape -> String
formName shape =
    case shape.form of
        CaseShape constructor _ _ ->
            "case " ++ constructor.name

        CallShape global _ ->
            "call " ++ qualifiedName global

        NilShape ->
            "nil"

        ConsShape _ _ ->
            "cons"

        WholeSlot _ ->
            ""

        BitSlot _ ->
            ""

        TextSlot _ ->
            ""

        UnitShape ->
            ""

        TupleShape _ ->
            ""

        RecordShape _ ->
            ""

        SelectShape _ _ _ ->
            ""

        PickShape _ _ ->
            ""

        FunctionShape _ _ _ ->
            ""


variants : Plan -> Maybe (List (List Shape))
variants plan =
    if List.isEmpty plan.sizes || not (List.isEmpty (functionResults plan)) then
        Nothing

    else
        Just (List.map pickItems plan.arguments)


pickItems : Shape -> List Shape
pickItems shape =
    case shape.form of
        PickShape _ items ->
            items

        WholeSlot _ ->
            []

        BitSlot _ ->
            []

        TextSlot _ ->
            []

        UnitShape ->
            []

        TupleShape _ ->
            []

        RecordShape _ ->
            []

        CaseShape _ _ _ ->
            []

        NilShape ->
            []

        ConsShape _ _ ->
            []

        SelectShape _ _ _ ->
            []

        CallShape _ _ ->
            []

        FunctionShape _ _ _ ->
            []


learnShape :
    Dict String (List ( String, Shape ))
    -> List Type
    -> Shape
    -> ( Dict String (List ( String, Shape )), List Type )
learnShape forms order shape =
    let
        key =
            typeKey shape.kind

        name =
            formName shape

        ( nextForms, nextOrder ) =
            case Dict.get key forms of
                Just known ->
                    if List.any (\( other, _ ) -> other == name) known then
                        ( forms, order )

                    else
                        ( Dict.insert key (known ++ [ ( name, shape ) ]) forms
                        , order
                        )

                Nothing ->
                    ( Dict.insert key [ ( name, shape ) ] forms
                    , order ++ [ shape.kind ]
                    )
    in
    List.foldl
        (\child ( currentForms, currentOrder ) ->
            learnShape currentForms currentOrder child
        )
        ( nextForms, nextOrder )
        (parts shape)


learnPlans :
    List Plan
    -> Dict String (List ( String, Shape ))
    -> List Type
    -> ( Dict String (List ( String, Shape )), List Type )
learnPlans plans forms order =
    List.foldl
        (\plan current ->
            case variants plan of
                Nothing ->
                    current

                Just argumentLists ->
                    List.foldl
                        (\variantShapes argState ->
                            List.foldl
                                (\shape ( nextForms, nextOrder ) ->
                                    learnShape nextForms nextOrder shape
                                )
                                argState
                                variantShapes
                        )
                        current
                        argumentLists
        )
        ( forms, order )
        plans


typeIndex : Type -> List Type -> Int
typeIndex kind order =
    let
        loop index remaining =
            case remaining of
                [] ->
                    -1

                first :: rest ->
                    if typeKey first == typeKey kind then
                        index

                    else
                        loop (index + 1) rest
    in
    loop 0 order


resultOf : Type -> Type
resultOf kind =
    Checked.Tuple [ kind, listType ]


readAll :
    ModuleId
    -> List Type
    -> Dict String (List ( String, Shape ))
    -> List Type
    -> Expr
    -> (List Expr -> Expr -> Int -> ( Expr, Int ))
    -> Int
    -> ( Expr, Int )
readAll home order forms kinds input useThem nextLocal =
    case kinds of
        [] ->
            useThem [] input nextLocal

        kind :: rest ->
            let
                local =
                    nextLocal + 1

                readName =
                    { home = home, name = "read" ++ String.fromInt (typeIndex kind order) }

                resultKind =
                    resultOf kind

                read =
                    expr (Checked.Function listType resultKind) (Core.Global readName [])

                result =
                    expr resultKind (Core.Apply read [ input ])

                part index partKind =
                    expr partKind
                        (Core.Part (expr resultKind (Core.Local local [])) (Item index))

                bodyInput =
                    part 1 listType

                ( bodyExpr, afterBody ) =
                    readAll home
                        order
                        forms
                        rest
                        bodyInput
                        (\values left counter ->
                            useThem (part 0 kind :: values) left counter
                        )
                        local

                binding =
                    Binding local "read" [] result
            in
            ( expr (exprType bodyExpr) (Core.Let (Group False [ binding ]) bodyExpr)
            , afterBody
            )


after : Expr -> Expr
after expression =
    expr listType (Core.Part expression Tail)


pair : Expr -> Expr -> Expr
pair value rest =
    expr (resultOf (exprType value)) (Core.Tuple [ value, rest ])


readForm :
    ModuleId
    -> List Type
    -> Dict String (List ( String, Shape ))
    -> Expr
    -> Shape
    -> Int
    -> ( Expr, Int )
readForm home order forms input shape nextLocal =
    case shape.form of
        WholeSlot _ ->
            ( pair (decode input { shape | form = WholeSlot 0 }) (after input)
            , nextLocal
            )

        BitSlot _ ->
            ( pair (decode input { shape | form = BitSlot 0 }) (after input)
            , nextLocal
            )

        TextSlot _ ->
            ( pair (decode input { shape | form = TextSlot 0 }) (after input)
            , nextLocal
            )

        _ ->
            let
                kinds =
                    parts shape |> List.map .kind
            in
            readAll home
                order
                forms
                kinds
                input
                (\values rest counter ->
                    let
                        ( value, afterAssemble ) =
                            assemble counter shape values
                    in
                    ( pair value rest, afterAssemble )
                )
                nextLocal


chooseForms :
    ModuleId
    -> List Type
    -> Dict String (List ( String, Shape ))
    -> Type
    -> Expr
    -> List ( String, Shape )
    -> Int
    -> Int
    -> ( Expr, Int )
chooseForms home order forms kind input choices index nextLocal =
    case choices of
        [] ->
            ( expr (resultOf kind) (Core.Impossible "A type that is read has a form.")
            , nextLocal
            )

        [ ( _, last ) ] ->
            readForm home order forms (after input) last nextLocal

        ( _, first ) :: rest ->
            let
                condition =
                    isWord input index

                ( firstExpr, afterFirst ) =
                    readForm home order forms (after input) first nextLocal

                ( restExpr, afterRest ) =
                    chooseForms home order forms kind input rest (index + 1) afterFirst
            in
            ( expr (resultOf kind) (Core.If condition firstExpr restExpr), afterRest )


readDefinition :
    ModuleId
    -> List Type
    -> Dict String (List ( String, Shape ))
    -> Type
    -> Int
    -> ( Definition, Int )
readDefinition home order forms kind nextLocal =
    let
        parameter =
            { local = 0, name = "inputs", kind = listType }

        input =
            expr listType (Core.Local 0 [])

        namedForms =
            Dict.get (typeKey kind) forms |> Maybe.withDefault []

        ( body, afterBody ) =
            case namedForms of
                [ ( _, only ) ] ->
                    readForm home order forms input only nextLocal

                several ->
                    if List.isEmpty several then
                        ( expr (resultOf kind) (Core.Impossible "A type that is read has a form.")
                        , nextLocal
                        )

                    else
                        chooseForms home order forms kind input several 0 nextLocal

        name =
            { home = home, name = "read" ++ String.fromInt (typeIndex kind order) }
    in
    ( { name = name
      , quantified = []
      , body = expr (Checked.Function listType (resultOf kind)) (Core.Lambda [ parameter ] body)
      }
    , afterBody
    )


buildDefinitions :
    ModuleId
    -> List Type
    -> Dict String (List ( String, Shape ))
    -> List Type
    -> Int
    -> List Definition
    -> ( List Definition, Int )
buildDefinitions home order forms kinds nextLocal done =
    case kinds of
        [] ->
            ( List.reverse done, nextLocal )

        kind :: rest ->
            let
                ( definition, afterDefinition ) =
                    readDefinition home order forms kind nextLocal
            in
            buildDefinitions home order forms rest afterDefinition (definition :: done)


readers : ModuleId -> List Plan -> Readers
readers home plans =
    let
        ( forms, order ) =
            learnPlans plans Dict.empty []

        ( madeDefinitions, nextLocal ) =
            buildDefinitions home order forms order 5000000 []
    in
    { home = home
    , forms = forms
    , order = order
    , definitions = madeDefinitions
    , nextLocal = nextLocal
    }


definitions : Readers -> List Definition
definitions readerSet =
    readerSet.definitions


arguments : Readers -> Plan -> Expr -> (List Expr -> Expr) -> Expr
arguments readerSet plan input useThem =
    case variants plan of
        Nothing ->
            useThem (List.map (decode input) plan.arguments)

        Just _ ->
            let
                kinds =
                    List.map .kind plan.arguments

                ( body, _ ) =
                    readAll readerSet.home
                        readerSet.order
                        readerSet.forms
                        kinds
                        input
                        (\values _ counter -> ( useThem values, counter ))
                        readerSet.nextLocal
            in
            body


formIndex : String -> List ( String, Shape ) -> Int
formIndex wanted known =
    let
        loop index remaining =
            case remaining of
                [] ->
                    -1

                ( name, _ ) :: rest ->
                    if name == wanted then
                        index

                    else
                        loop (index + 1) rest
    in
    loop 0 known


pickAt : Int -> List Shape -> Maybe Shape
pickAt index items =
    items |> List.drop index |> List.head


{-| How the numbers of a case are written for its reader: as they are, or in the order that the reader wants for the
shapes that the first number chooses.
-}
type Writing
    = AsTheyAre
    | InOrder (Array (List Number))


{-| A number that is the same in every case, or the one at that place in the case.
-}
type Number
    = Fixed String
    | At Int


{-| This goes through all shapes, which may be many, so it is done once for all cases.
-}
writing : Readers -> Plan -> Writing
writing readerSet plan =
    let
        ofChoice choices chosen =
            choices |> List.filterMap (pickAt chosen) |> List.concatMap (written readerSet)
    in
    case variants plan of
        Nothing ->
            AsTheyAre

        Just choices ->
            choices
                |> List.map List.length
                |> List.maximum
                |> Maybe.withDefault 0
                |> (\count -> Array.initialize count (ofChoice choices))
                |> InOrder


written : Readers -> Shape -> List Number
written readerSet shape =
    case shape.form of
        WholeSlot slot ->
            [ At slot ]

        BitSlot slot ->
            [ At slot ]

        TextSlot slot ->
            [ At slot ]

        _ ->
            let
                known =
                    Dict.get (typeKey shape.kind) readerSet.forms |> Maybe.withDefault []

                selector =
                    if List.length known > 1 then
                        [ formIndex (formName shape) known |> String.fromInt |> Fixed ]

                    else
                        []
            in
            selector ++ List.concatMap (written readerSet) (parts shape)


numbers : Writing -> List String -> List String
numbers way values =
    case way of
        AsTheyAre ->
            values

        InOrder choices ->
            let
                slots =
                    Array.fromList values

                numberOf number =
                    case number of
                        Fixed text ->
                            text

                        At slot ->
                            Array.get slot slots |> Maybe.withDefault "0"

                chosen =
                    values |> List.head |> Maybe.andThen String.toInt |> Maybe.withDefault 0
            in
            Array.get chosen choices |> Maybe.withDefault [] |> List.map numberOf
