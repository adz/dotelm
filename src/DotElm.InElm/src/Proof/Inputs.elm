module Proof.Inputs exposing
    ( boolType
    , fromListOf
    , functionResults
    , functionRuleOutputs
    , globals
    , intType
    , listType
    , make
    , makeSampled
    , makeSampledWithin
    , nextSeed
    , sample
    , sampleShown
    , samplesOf
    , show
    , stringType
    , texts
    )

{-| Finite data for sampling and proving: what each type is made of, how to try values, and how to print them.
-}

import Array exposing (Array)
import Bitwise
import Checked exposing (GlobalName, ModuleId, Type, TypeName, VariableInfo, typeName)
import Core exposing (Case, Constant(..), Definition, Expr(..), TypeDefinition)
import Dict exposing (Dict)
import Proof.Model exposing (Form(..), Plan, Shape, typeKey)
import Set exposing (Set)
import Types


coreName : List String -> String -> GlobalName
coreName moduleName className =
    { home = { package = "elm/core@1.0.5", name = moduleName }, name = className }


intType : Type
intType =
    Checked.Named (coreName [ "Basics" ] "Int") []


boolType : Type
boolType =
    Checked.Named (coreName [ "Basics" ] "Bool") []


listType : Type
listType =
    Checked.Named (coreName [ "List" ] "List") [ intType ]


stringType : Type
stringType =
    Checked.Named (coreName [ "String" ] "String") []


sameType : Type -> Type -> Bool
sameType first second =
    typeKey first == typeKey second


primitiveOf : GlobalName -> Maybe String
primitiveOf global =
    if String.startsWith "elm/core@" global.home.package then
        case ( global.home.name, global.name ) of
            ( [ "Basics" ], "Int" ) ->
                Just "Int"

            ( [ "Basics" ], "Float" ) ->
                Just "Float"

            ( [ "Basics" ], "Bool" ) ->
                Just "Bool"

            ( [ "Char" ], "Char" ) ->
                Just "Char"

            ( [ "String" ], "String" ) ->
                Just "String"

            ( [ "List" ], "List" ) ->
                Just "List"

            _ ->
                Nothing

    else
        Nothing


isPrimitiveOf : List String -> String -> Type -> Bool
isPrimitiveOf moduleName className kind =
    case kind of
        Checked.Named global [] ->
            String.startsWith "elm/core@" global.home.package
                && global.home.name
                == moduleName
                && global.name
                == className

        _ ->
            False


{-| The function that makes such a value of a list, and the type of that list.
-}
fromListOf : Type -> Maybe ( GlobalName, Type )
fromListOf kind =
    case kind of
        Checked.Named global given ->
            let
                made item =
                    Just ( { global | name = "fromList" }, Checked.Named (coreName [ "List" ] "List") [ item ] )
            in
            if String.startsWith "elm/core@" global.home.package then
                case ( global.home.name, global.name, given ) of
                    ( [ "Dict" ], "Dict", [ keyKind, valueKind ] ) ->
                        made (Checked.Tuple [ keyKind, valueKind ])

                    ( [ "Set" ], "Set", [ elementKind ] ) ->
                        made elementKind

                    ( [ "Array" ], "Array", [ elementKind ] ) ->
                        made elementKind

                    _ ->
                        Nothing

            else
                Nothing

        _ ->
            Nothing


isTried : Type -> Bool
isTried kind =
    isPrimitiveOf [ "Basics" ] "Float" kind
        || isPrimitiveOf [ "Char" ] "Char" kind
        || (case fromListOf kind of
                Just _ ->
                    True

                Nothing ->
                    False
           )


isSampled : Type -> Bool
isSampled kind =
    isPrimitiveOf [ "String" ] "String" kind
        || isPrimitiveOf [ "Basics" ] "Float" kind
        || isPrimitiveOf [ "Char" ] "Char" kind


typeText : Type -> String
typeText kind =
    case kind of
        Checked.Variable id ->
            "'" ++ String.fromInt id

        Checked.Named global [] ->
            qualifiedName global

        Checked.Named global items ->
            "(" ++ qualifiedName global ++ " " ++ String.join " " (List.map typeText items) ++ ")"

        Checked.Function argument result ->
            "(" ++ typeText argument ++ " -> " ++ typeText result ++ ")"

        Checked.Unit ->
            "()"

        Checked.Tuple items ->
            "(" ++ String.join ", " (List.map typeText items) ++ ")"

        Checked.Record fields tail ->
            let
                rest =
                    case tail of
                        Just id ->
                            "'" ++ String.fromInt id ++ " | "

                        Nothing ->
                            ""

                field ( fieldName, fieldKind ) =
                    fieldName ++ ": " ++ typeText fieldKind
            in
            "{" ++ rest ++ String.join ", " (Dict.toList fields |> List.map field) ++ "}"

        Checked.Poison _ ->
            "?"


qualifiedName : GlobalName -> String
qualifiedName global =
    String.join "." global.home.name ++ "." ++ global.name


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
        Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Checked.Variable id)) kind



-- BUILDING A PLAN


type alias Builder =
    { slots : List Bool, count : Int, isBounded : Bool }


nextSlot : Bool -> Builder -> ( Int, Builder )
nextSlot bit state =
    ( List.length state.slots, { state | slots = bit :: state.slots } )


buildMany :
    (item -> Builder -> Result String ( Shape, Builder ))
    -> List item
    -> Builder
    -> Result String ( List Shape, Builder )
buildMany build items state =
    case items of
        [] ->
            Ok ( [], state )

        item :: rest ->
            case build item state of
                Err reason ->
                    Err reason

                Ok ( shape, after ) ->
                    case buildMany build rest after of
                        Err reason ->
                            Err reason

                        Ok ( shapes, last ) ->
                            Ok ( shape :: shapes, last )


buildShape :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> Builder
    -> Result String ( Shape, Builder )
buildShape types active kind state =
    let
        count =
            state.count + 1
    in
    if count > 256 then
        Err "input shape exceeds 256 parts"

    else
        buildForm types active kind { state | count = count }


buildForm :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> Builder
    -> Result String ( Shape, Builder )
buildForm types active kind state =
    if sameType kind intType then
        let
            ( index, after ) =
                nextSlot False state
        in
        Ok ( { kind = kind, form = WholeSlot index }, after )

    else if sameType kind boolType then
        let
            ( index, after ) =
                nextSlot True state
        in
        Ok ( { kind = kind, form = BitSlot index }, after )

    else
        buildOtherForm types active kind state


buildOtherForm :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> Builder
    -> Result String ( Shape, Builder )
buildOtherForm types active kind state =
    case kind of
        Checked.Unit ->
            Ok ( { kind = kind, form = UnitShape }, state )

        Checked.Function _ _ ->
            buildFunction types active kind state

        Checked.Tuple items ->
            buildMany (buildShape types active) items state
                |> Result.map
                    (\( shapes, after ) ->
                        ( { kind = kind, form = TupleShape shapes }, after )
                    )

        Checked.Record fields tail ->
            case tail of
                Nothing ->
                    buildRecord types active kind (Dict.toList fields) state

                Just _ ->
                    Err
                        ("input type "
                            ++ typeText kind
                            ++ " needs a concrete, closed data annotation"
                        )

        Checked.Named global given ->
            buildNamedForm types active kind global given state

        Checked.Variable _ ->
            Err
                ("input type "
                    ++ typeText kind
                    ++ " needs a concrete, closed data annotation"
                )

        Checked.Poison _ ->
            Err
                ("input type "
                    ++ typeText kind
                    ++ " needs a concrete, closed data annotation"
                )


buildNamedForm :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> GlobalName
    -> List Type
    -> Builder
    -> Result String ( Shape, Builder )
buildNamedForm types active kind global given state =
    if primitiveOf global == Just "List" && List.length given == 1 then
        buildListShape types
            active
            kind
            (List.head given |> Maybe.withDefault intType)
            3
            { state | isBounded = True }

    else if primitiveOf global == Just "String" then
        let
            ( index, after ) =
                nextSlot False state
        in
        Ok ( { kind = kind, form = TextSlot index }, after )

    else if isTried kind then
        Err "recursive input: these are tried, not proved"

    else
        buildNamed types active kind global given state


buildRecord :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> List ( String, Type )
    -> Builder
    -> Result String ( Shape, Builder )
buildRecord types active kind fields state =
    buildRecordFields types active fields state
        |> Result.map (\( pairs, after ) -> ( { kind = kind, form = RecordShape pairs }, after ))


buildRecordFields :
    Dict TypeName TypeDefinition
    -> Set String
    -> List ( String, Type )
    -> Builder
    -> Result String ( List ( String, Shape ), Builder )
buildRecordFields types active fields state =
    case fields of
        [] ->
            Ok ( [], state )

        ( fieldName, fieldKind ) :: rest ->
            case buildShape types active fieldKind state of
                Err reason ->
                    Err reason

                Ok ( shape, afterShape ) ->
                    case buildRecordFields types active rest afterShape of
                        Err reason ->
                            Err reason

                        Ok ( shapes, last ) ->
                            Ok ( ( fieldName, shape ) :: shapes, last )


buildListShape :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> Type
    -> Int
    -> Builder
    -> Result String ( Shape, Builder )
buildListShape types active kind element remaining state =
    let
        nil =
            { kind = kind, form = NilShape }
    in
    if remaining == 0 then
        Ok ( nil, state )

    else
        let
            ( selectIndex, afterSelect ) =
                nextSlot True state
        in
        case buildShape types active element afterSelect of
            Err reason ->
                Err reason

            Ok ( head, afterHead ) ->
                case buildListShape types active kind element (remaining - 1) afterHead of
                    Err reason ->
                        Err reason

                    Ok ( tail, afterTail ) ->
                        Ok
                            ( { kind = kind
                              , form = SelectShape selectIndex nil { kind = kind, form = ConsShape head tail }
                              }
                            , afterTail
                            )


buildFunction :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> Builder
    -> Result String ( Shape, Builder )
buildFunction types active kind state =
    let
        ( arguments, resultKind ) =
            Types.split kind
    in
    case checkComparable types arguments of
        Err reason ->
            Err reason

        Ok () ->
            case buildMany (buildShape types active) arguments state of
                Err reason ->
                    Err reason

                Ok ( keys, afterKeys ) ->
                    case buildShape types active resultKind afterKeys of
                        Err reason ->
                            Err reason

                        Ok ( yes, afterYes ) ->
                            case buildShape types active resultKind afterYes of
                                Err reason ->
                                    Err reason

                                Ok ( no, afterNo ) ->
                                    Ok ( { kind = kind, form = FunctionShape keys yes no }, afterNo )


buildNamed :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> GlobalName
    -> List Type
    -> Builder
    -> Result String ( Shape, Builder )
buildNamed types active kind global given state =
    if Set.member (typeKey kind) active then
        Err "recursive input type has no finite bound"

    else
        case Dict.get (typeName global) types of
            Just definition ->
                if List.isEmpty definition.cases then
                    Err ("input type " ++ typeText kind ++ " is not generated")

                else
                    let
                        nextActive =
                            Set.insert (typeKey kind) active
                    in
                    case
                        buildMany
                            (buildCaseShape types nextActive kind given definition)
                            definition.cases
                            state
                    of
                        Err reason ->
                            Err reason

                        Ok ( cases, afterCases ) ->
                            selectCases kind cases afterCases

            Nothing ->
                Err ("input type " ++ typeText kind ++ " is not generated")


buildCaseShape :
    Dict TypeName TypeDefinition
    -> Set String
    -> Type
    -> List Type
    -> TypeDefinition
    -> ( Case, List Type )
    -> Builder
    -> Result String ( Shape, Builder )
buildCaseShape types active kind given definition ( constructor, fields ) state =
    let
        fieldKinds =
            List.map (instantiate definition.parameters given) fields
    in
    buildMany (buildShape types active) fieldKinds state
        |> Result.map
            (\( shapes, after ) -> ( { kind = kind, form = CaseShape constructor given shapes }, after ))


selectCases :
    Type
    -> List Shape
    -> Builder
    -> Result String ( Shape, Builder )
selectCases kind cases state =
    case cases of
        [] ->
            Err "input type has no constructors"

        [ only ] ->
            Ok ( only, state )

        first :: rest ->
            let
                ( index, afterSlot ) =
                    nextSlot True state
            in
            case selectCases kind rest afterSlot of
                Err reason ->
                    Err reason

                Ok ( tail, after ) ->
                    Ok ( { kind = kind, form = SelectShape index first tail }, after )


checkComparable : Dict TypeName TypeDefinition -> List Type -> Result String ()
checkComparable types arguments =
    if List.all (comparable types Set.empty) arguments then
        Ok ()

    else
        Err "function domains containing functions are not generated"


comparable : Dict TypeName TypeDefinition -> Set String -> Type -> Bool
comparable types active kind =
    if Set.member (typeKey kind) active then
        True

    else if Set.size active >= 256 then
        False

    else
        let
            nextActive =
                Set.insert (typeKey kind) active
        in
        case kind of
            Checked.Function _ _ ->
                False

            Checked.Tuple items ->
                List.all (comparable types nextActive) items

            Checked.Record fields _ ->
                Dict.values fields |> List.all (comparable types nextActive)

            Checked.Named global given ->
                case Dict.get (typeName global) types of
                    Just definition ->
                        definition.cases
                            |> List.all
                                (\( _, fields ) ->
                                    fields
                                        |> List.all
                                            (instantiate definition.parameters given
                                                >> comparable types nextActive
                                            )
                                )

                    Nothing ->
                        List.all (comparable types nextActive) given

            _ ->
                True


make : Dict TypeName TypeDefinition -> List Type -> Result String Plan
make types arguments =
    let
        start =
            { slots = [], count = 0, isBounded = False }
    in
    case buildMany (buildShape types Set.empty) arguments start of
        Err reason ->
            Err reason

        Ok ( shapes, end ) ->
            Ok
                { arguments = shapes
                , bits = List.reverse end.slots
                , isBounded = end.isBounded
                , sizes = []
                }



-- SAMPLING WITH RECURSIVE TYPES


{-| `hidden` has the types whose constructors can't be used here, so that only calls of `producers` make their values.
-}
type alias Sampling =
    { types : Dict TypeName TypeDefinition
    , hidden : Set TypeName
    , producers : Dict TypeName Definition
    , work : Int
    , memo : Dict ( String, Int ) (List ( Shape, Int ))
    , producerMemo : Dict ( String, Int ) (List ( Shape, Int ))
    }


type alias Work value =
    Sampling -> Result String ( value, Sampling )


workValue : value -> Work value
workValue value state =
    Ok ( value, state )


workFail : String -> Work value
workFail reason _ =
    Err reason


workAndThen : (first -> Work second) -> Work first -> Work second
workAndThen next work state =
    case work state of
        Err reason ->
            Err reason

        Ok ( value, after ) ->
            next value after


workMap : (first -> second) -> Work first -> Work second
workMap change work =
    workAndThen (\value -> workValue (change value)) work


capList : List item -> Work (List item)
capList items state =
    let
        count =
            List.length items

        work =
            state.work + count
    in
    if work > 20000 || count > 512 then
        Err "recursive shape enumeration exceeds its 512-shape / 20000-part bound"

    else
        Ok ( items, { state | work = work } )


bumpWork : Work ()
bumpWork state =
    let
        work =
            state.work + 1
    in
    if work > 20000 then
        Err "recursive input productivity exceeds the 20000-part bound"

    else
        Ok ( (), { state | work = work } )


finiteAll : Set String -> List Type -> Work Bool
finiteAll active kinds state =
    case kinds of
        [] ->
            Ok ( True, state )

        kind :: rest ->
            case finite active kind state of
                Err reason ->
                    Err reason

                Ok ( False, after ) ->
                    Ok ( False, after )

                Ok ( True, after ) ->
                    finiteAll active rest after


finite : Set String -> Type -> Work Bool
finite active kind state =
    if Set.member (typeKey kind) active then
        Ok ( False, state )

    else
        case bumpWork state of
            Err reason ->
                Err reason

            Ok ( (), afterWork ) ->
                finiteKind (Set.insert (typeKey kind) active) kind afterWork


finiteKind : Set String -> Type -> Work Bool
finiteKind active kind state =
    if sameType kind intType || sameType kind boolType || sameType kind stringType then
        Ok ( True, state )

    else if isTried kind then
        Ok ( True, state )

    else
        case kind of
            Checked.Unit ->
                Ok ( True, state )

            Checked.Function argument result ->
                case finite active argument state of
                    Err reason ->
                        Err reason

                    Ok ( False, after ) ->
                        Ok ( False, after )

                    Ok ( True, after ) ->
                        finite active result after

            Checked.Tuple items ->
                finiteAll active items state

            Checked.Record fields tail ->
                case tail of
                    Nothing ->
                        finiteAll active (Dict.values fields) state

                    Just _ ->
                        Ok ( False, state )

            Checked.Named global given ->
                if primitiveOf global == Just "List" then
                    Ok ( True, state )

                else
                    case Dict.get (typeName global) state.types of
                        Just definition ->
                            finiteCases active given definition definition.cases state

                        Nothing ->
                            Ok ( False, state )

            Checked.Variable _ ->
                Ok ( False, state )

            Checked.Poison _ ->
                Ok ( False, state )


finiteCases :
    Set String
    -> List Type
    -> TypeDefinition
    -> List ( Case, List Type )
    -> Work Bool
finiteCases active given definition cases state =
    case cases of
        [] ->
            Ok ( False, state )

        ( _, fields ) :: rest ->
            let
                kinds =
                    List.map (instantiate definition.parameters given) fields
            in
            case finiteAll active kinds state of
                Err reason ->
                    Err reason

                Ok ( True, after ) ->
                    Ok ( True, after )

                Ok ( False, after ) ->
                    finiteCases active given definition rest after


valuesAt : Int -> Type -> Work (List ( Shape, Int ))
valuesAt fuel kind =
    if sameType kind intType then
        capList [ ( { kind = kind, form = WholeSlot -1 }, 0 ) ]

    else if sameType kind boolType then
        capList [ ( { kind = kind, form = BitSlot -1 }, 0 ) ]

    else if isSampled kind then
        capList [ ( { kind = kind, form = TextSlot -1 }, 0 ) ]

    else
        case fromListOf kind of
            Just ( makeName, listKind ) ->
                sampleValues fuel listKind
                    |> workAndThen
                        (\found ->
                            capList
                                (List.map
                                    (\( items, size ) ->
                                        ( { kind = kind, form = CallShape makeName [ items ] }, size )
                                    )
                                    found
                                )
                        )

            Nothing ->
                valuesRegular fuel kind


valuesRegular : Int -> Type -> Work (List ( Shape, Int ))
valuesRegular fuel kind =
    case kind of
        Checked.Unit ->
            capList [ ( { kind = kind, form = UnitShape }, 0 ) ]

        Checked.Function _ _ ->
            valuesFunction fuel kind

        Checked.Tuple items ->
            sampleFields fuel items
                |> workAndThen
                    (\combinations ->
                        capList
                            (List.map
                                (\( shapes, size ) ->
                                    ( { kind = kind, form = TupleShape shapes }, size )
                                )
                                combinations
                            )
                    )

        Checked.Record fields tail ->
            case tail of
                Nothing ->
                    valuesRecord fuel kind fields

                Just _ ->
                    workFail
                        ("input type "
                            ++ typeText kind
                            ++ " needs a concrete, closed data annotation"
                        )

        Checked.Named global given ->
            if primitiveOf global == Just "List" && List.length given == 1 then
                valuesList fuel kind (List.head given |> Maybe.withDefault intType)

            else
                valuesNamed fuel kind global given

        Checked.Variable _ ->
            workFail
                ("input type "
                    ++ typeText kind
                    ++ " needs a concrete, closed data annotation"
                )

        Checked.Poison _ ->
            workFail
                ("input type "
                    ++ typeText kind
                    ++ " needs a concrete, closed data annotation"
                )


valuesRecord : Int -> Type -> Dict String Type -> Work (List ( Shape, Int ))
valuesRecord fuel kind fields =
    let
        names =
            Dict.keys fields

        kinds =
            Dict.values fields
    in
    sampleFields fuel kinds
        |> workAndThen
            (\combinations ->
                capList
                    (List.map
                        (\( shapes, size ) ->
                            ( { kind = kind
                              , form = RecordShape (List.map2 Tuple.pair names shapes)
                              }
                            , size
                            )
                        )
                        combinations
                    )
            )


valuesFunction : Int -> Type -> Work (List ( Shape, Int ))
valuesFunction fuel kind state =
    let
        ( arguments, resultKind ) =
            Types.split kind
    in
    case checkComparable state.types arguments of
        Err reason ->
            Err reason

        Ok () ->
            case sampleFields fuel (arguments ++ [ resultKind, resultKind ]) state of
                Err reason ->
                    Err reason

                Ok ( combinations, after ) ->
                    let
                        count =
                            List.length arguments

                        fallback =
                            { kind = resultKind, form = UnitShape }
                    in
                    let
                        made =
                            List.map
                                (\( items, size ) ->
                                    let
                                        keys =
                                            List.take count items
                                    in
                                    ( { kind = kind
                                      , form =
                                            FunctionShape keys
                                                (itemAt count items fallback)
                                                (itemAt (count + 1) items fallback)
                                      }
                                    , size
                                    )
                                )
                                combinations
                    in
                    capList made after


itemAt : Int -> List item -> item -> item
itemAt index items fallback =
    items |> List.drop index |> List.head |> Maybe.withDefault fallback


valuesList : Int -> Type -> Type -> Work (List ( Shape, Int ))
valuesList fuel kind element state =
    let
        nil =
            ( { kind = kind, form = NilShape }, 0 )
    in
    if fuel == 0 then
        capList [ nil ] state

    else
        case sampleFields (fuel - 1) [ element, kind ] state of
            Err reason ->
                Err reason

            Ok ( combinations, after ) ->
                let
                    fallback =
                        { kind = element, form = UnitShape }
                in
                let
                    conses =
                        List.map
                            (\( shapes, size ) ->
                                ( { kind = kind
                                  , form = ConsShape (itemAt 0 shapes fallback) (itemAt 1 shapes fallback)
                                  }
                                , size + 1
                                )
                            )
                            combinations
                in
                capList (nil :: conses) after


valuesNamed : Int -> Type -> GlobalName -> List Type -> Work (List ( Shape, Int ))
valuesNamed fuel kind global given state =
    if Set.member (typeName global) state.hidden then
        case produced fuel kind state of
            Err reason ->
                Err reason

            -- No function makes one that is small enough. Then its constructors are better than nothing.
            Ok ( [], after ) ->
                valuesOfCases fuel kind global given after

            made ->
                made

    else
        valuesOfCases fuel kind global given state


valuesOfCases : Int -> Type -> GlobalName -> List Type -> Work (List ( Shape, Int ))
valuesOfCases fuel kind global given state =
    case Dict.get (typeName global) state.types of
        Just definition ->
            case collectCases fuel kind given definition definition.cases [] state of
                Err reason ->
                    Err reason

                Ok ( combined, after ) ->
                    capList combined after

        Nothing ->
            Err ("input type " ++ typeText kind ++ " is not generated")


collectCases :
    Int
    -> Type
    -> List Type
    -> TypeDefinition
    -> List ( Case, List Type )
    -> List (List ( Shape, Int ))
    -> Sampling
    -> Result String ( List ( Shape, Int ), Sampling )
collectCases fuel kind given definition cases chunks state =
    case cases of
        [] ->
            Ok ( List.concat (List.reverse chunks), state )

        ( constructor, fields ) :: rest ->
            let
                cost =
                    if List.isEmpty fields then
                        0

                    else
                        1
            in
            if cost > fuel then
                collectCases fuel kind given definition rest chunks state

            else
                let
                    fieldKinds =
                        List.map (instantiate definition.parameters given) fields
                in
                case sampleFields (fuel - cost) fieldKinds state of
                    Err reason ->
                        Err reason

                    Ok ( combinations, after ) ->
                        let
                            added =
                                List.map
                                    (\( shapes, size ) ->
                                        ( { kind = kind, form = CaseShape constructor given shapes }
                                        , size + cost
                                        )
                                    )
                                    combinations
                        in
                        collectCases fuel kind given definition rest (added :: chunks) after


sampleFields : Int -> List Type -> Work (List ( List Shape, Int ))
sampleFields fuel kinds state =
    case kinds of
        [] ->
            Ok ( [ ( [], 0 ) ], state )

        first :: rest ->
            case sampleValues fuel first state of
                Err reason ->
                    Err reason

                Ok ( heads, after ) ->
                    case collectHeads fuel rest heads [] after of
                        Err reason ->
                            Err reason

                        Ok ( combined, last ) ->
                            capList combined last


collectHeads :
    Int
    -> List Type
    -> List ( Shape, Int )
    -> List (List ( List Shape, Int ))
    -> Sampling
    -> Result String ( List ( List Shape, Int ), Sampling )
collectHeads fuel rest heads chunks state =
    case heads of
        [] ->
            Ok ( List.concat (List.reverse chunks), state )

        ( head, used ) :: remaining ->
            case sampleFields (fuel - used) rest state of
                Err reason ->
                    Err reason

                Ok ( tails, after ) ->
                    let
                        added =
                            List.map
                                (\( shapes, more ) -> ( head :: shapes, used + more ))
                                tails
                    in
                    collectHeads fuel rest remaining (added :: chunks) after


sampleValues : Int -> Type -> Work (List ( Shape, Int ))
sampleValues fuel kind state =
    let
        key =
            ( typeKey kind, fuel )
    in
    case Dict.get key state.memo of
        Just found ->
            Ok ( found, state )

        Nothing ->
            case valuesAt fuel kind state of
                Err reason ->
                    Err reason

                Ok ( found, after ) ->
                    Ok ( found, { after | memo = Dict.insert key found after.memo } )


produced : Int -> Type -> Work (List ( Shape, Int ))
produced fuel kind state =
    let
        key =
            ( typeKey kind, fuel )
    in
    case Dict.get key state.producerMemo of
        Just found ->
            Ok ( found, state )

        Nothing ->
            case producedAt fuel kind state of
                Err reason ->
                    Err reason

                Ok ( found, after ) ->
                    Ok
                        ( found
                        , { after | producerMemo = Dict.insert key found after.producerMemo }
                        )


homeOf : Dict TypeName TypeDefinition -> Type -> Maybe ModuleId
homeOf types kind =
    case kind of
        Checked.Named global _ ->
            if String.startsWith "elm/core@" global.home.package then
                Nothing

            else
                case Dict.get (typeName global) types of
                    Just definition ->
                        if List.isEmpty definition.cases then
                            Nothing

                        else
                            Just global.home

                    Nothing ->
                        Nothing

        _ ->
            Nothing


sameModule : ModuleId -> ModuleId -> Bool
sameModule first second =
    first.package == second.package && first.name == second.name


definitionType : Definition -> Type
definitionType definition =
    case definition.body of
        Expr kind _ _ ->
            kind


isFunctionType : Type -> Bool
isFunctionType kind =
    case kind of
        Checked.Function _ _ ->
            True

        Checked.Variable _ ->
            False

        Checked.Named _ _ ->
            False

        Checked.Unit ->
            False

        Checked.Tuple _ ->
            False

        Checked.Record _ _ ->
            False

        Checked.Poison _ ->
            False


producedAt : Int -> Type -> Work (List ( Shape, Int ))
producedAt fuel kind state =
    case homeOf state.types kind of
        Nothing ->
            capList [] state

        Just wantedModule ->
            case collectProducers fuel kind wantedModule (Dict.toList state.producers) [] state of
                Err reason ->
                    Err reason

                Ok ( combined, after ) ->
                    capList combined after


collectProducers :
    Int
    -> Type
    -> ModuleId
    -> List ( TypeName, Definition )
    -> List (List ( Shape, Int ))
    -> Sampling
    -> Result String ( List ( Shape, Int ), Sampling )
collectProducers fuel kind wantedModule entries chunks state =
    case entries of
        [] ->
            Ok ( List.concat (List.reverse chunks), state )

        ( _, definition ) :: rest ->
            let
                ( arguments, resultKind ) =
                    Types.split (definitionType definition)
            in
            if
                sameModule definition.name.home wantedModule
                    && sameType resultKind kind
                    && List.isEmpty definition.quantified
                    && not (List.any isFunctionType arguments)
            then
                let
                    recursive =
                        List.length (List.filter (sameType kind) arguments)

                    cost =
                        if List.isEmpty arguments then
                            0

                        else
                            1
                in
                if cost <= fuel && recursive <= 1 then
                    case inputsWork (fuel - cost) kind arguments state of
                        Err reason ->
                            Err reason

                        Ok ( combinations, after ) ->
                            let
                                added =
                                    List.map
                                        (\( shapes, size ) ->
                                            ( { kind = kind, form = CallShape definition.name shapes }
                                            , size + cost
                                            )
                                        )
                                        combinations
                            in
                            collectProducers fuel kind wantedModule rest (added :: chunks) after

                else
                    collectProducers fuel kind wantedModule rest chunks state

            else
                collectProducers fuel kind wantedModule rest chunks state


{-| The arguments of a function that makes values of `kind`, of `fuel` together.
-}
inputsWork : Int -> Type -> List Type -> Work (List ( List Shape, Int ))
inputsWork fuel kind arguments state =
    case arguments of
        [] ->
            Ok ( [ ( [], 0 ) ], state )

        first :: rest ->
            let
                optionsWork =
                    if sameType first kind then
                        produced fuel kind

                    else
                        sampleValues fuel first
            in
            case optionsWork state of
                Err reason ->
                    Err reason

                Ok ( options, after ) ->
                    case collectInputTails fuel kind rest options [] after of
                        Err reason ->
                            Err reason

                        Ok ( combined, last ) ->
                            capList combined last


collectInputTails :
    Int
    -> Type
    -> List Type
    -> List ( Shape, Int )
    -> List (List ( List Shape, Int ))
    -> Sampling
    -> Result String ( List ( List Shape, Int ), Sampling )
collectInputTails fuel kind rest options chunks state =
    case options of
        [] ->
            Ok ( List.concat (List.reverse chunks), state )

        ( item, used ) :: remaining ->
            case inputsWork (fuel - used) kind rest state of
                Err reason ->
                    Err reason

                Ok ( tails, after ) ->
                    let
                        added =
                            List.map
                                (\( shapes, more ) -> ( item :: shapes, used + more ))
                                tails
                    in
                    collectInputTails fuel kind rest remaining (added :: chunks) after


sampleCombinations : Int -> List Type -> Work (List ( List Shape, Int ))
sampleCombinations fuel kinds state =
    case kinds of
        [] ->
            Ok ( [ ( [], 0 ) ], state )

        kind :: rest ->
            case sampleValues fuel kind state of
                Err reason ->
                    Err reason

                Ok ( valueChoices, afterValues ) ->
                    case producedBesides fuel kind afterValues of
                        Err reason ->
                            Err reason

                        Ok ( producerChoices, afterProducer ) ->
                            case
                                collectCombinationHeads fuel
                                    rest
                                    (valueChoices ++ producerChoices)
                                    []
                                    afterProducer
                            of
                                Err reason ->
                                    Err reason

                                Ok ( combined, last ) ->
                                    capList combined last


{-| What functions make of a type besides what its constructors make. Those of a hidden type are in its values already.
-}
producedBesides : Int -> Type -> Work (List ( Shape, Int ))
producedBesides fuel kind state =
    case kind of
        Checked.Named global _ ->
            if Set.member (typeName global) state.hidden then
                Ok ( [], state )

            else
                produced fuel kind state

        _ ->
            produced fuel kind state


collectCombinationHeads :
    Int
    -> List Type
    -> List ( Shape, Int )
    -> List (List ( List Shape, Int ))
    -> Sampling
    -> Result String ( List ( List Shape, Int ), Sampling )
collectCombinationHeads fuel rest heads chunks state =
    case heads of
        [] ->
            Ok ( List.concat (List.reverse chunks), state )

        ( head, used ) :: remaining ->
            case sampleCombinations (fuel - used) rest state of
                Err reason ->
                    Err reason

                Ok ( tails, after ) ->
                    let
                        added =
                            List.map
                                (\( shapes, more ) -> ( head :: shapes, used + more ))
                                tails
                    in
                    collectCombinationHeads fuel rest remaining (added :: chunks) after


sampledFallback :
    Set TypeName
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> List Type
    -> Int
    -> Result String Plan
sampledFallback hidden types producers arguments maximum =
    let
        start =
            { types = types
            , hidden = hidden
            , producers = producers
            , work = 0
            , memo = Dict.empty
            , producerMemo = Dict.empty
            }
    in
    case finiteAll Set.empty arguments start of
        Err reason ->
            Err reason

        Ok ( False, _ ) ->
            Err "recursive input type has no finite value"

        Ok ( True, afterFinite ) ->
            case sampleCombinations maximum arguments afterFinite of
                Err reason ->
                    Err reason

                Ok ( rawVariants, _ ) ->
                    let
                        variants =
                            List.sortBy Tuple.second rawVariants
                    in
                    if List.isEmpty variants then
                        Err
                            ("no finite input within generated size "
                                ++ String.fromInt maximum
                                ++ "; increase the bound"
                            )

                    else
                        Ok (allocatePlan arguments variants)


allocatePlan : List Type -> List ( List Shape, Int ) -> Plan
allocatePlan arguments variants =
    let
        ( allocated, width ) =
            allocateVariants variants 1 []
    in
    { arguments =
        arguments
            |> List.indexedMap
                (\index argKind ->
                    let
                        fallback =
                            { kind = argKind, form = UnitShape }
                    in
                    { kind = argKind
                    , form =
                        PickShape 0
                            (List.map
                                (\( items, _ ) -> shapeAt index items fallback)
                                allocated
                            )
                    }
                )
    , bits = List.repeat width False
    , isBounded = True
    , sizes = List.map Tuple.second allocated
    }


allocateVariants :
    List ( List Shape, Int )
    -> Int
    -> List ( List Shape, Int )
    -> ( List ( List Shape, Int ), Int )
allocateVariants variants width done =
    case variants of
        [] ->
            ( List.reverse done, width )

        ( items, size ) :: rest ->
            let
                ( assigned, next ) =
                    assignMany items 0
            in
            allocateVariants rest (max width (next + 1)) (( assigned, size ) :: done)


assignMany : List Shape -> Int -> ( List Shape, Int )
assignMany shapes next =
    case shapes of
        [] ->
            ( [], next )

        first :: rest ->
            let
                ( one, after ) =
                    assignShape first next

                ( more, last ) =
                    assignMany rest after
            in
            ( one :: more, last )


assignShape : Shape -> Int -> ( Shape, Int )
assignShape shape next =
    case shape.form of
        WholeSlot _ ->
            assignSlot WholeSlot shape next

        BitSlot _ ->
            assignSlot BitSlot shape next

        TextSlot _ ->
            assignSlot TextSlot shape next

        _ ->
            assignCompound shape next


assignSlot : (Int -> Form) -> Shape -> Int -> ( Shape, Int )
assignSlot slotForm shape next =
    let
        slot =
            next + 1
    in
    ( { shape | form = slotForm slot }, slot )


assignCompound : Shape -> Int -> ( Shape, Int )
assignCompound shape next =
    case shape.form of
        TupleShape items ->
            let
                ( made, after ) =
                    assignMany items next
            in
            ( { shape | form = TupleShape made }, after )

        RecordShape fields ->
            let
                ( made, after ) =
                    assignRecord fields next
            in
            ( { shape | form = RecordShape made }, after )

        CaseShape constructor given items ->
            let
                ( made, after ) =
                    assignMany items next
            in
            ( { shape | form = CaseShape constructor given made }, after )

        CallShape globalName items ->
            let
                ( made, after ) =
                    assignMany items next
            in
            ( { shape | form = CallShape globalName made }, after )

        _ ->
            assignNested shape next


assignNested : Shape -> Int -> ( Shape, Int )
assignNested shape next =
    case shape.form of
        FunctionShape keys yes no ->
            let
                ( madeKeys, afterKeys ) =
                    assignMany keys next

                ( madeYes, afterYes ) =
                    assignShape yes afterKeys

                ( madeNo, afterNo ) =
                    assignShape no afterYes
            in
            ( { shape | form = FunctionShape madeKeys madeYes madeNo }, afterNo )

        ConsShape head tail ->
            let
                ( madeHead, afterHead ) =
                    assignShape head next

                ( madeTail, afterTail ) =
                    assignShape tail afterHead
            in
            ( { shape | form = ConsShape madeHead madeTail }, afterTail )

        WholeSlot _ ->
            ( shape, next )

        BitSlot _ ->
            ( shape, next )

        TextSlot _ ->
            ( shape, next )

        TupleShape _ ->
            ( shape, next )

        RecordShape _ ->
            ( shape, next )

        CaseShape _ _ _ ->
            ( shape, next )

        CallShape _ _ ->
            ( shape, next )

        NilShape ->
            ( shape, next )

        UnitShape ->
            ( shape, next )

        SelectShape _ _ _ ->
            ( shape, next )

        PickShape _ _ ->
            ( shape, next )


assignRecord :
    List ( String, Shape )
    -> Int
    -> ( List ( String, Shape ), Int )
assignRecord fields next =
    case fields of
        [] ->
            ( [], next )

        ( fieldName, shape ) :: rest ->
            let
                ( made, after ) =
                    assignShape shape next

                ( more, last ) =
                    assignRecord rest after
            in
            ( ( fieldName, made ) :: more, last )


shapeAt : Int -> List Shape -> Shape -> Shape
shapeAt index items fallback =
    items |> List.drop index |> List.head |> Maybe.withDefault fallback


makeSampledUsing :
    Set TypeName
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> List Type
    -> Int
    -> Result String Plan
makeSampledUsing hidden types producers arguments maximum =
    case make types arguments of
        Ok plan ->
            Ok plan

        Err reason ->
            if String.contains "recursive input" reason then
                sampledFallback hidden types producers arguments maximum

            else
                Err reason


makeSampledWithin :
    Set TypeName
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> List Type
    -> Int
    -> Result String Plan
makeSampledWithin hidden types producers arguments maximum =
    let
        tryBound bound =
            case makeSampledUsing hidden types producers arguments bound of
                Err reason ->
                    if bound > 0 && String.contains "enumeration exceeds" reason then
                        tryBound (bound - 1)

                    else
                        Err reason

                Ok plan ->
                    Ok plan
    in
    tryBound maximum


makeSampled :
    Set TypeName
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> List Type
    -> Int
    -> Result String Plan
makeSampled hidden types producers arguments maximum =
    makeSampledWithin hidden types producers arguments maximum



-- WHAT A PLAN MENTIONS


globals : Plan -> Set ( ( String, List String ), String )
globals plan =
    plan.arguments
        |> List.map globalsInShape
        |> List.foldl Set.union Set.empty


globalsInShape : Shape -> Set ( ( String, List String ), String )
globalsInShape shape =
    case shape.form of
        CallShape globalName items ->
            items
                |> List.map globalsInShape
                |> List.foldl Set.union Set.empty
                |> Set.insert (typeName globalName)

        TupleShape items ->
            unionAll (List.map globalsInShape items)

        CaseShape _ _ items ->
            unionAll (List.map globalsInShape items)

        PickShape _ items ->
            unionAll (List.map globalsInShape items)

        FunctionShape keys yes no ->
            unionAll (List.map globalsInShape (yes :: no :: keys))

        RecordShape fields ->
            fields |> List.map (Tuple.second >> globalsInShape) |> unionAll

        ConsShape head tail ->
            Set.union (globalsInShape head) (globalsInShape tail)

        SelectShape _ head tail ->
            Set.union (globalsInShape head) (globalsInShape tail)

        WholeSlot _ ->
            Set.empty

        BitSlot _ ->
            Set.empty

        TextSlot _ ->
            Set.empty

        UnitShape ->
            Set.empty

        NilShape ->
            Set.empty


unionAll : List (Set comparable) -> Set comparable
unionAll sets =
    List.foldl Set.union Set.empty sets


functionRuleOutputs :
    Dict String (List value)
    -> Plan
    -> List ( Shape, List value )
functionRuleOutputs rules plan =
    List.concatMap (ruleCollect rules) plan.arguments


ruleParts :
    Dict String (List value)
    -> Shape
    -> List ( Shape, List value )
ruleParts rules shape =
    let
        direct =
            case Dict.get (typeKey shape.kind) rules of
                Just found ->
                    [ ( shape, found ) ]

                Nothing ->
                    []

        children =
            case shape.form of
                TupleShape items ->
                    items

                CaseShape _ _ items ->
                    items

                PickShape _ items ->
                    items

                CallShape _ items ->
                    items

                RecordShape fields ->
                    List.map Tuple.second fields

                ConsShape head tail ->
                    [ head, tail ]

                SelectShape _ head tail ->
                    [ head, tail ]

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

                FunctionShape _ _ _ ->
                    []
    in
    direct ++ List.concatMap (ruleParts rules) children


ruleCollect :
    Dict String (List value)
    -> Shape
    -> List ( Shape, List value )
ruleCollect rules shape =
    case shape.form of
        FunctionShape keys yes no ->
            ruleParts rules yes
                ++ ruleParts rules no
                ++ List.concatMap (ruleCollect rules) (yes :: no :: keys)

        TupleShape items ->
            List.concatMap (ruleCollect rules) items

        CaseShape _ _ items ->
            List.concatMap (ruleCollect rules) items

        PickShape _ items ->
            List.concatMap (ruleCollect rules) items

        CallShape _ items ->
            List.concatMap (ruleCollect rules) items

        RecordShape fields ->
            fields |> List.concatMap (Tuple.second >> ruleCollect rules)

        ConsShape head tail ->
            ruleCollect rules head ++ ruleCollect rules tail

        SelectShape _ head tail ->
            ruleCollect rules head ++ ruleCollect rules tail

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


functionResults : Plan -> List Type
functionResults plan =
    List.concatMap resultsInShape plan.arguments


resultsInShape : Shape -> List Type
resultsInShape shape =
    case shape.form of
        FunctionShape keys yes no ->
            yes.kind :: List.concatMap resultsInShape (yes :: no :: keys)

        TupleShape items ->
            List.concatMap resultsInShape items

        CaseShape _ _ items ->
            List.concatMap resultsInShape items

        PickShape _ items ->
            List.concatMap resultsInShape items

        CallShape _ items ->
            List.concatMap resultsInShape items

        RecordShape fields ->
            fields |> List.concatMap (Tuple.second >> resultsInShape)

        ConsShape head tail ->
            resultsInShape head ++ resultsInShape tail

        SelectShape _ head tail ->
            resultsInShape head ++ resultsInShape tail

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


texts : Plan -> Set Int
texts plan =
    List.foldl textSlotsIn Set.empty plan.arguments


textSlotsIn : Shape -> Set Int -> Set Int
textSlotsIn shape found =
    case shape.form of
        TextSlot slot ->
            Set.insert slot found

        TupleShape items ->
            List.foldl textSlotsIn found items

        CaseShape _ _ items ->
            List.foldl textSlotsIn found items

        PickShape _ items ->
            List.foldl textSlotsIn found items

        CallShape _ items ->
            List.foldl textSlotsIn found items

        RecordShape fields ->
            List.foldl (\( _, item ) next -> textSlotsIn item next) found fields

        ConsShape head tail ->
            textSlotsIn tail (textSlotsIn head found)

        SelectShape _ head tail ->
            textSlotsIn tail (textSlotsIn head found)

        FunctionShape keys yes no ->
            List.foldl textSlotsIn found (yes :: no :: keys)

        WholeSlot _ ->
            found

        BitSlot _ ->
            found

        UnitShape ->
            found

        NilShape ->
            found



-- CHOICES FOR TEXT, CHARACTERS AND FRACTIONS


type alias Choice =
    { constant : Constant, shown : String }


words : List String
words =
    [ ""
    , "a"
    , "b"
    , "0"
    , "-1"
    , "12"
    , "9223372036854775807"
    , " "
    , "a b"
    , " Ab "
    , "a,b"
    , "é"
    , "😀\n"
    ]


wordChoices : List Choice
wordChoices =
    words
        |> List.map
            (\text ->
                { constant = Text text
                , shown = "\"" ++ String.replace "\n" "\\n" text ++ "\""
                }
            )


characterChoices : List Choice
characterChoices =
    String.toList "ab0Z 9,-é\n😀"
        |> List.map
            (\letter ->
                { constant = Char (String.fromChar letter)
                , shown =
                    if letter == '\n' then
                        "'\\n'"

                    else
                        "'" ++ String.fromChar letter ++ "'"
                }
            )


fractionChoices : List Choice
fractionChoices =
    [ ( "0", "0", "0" )
    , ( "1", "0", "1" )
    , ( "-1", "0", "(-1)" )
    , ( "5", "-1", "0.5" )
    , ( "1", "-1", "0.1" )
    , ( "-25", "-2", "(-0.25)" )
    , ( "3", "0", "3" )
    , ( "100", "0", "100" )
    , ( "1", "9", "1000000000" )
    , ( "-1", "9", "(-1000000000)" )
    , ( "1", "-3", "0.001" )
    ]
        |> List.map
            (\( significand, exponent, shown ) ->
                { constant = Number (significand ++ "e" ++ exponent)
                , shown = shown
                }
            )


sampleChoices : Type -> List Choice
sampleChoices kind =
    if isPrimitiveOf [ "Basics" ] "Float" kind then
        fractionChoices

    else if isPrimitiveOf [ "Char" ] "Char" kind then
        characterChoices

    else
        wordChoices


samplesOf : Type -> List Constant
samplesOf kind =
    sampleChoices kind |> List.map .constant


sampleShown : Type -> Int -> String
sampleShown kind index =
    let
        choices =
            sampleChoices kind

        count =
            List.length choices

        chosen =
            if index >= 0 && index < count then
                index

            else
                count - 1
    in
    choices
        |> List.drop chosen
        |> List.head
        |> Maybe.map .shown
        |> Maybe.withDefault ""


sampleFor : Int -> Int -> Int -> Int
sampleFor count round slot =
    modBy count (round + (round // count) * slot)


sampleWordAt : Int -> Int -> Int
sampleWordAt round slot =
    sampleFor 13 round slot


sampleKindAt : Type -> Int -> Int -> Int
sampleKindAt kind round slot =
    sampleFor (List.length (sampleChoices kind)) round slot



-- SAMPLING


edgeValues : List String
edgeValues =
    [ "0"
    , "1"
    , "-1"
    , "-9223372036854775808"
    , "9223372036854775807"
    , "2"
    , "-2"
    ]


nextSeed : Int -> Int
nextSeed seed =
    let
        current =
            modBy 2147483647 seed

        advanced =
            modBy 2147483647 (current * 48271 + 12345)

        mixed =
            Bitwise.xor advanced (advanced // 65536)
    in
    modBy 2147483647 (mixed * 16807)


drawChunks : Int -> Int -> List Int -> ( List Int, Int )
drawChunks count seed done =
    if count == 0 then
        ( List.reverse done, seed )

    else
        let
            next =
                nextSeed seed
        in
        drawChunks (count - 1) next (modBy 65536 next :: done)


randomWhole : Int -> ( String, Int )
randomWhole seed =
    let
        ( chunks, next ) =
            drawChunks 4 seed []
    in
    case chunks of
        [ highChunk, secondChunk, thirdChunk, lowChunk ] ->
            let
                signedHigh =
                    if highChunk >= 32768 then
                        highChunk - 65536

                    else
                        highChunk

                value =
                    signedHigh
                        * 281474976710656
                        + secondChunk
                        * 4294967296
                        + thirdChunk
                        * 65536
                        + lowChunk
            in
            ( String.fromInt value, next )

        _ ->
            ( "0", next )


sample : Plan -> Int -> Int -> ( List String, Int )
sample plan round seed =
    if List.isEmpty plan.sizes then
        sampleUnsized plan round seed

    else
        sampleSized plan round seed


sampleUnsized : Plan -> Int -> Int -> ( List String, Int )
sampleUnsized plan round seed =
    let
        textSlots =
            texts plan

        step ( index, bit ) ( done, currentSeed ) =
            let
                ( made, next ) =
                    sampleBit round index bit textSlots currentSeed
            in
            ( made :: done, next )
    in
    case List.foldl step ( [], seed ) (List.indexedMap Tuple.pair plan.bits) of
        ( reversed, lastSeed ) ->
            ( List.reverse reversed, lastSeed )


sampleBit : Int -> Int -> Bool -> Set Int -> Int -> ( String, Int )
sampleBit round index bit textSlots seed =
    if Set.member index textSlots then
        ( String.fromInt (sampleWordAt round index), seed )

    else if bit then
        ( String.fromInt (modBy 2 (round + index)), seed )

    else if round < 3 then
        ( edgeAt round, seed )

    else if round < 7 then
        ( edgeAt (round + index), seed )

    else if round == 7 then
        ( String.fromInt (modBy 2 index), seed )

    else if round == 8 then
        ( String.fromInt (1 - modBy 2 index), seed )

    else
        randomWhole seed


edgeAt : Int -> String
edgeAt index =
    edgeValues
        |> List.drop (modBy 7 index)
        |> List.head
        |> Maybe.withDefault "0"


sampleSized : Plan -> Int -> Int -> ( List String, Int )
sampleSized plan round seed =
    let
        sizeCount =
            List.length plan.sizes

        variant =
            modBy sizeCount round

        mode =
            round // sizeCount

        initial =
            Array.fromList (List.repeat (List.length plan.bits) "0")

        filled =
            List.foldl (fillShape mode variant) initial plan.arguments
    in
    ( Array.toList filled, seed )


setAt : Int -> String -> Array String -> Array String
setAt index text values =
    if index >= 0 && index < Array.length values then
        Array.set index text values

    else
        values


fillShape : Int -> Int -> Shape -> Array String -> Array String
fillShape mode variant shape result =
    case shape.form of
        WholeSlot index ->
            setAt index (wholeMode mode index) result

        BitSlot index ->
            setAt index (String.fromInt (modBy 2 mode)) result

        TextSlot index ->
            setAt index (String.fromInt (sampleKindAt shape.kind mode index)) result

        PickShape index items ->
            let
                placed =
                    setAt index (String.fromInt variant) result
            in
            case listAt variant items Nothing of
                Just chosen ->
                    fillShape mode variant chosen placed

                Nothing ->
                    placed

        TupleShape items ->
            List.foldl (fillShape mode variant) result items

        CaseShape _ _ items ->
            List.foldl (fillShape mode variant) result items

        CallShape _ items ->
            List.foldl (fillShape mode variant) result items

        FunctionShape keys yes no ->
            List.foldl (fillShape mode variant) result (yes :: no :: keys)

        RecordShape fields ->
            List.foldl
                (\( _, item ) next -> fillShape mode variant item next)
                result
                fields

        ConsShape head tail ->
            fillShape mode variant tail (fillShape mode variant head result)

        NilShape ->
            result

        UnitShape ->
            result

        SelectShape _ _ _ ->
            result


wholeMode : Int -> Int -> String
wholeMode mode index =
    if mode == 0 then
        "0"

    else if mode == 1 then
        "1"

    else if mode == 2 then
        "-1"

    else if mode == 3 then
        String.fromInt (modBy 3 index - 1)

    else if mode == 4 then
        String.fromInt (1 - modBy 3 index)

    else if mode == 5 then
        "2"

    else if mode == 6 then
        "-2"

    else if mode == 7 then
        "9223372036854775807"

    else if mode == 8 then
        "-9223372036854775808"

    else if mode == 9 then
        edgeAt index

    else
        let
            shift =
                modBy 6 (index - 1)

            bit =
                Bitwise.and 1 (Bitwise.shiftRightZfBy shift (mode - 10))
        in
        String.fromInt bit


listAt : Int -> List item -> Maybe item -> Maybe item
listAt index items fallback =
    case items |> List.drop index |> List.head of
        Just found ->
            Just found

        Nothing ->
            fallback



-- PRINTING A SAMPLE


show : Plan -> List String -> String
show plan values =
    let
        stored =
            Array.fromList values
    in
    plan.arguments
        |> List.map (shownValue stored)
        |> String.join " "


valueAt : Array String -> Int -> String
valueAt values index =
    if index >= 0 && index < Array.length values then
        Array.get index values |> Maybe.withDefault "0"

    else
        "0"


slotNumber : Array String -> Int -> Int
slotNumber values index =
    valueAt values index |> String.toInt |> Maybe.withDefault 0


shownValue : Array String -> Shape -> String
shownValue values shape =
    case shape.form of
        WholeSlot index ->
            shownWhole values index

        TextSlot index ->
            sampleShown shape.kind (slotNumber values index)

        BitSlot index ->
            if slotNumber values index == 1 then
                "True"

            else
                "False"

        UnitShape ->
            "()"

        FunctionShape keys yes no ->
            shownFunction values keys yes no

        TupleShape items ->
            "(" ++ String.join ", " (List.map (shownValue values) items) ++ ")"

        RecordShape fields ->
            shownRecord values fields

        CallShape globalName items ->
            shownCall values globalName items

        CaseShape constructor _ items ->
            shownCase values constructor items

        NilShape ->
            "[" ++ String.join ", " (shownElements values shape) ++ "]"

        ConsShape _ _ ->
            "[" ++ String.join ", " (shownElements values shape) ++ "]"

        SelectShape index yes no ->
            if slotNumber values index == 1 then
                shownValue values no

            else
                shownValue values yes

        PickShape index items ->
            shownPick values index items


shownWhole : Array String -> Int -> String
shownWhole values index =
    let
        text =
            valueAt values index
    in
    case String.toInt text of
        Just number ->
            if number < 0 then
                "(" ++ text ++ ")"

            else
                text

        Nothing ->
            text


shownFunction : Array String -> List Shape -> Shape -> Shape -> String
shownFunction values keys yes no =
    let
        arguments =
            List.indexedMap (\index _ -> "arg" ++ String.fromInt (index + 1)) keys

        tuple items =
            case items of
                [ one ] ->
                    one

                _ ->
                    "(" ++ String.join ", " items ++ ")"
    in
    "(\\"
        ++ String.join " " arguments
        ++ " -> if "
        ++ tuple arguments
        ++ " == "
        ++ tuple (List.map (shownValue values) keys)
        ++ " then "
        ++ shownValue values yes
        ++ " else "
        ++ shownValue values no
        ++ ")"


shownRecord : Array String -> List ( String, Shape ) -> String
shownRecord values fields =
    "{ "
        ++ String.join ", "
            (List.map
                (\( fieldName, item ) ->
                    fieldName ++ " = " ++ shownValue values item
                )
                fields
            )
        ++ " }"


shownCall : Array String -> GlobalName -> List Shape -> String
shownCall values globalName items =
    let
        nameText =
            String.join "." (globalName.home.name ++ [ globalName.name ])
    in
    if List.isEmpty items then
        nameText

    else
        "("
            ++ String.join " "
                (nameText :: List.map (shownValue values) items)
            ++ ")"


shownCase : Array String -> Case -> List Shape -> String
shownCase values constructor items =
    case items of
        [] ->
            constructor.name

        _ ->
            "("
                ++ String.join " "
                    (constructor.name :: List.map (shownValue values) items)
                ++ ")"


shownPick : Array String -> Int -> List Shape -> String
shownPick values index items =
    let
        count =
            List.length items

        chosen =
            slotNumber values index

        position =
            if chosen >= 0 && chosen < count - 1 then
                chosen

            else
                count - 1
    in
    case listAt position items Nothing of
        Just item ->
            shownValue values item

        Nothing ->
            ""


shownElements : Array String -> Shape -> List String
shownElements values shape =
    case shape.form of
        NilShape ->
            []

        ConsShape head tail ->
            shownValue values head :: shownElements values tail

        SelectShape index yes no ->
            shownElements values
                (if slotNumber values index == 1 then
                    no

                 else
                    yes
                )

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

        PickShape _ _ ->
            []

        CallShape _ _ ->
            []

        FunctionShape _ _ _ ->
            []
