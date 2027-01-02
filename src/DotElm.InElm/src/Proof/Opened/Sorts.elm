module Proof.Opened.Sorts exposing (cases, declarations, hasEquality, instantiate, isList, maker, ofKind, selector)

import Checked exposing (GlobalName, Type(..), TypeName, VariableInfo, typeName)
import Dict exposing (Dict)
import Proof.Model
import Proof.Opened.Types exposing (Library, SortsState)
import Set exposing (Set)
import Types


primitiveOf : GlobalName -> Maybe String
primitiveOf name =
    if not (String.startsWith "elm/core@" name.home.package) then
        Nothing

    else if List.member ( name.home.name, name.name ) primitiveNames then
        Just name.name

    else
        Nothing


primitiveNames : List ( List String, String )
primitiveNames =
    [ ( [ "Basics" ], "Int" )
    , ( [ "Basics" ], "Float" )
    , ( [ "Basics" ], "Bool" )
    , ( [ "Char" ], "Char" )
    , ( [ "String" ], "String" )
    , ( [ "List" ], "List" )
    ]


isList : GlobalName -> Bool
isList name =
    primitiveOf name == Just "List"


isPrimitive : GlobalName -> Bool
isPrimitive name =
    primitiveOf name /= Nothing


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate variables arguments kind =
    if List.isEmpty variables then
        kind

    else
        let
            found =
                List.map2 (\variable argument -> ( variable.id, argument )) variables arguments
                    |> Dict.fromList

            replace id =
                Dict.get id found |> Maybe.withDefault (Variable id)
        in
        Types.substitute replace kind


cases : Library -> Type -> Maybe (List (List Type))
cases library kind =
    case kind of
        Unit ->
            Just [ [] ]

        Tuple items ->
            Just [ items ]

        Record fields Nothing ->
            Just [ Dict.values fields ]

        Named name [ item ] ->
            if isList name then
                Just [ [], [ item, kind ] ]

            else
                namedCases library name [ item ]

        Named name arguments ->
            namedCases library name arguments

        Record _ (Just _) ->
            Nothing

        Function _ _ ->
            Nothing

        Variable _ ->
            Nothing

        Poison _ ->
            Nothing


namedCases : Library -> GlobalName -> List Type -> Maybe (List (List Type))
namedCases library name arguments =
    if isPrimitive name || Set.member (typeName name) library.opaque then
        Nothing

    else
        case Dict.get (typeName name) library.types of
            Just definition ->
                if List.isEmpty definition.cases then
                    Nothing

                else
                    Just
                        (definition.cases
                            |> List.map
                                (\( _, parts ) ->
                                    parts
                                        |> List.map (instantiate definition.parameters arguments)
                                )
                        )

            Nothing ->
                Nothing


ofKind : Library -> Type -> SortsState -> ( String, SortsState )
ofKind library kind sorts =
    case Dict.get (Proof.Model.typeKey kind) sorts.names of
        Just name ->
            ( name, sorts )

        Nothing ->
            let
                primitive =
                    case kind of
                        Named name [] ->
                            primitiveOf name

                        _ ->
                            Nothing
            in
            case ( primitive, cases library kind ) of
                ( Just name, _ ) ->
                    if name == "Int" || name == "Char" then
                        ( "Int", sorts )

                    else if name == "Bool" then
                        ( "Bool", sorts )

                    else
                        unknownKind library kind sorts

                ( _, Just allCases ) ->
                    datatypeKind library kind allCases sorts

                ( _, Nothing ) ->
                    unknownKind library kind sorts


datatypeKind : Library -> Type -> List (List Type) -> SortsState -> ( String, SortsState )
datatypeKind library kind allCases sorts =
    let
        name =
            "D" ++ String.fromInt (Dict.size sorts.names)

        key =
            Proof.Model.typeKey kind

        withName =
            { sorts | names = Dict.insert key name sorts.names }
    in
    case layoutsFor library name allCases withName of
        ( layout, afterLayout ) ->
            let
                afterStore =
                    { afterLayout
                        | layouts = Dict.insert name layout afterLayout.layouts
                        , order =
                            afterLayout.order
                                ++ [ name ]
                    }
            in
            ( name, afterStore )


layoutsFor :
    Library
    -> String
    -> List (List Type)
    -> SortsState
    -> ( List ( String, List ( String, String ) ), SortsState )
layoutsFor library name allCases sorts =
    let
        step index parts ( found, state ) =
            let
                makerName =
                    name ++ "c" ++ String.fromInt index

                ( fields, next ) =
                    fieldsFor library name index parts state
            in
            ( found ++ [ ( makerName, fields ) ], next )
    in
    allCases
        |> List.indexedMap Tuple.pair
        |> List.foldl (\( index, parts ) result -> step index parts result) ( [], sorts )


fieldsFor :
    Library
    -> String
    -> Int
    -> List Type
    -> SortsState
    -> ( List ( String, String ), SortsState )
fieldsFor library name index parts sorts =
    let
        step at kind ( found, state ) =
            let
                ( sort, next ) =
                    ofKind library kind state

                field =
                    name ++ "s" ++ String.fromInt index ++ "_" ++ String.fromInt at
            in
            ( found ++ [ ( field, sort ) ], next )
    in
    parts
        |> List.indexedMap Tuple.pair
        |> List.foldl (\( at, kind ) result -> step at kind result) ( [], sorts )


unknownKind : Library -> Type -> SortsState -> ( String, SortsState )
unknownKind library kind sorts =
    let
        name =
            "U" ++ String.fromInt (Dict.size sorts.names)

        key =
            Proof.Model.typeKey kind

        next =
            { sorts
                | names = Dict.insert key name sorts.names
                , unknown = sorts.unknown ++ [ name ]
            }
    in
    ( name, next )


maker : Library -> Type -> Int -> SortsState -> ( String, SortsState )
maker library kind index sorts =
    let
        ( name, next ) =
            ofKind library kind sorts
    in
    ( name ++ "c" ++ String.fromInt index, next )


selector : Library -> Type -> Int -> Int -> SortsState -> ( String, SortsState )
selector library kind index at sorts =
    let
        ( name, next ) =
            ofKind library kind sorts
    in
    ( name ++ "s" ++ String.fromInt index ++ "_" ++ String.fromInt at, next )


declarations : SortsState -> List String
declarations sorts =
    let
        unknown =
            sorts.unknown |> List.map (\name -> "(declare-sort " ++ name ++ " 0)")

        datatypes =
            if List.isEmpty sorts.order then
                []

            else
                let
                    heads =
                        sorts.order |> List.map (\name -> "(" ++ name ++ " 0)") |> String.join " "

                    bodyFor name =
                        case Dict.get name sorts.layouts of
                            Just layout ->
                                layout
                                    |> List.map
                                        (\( makerName, fields ) ->
                                            let
                                                written =
                                                    fields
                                                        |> List.map (\( field, sort ) -> " (" ++ field ++ " " ++ sort ++ ")")
                                                        |> String.join ""
                                            in
                                            "(" ++ makerName ++ written ++ ")"
                                        )
                                    |> String.join " "
                                    |> (\casesText -> "(" ++ casesText ++ ")")

                            Nothing ->
                                "()"

                    bodies =
                        sorts.order |> List.map bodyFor |> String.join " "
                in
                [ "(declare-datatypes (" ++ heads ++ ") (" ++ bodies ++ "))" ]
    in
    unknown ++ datatypes


hasEquality : Library -> Type -> Bool
hasEquality library kind =
    holdsEquality library kind Set.empty |> Tuple.first


holdsEquality : Library -> Type -> Set String -> ( Bool, Set String )
holdsEquality library kind seen =
    let
        key =
            Proof.Model.typeKey kind
    in
    if Set.member key seen then
        ( True, seen )

    else
        let
            nextSeen =
                Set.insert key seen
        in
        case kind of
            Named name arguments ->
                if primitiveOf name == Just "Float" || Set.member (typeName name) library.listed then
                    ( False, nextSeen )

                else if isPrimitive name && List.isEmpty arguments then
                    ( True, nextSeen )

                else
                    holdsInCases library kind nextSeen

            _ ->
                holdsInCases library kind nextSeen


holdsInCases : Library -> Type -> Set String -> ( Bool, Set String )
holdsInCases library kind seen =
    case cases library kind of
        Just allCases ->
            let
                step parts ( holds, state ) =
                    if not holds then
                        ( False, state )

                    else
                        List.foldl
                            (\part result -> holdsPart part result)
                            ( True, state )
                            parts

                holdsPart part ( holds, state ) =
                    if not holds then
                        ( False, state )

                    else
                        holdsEquality library part state
            in
            List.foldl step ( True, seen ) allCases

        Nothing ->
            ( False, seen )
