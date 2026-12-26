module Naming exposing
    ( Names
    , caseText
    , className
    , classTypes
    , generic
    , homeName
    , inClass
    , inMethod
    , labelText
    , recordName
    , typeText
    )

{-| What types and classes are called in the text of a .NET program.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core
import Dict exposing (Dict)
import Flat
import Flattening exposing (Layout)


{-| `classes` has the .NET class of each type that a library has one for, and `types` those of the program. `variables`
and `rows` have the place of each type variable and open record among the types that the class or method is generic in,
and `own` is what stands before that place.
-}
type alias Names =
    { classes : Dict TypeName String
    , types : Dict TypeName Layout
    , variables : Dict Int Int
    , rows : List ( Type, Int )
    , own : String
    }


inMethod : Dict TypeName String -> Dict TypeName Layout -> List Type -> Names
inMethod =
    within "!!"


inClass : Dict TypeName String -> Dict TypeName Layout -> List Type -> Names
inClass =
    within "!"


within : String -> Dict TypeName String -> Dict TypeName Layout -> List Type -> Names
within own classes types keys =
    { classes = classes
    , types = types
    , variables = keys |> List.indexedMap variableAt |> List.filterMap identity |> Dict.fromList
    , rows = keys |> List.indexedMap (\index key -> ( key, index ))
    , own = own
    }


variableAt : Int -> Type -> Maybe ( Int, Int )
variableAt index key =
    case key of
        Checked.Variable id ->
            Just ( id, index )

        _ ->
            Nothing


generic : List String -> String
generic items =
    if List.isEmpty items then
        ""

    else
        "<" ++ String.join "," items ++ ">"


coreName : GlobalName -> String
coreName name =
    if String.startsWith "elm/core@" name.home.package then
        name.name

    else
        ""


typeText : Names -> Type -> String
typeText names kind =
    case kind of
        Checked.Variable id ->
            Dict.get id names.variables |> Maybe.map (placed names) |> Maybe.withDefault "?"

        Checked.Record _ (Just _) ->
            names.rows
                |> List.filter (\( key, _ ) -> key == kind)
                |> List.head
                |> Maybe.map (Tuple.second >> placed names)
                |> Maybe.withDefault "?"

        Checked.Record fields Nothing ->
            recordName (Dict.keys fields) ++ generic (Dict.values fields |> List.map (typeText names))

        Checked.Unit ->
            "DotElm.Unit"

        Function argument result ->
            "DotElm.Fn<" ++ typeText names argument ++ "," ++ typeText names result ++ ">"

        Checked.Tuple items ->
            "DotElm.ElmTuple" ++ generic (List.map (typeText names) items)

        Named name items ->
            case ( coreName name, items ) of
                ( "Int", [] ) ->
                    "int64"

                ( "Float", [] ) ->
                    "float64"

                ( "Bool", [] ) ->
                    "bool"

                ( "Char", [] ) ->
                    "System.Text.Rune"

                ( "String", [] ) ->
                    "string"

                ( "List", [ item ] ) ->
                    "DotElm.ElmList<" ++ typeText names item ++ ">"

                _ ->
                    className names name ++ generic (classTypes names name items)

        Poison _ ->
            "?"


recordName : List String -> String
recordName names =
    "Record" ++ (names |> List.map (\name -> "_" ++ name) |> String.concat)


className : Names -> GlobalName -> String
className names name =
    Dict.get (typeName name) names.classes
        |> Maybe.withDefault (homeName name.home ++ "/" ++ name.name)


{-| The class that has a module's functions, values and types.
-}
homeName : ModuleId -> String
homeName home =
    let
        name =
            String.join "." home.name
    in
    if home.package == "app" then
        name

    else
        (String.split "@" home.package
            |> List.head
            |> Maybe.withDefault ""
            |> String.replace "/" "_"
            |> String.replace "-" "_"
        )
            ++ "."
            ++ name


classTypes : Names -> GlobalName -> List Type -> List String
classTypes names name items =
    case ( Dict.member (typeName name) names.classes, Dict.get (typeName name) names.types ) of
        ( False, Just layout ) ->
            let
                given =
                    List.map2 (\{ id } item -> ( id, item )) layout.info.parameters items |> Dict.fromList
            in
            layout.keys |> List.map (Flat.substitute given >> typeText names)

        _ ->
            items |> List.map (typeText names)


caseText : Names -> Core.Case -> Type -> String
caseText names constructor kind =
    let
        types =
            case kind of
                Named name items ->
                    classTypes names name items

                _ ->
                    [ "?" ]
    in
    className names constructor.owner ++ "/" ++ constructor.name ++ generic types


labelText : Names -> Type -> String -> String
labelText names kind name =
    case kind of
        Checked.Record fields _ ->
            "Has_"
                ++ name
                ++ generic
                    [ Dict.get name fields |> Maybe.map (typeText names) |> Maybe.withDefault "?", typeText names kind ]

        _ ->
            "?"


placed : Names -> Int -> String
placed names index =
    names.own ++ String.fromInt index
