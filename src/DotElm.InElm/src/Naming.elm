module Naming exposing
    ( Known
    , Names
    , caseText
    , className
    , classTypes
    , generic
    , homeName
    , inClass
    , inMethod
    , labelText
    , noted
    , recordName
    , typeText
    )

{-| What types and classes are called in the text of a .NET program.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core
import Dict exposing (Dict)
import Fingerprint exposing (fingerprint)
import Flat
import Flattening exposing (Layout)


{-| `classes` has the .NET class of each type that a library has one for, and `types` those of the program. `variables`
and `rows` have the place of each type variable and open record among the types that the class or method is generic in,
and `own` is what stands before that place. `known` has the number of each type that the text of the program gives in
full only once.
-}
type alias Names =
    { classes : Dict TypeName String
    , types : Dict TypeName Layout
    , variables : Dict Int Int
    , rows : List ( Type, Int )
    , own : String
    , known : Known
    }


{-| The number of a type comes from its text, so those of several methods can be put together.
-}
type alias Known =
    Dict String String


inMethod : Dict TypeName String -> Dict TypeName Layout -> Known -> List Type -> Names
inMethod =
    within "!!"


inClass : Dict TypeName String -> Dict TypeName Layout -> Known -> List Type -> Names
inClass =
    within "!"


within : String -> Dict TypeName String -> Dict TypeName Layout -> Known -> List Type -> Names
within own classes types known keys =
    { classes = classes
    , types = types
    , variables = keys |> List.indexedMap variableAt |> List.filterMap identity |> Dict.fromList
    , rows = keys |> List.indexedMap (\index key -> ( key, index ))
    , own = own
    , known = known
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


{-| A type is a word, or a class and the types that it is given.
-}
type Shape
    = Word String
    | Given String (List Type)


typeText : Names -> Type -> String
typeText names kind =
    case shape names kind of
        Word word ->
            word

        Given class [] ->
            class

        Given class items ->
            let
                text =
                    class ++ generic (List.map (typeText names) items)
            in
            Dict.get text names.known |> Maybe.withDefault text


{-| Gives a number to each part of this type that is longer than a number and the same everywhere. The text of a part
has the numbers of the parts in it, so it stays short however large the type is.
-}
noted : Names -> Type -> Known -> Known
noted names kind known =
    note names kind known |> Tuple.second


note : Names -> Type -> Known -> ( String, Known )
note names kind known =
    case shape names kind of
        Word word ->
            ( word, known )

        Given class [] ->
            ( class, known )

        Given class items ->
            let
                step item ( texts, found ) =
                    note names item found |> Tuple.mapFirst (\part -> part :: texts)

                ( parts, next ) =
                    List.foldl step ( [], known ) items

                text =
                    class ++ generic (List.reverse parts)
            in
            case Dict.get text next of
                Just number ->
                    ( number, next )

                Nothing ->
                    -- A type variable is known only inside its method or class.
                    if String.length text < 24 || String.contains "?" text || String.contains "!" text then
                        ( text, next )

                    else
                        let
                            made =
                                "%" ++ fingerprint text
                        in
                        ( made, Dict.insert text made next )


shape : Names -> Type -> Shape
shape names kind =
    case kind of
        Checked.Variable id ->
            Dict.get id names.variables |> Maybe.map (placed names) |> Maybe.withDefault "?" |> Word

        Checked.Record _ (Just _) ->
            names.rows
                |> List.filter (\( key, _ ) -> key == kind)
                |> List.head
                |> Maybe.map (Tuple.second >> placed names)
                |> Maybe.withDefault "?"
                |> Word

        Checked.Record fields Nothing ->
            Given (recordName (Dict.keys fields)) (Dict.values fields)

        Checked.Unit ->
            Word "DotElm.Unit"

        Function argument result ->
            Given "DotElm.Fn" [ argument, result ]

        Checked.Tuple items ->
            Given "DotElm.ElmTuple" items

        Named name items ->
            case ( coreName name, items ) of
                ( "Int", [] ) ->
                    Word "int64"

                ( "Float", [] ) ->
                    Word "float64"

                ( "Bool", [] ) ->
                    Word "bool"

                ( "Char", [] ) ->
                    Word "System.Text.Rune"

                ( "String", [] ) ->
                    Word "string"

                ( "List", [ _ ] ) ->
                    Given "DotElm.ElmList" items

                _ ->
                    Given (className names name) (classTypes names name items)

        Poison _ ->
            Word "?"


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


classTypes : Names -> GlobalName -> List Type -> List Type
classTypes names name items =
    case ( Dict.member (typeName name) names.classes, Dict.get (typeName name) names.types ) of
        ( False, Just layout ) ->
            let
                given =
                    List.map2 (\{ id } item -> ( id, item )) layout.info.parameters items |> Dict.fromList
            in
            layout.keys |> List.map (Flat.substitute given)

        _ ->
            items


caseText : Names -> Core.Case -> Type -> String
caseText names constructor kind =
    let
        types =
            case kind of
                Named name items ->
                    classTypes names name items |> List.map (typeText names)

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
