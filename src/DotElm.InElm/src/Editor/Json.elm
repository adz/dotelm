module Editor.Json exposing (..)

{-| Writes the answers as JSON.
-}

import Catalog exposing (Catalog)
import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Editor.Core exposing (..)
import Infer exposing (Typed)
import Letters
import Lexing
import Parsing
import Project exposing (Analysis, Page, Settings, Written)
import Reports exposing (Diagnostic, Related)
import Resolve exposing (ResolvedModule)
import Resolved
import Set exposing (Set)
import Syntax
    exposing
        ( Associativity
        , BindingHead(..)
        , Condition(..)
        , Declaration(..)
        , Exposed(..)
        , Exposing(..)
        , Import(..)
        , Located(..)
        , Name
        , Range(..)
        )
import TypeText
import Types



-- JSON


hexDigit : Int -> String
hexDigit value =
    if value < 10 then
        String.fromInt value

    else
        String.fromChar (Char.fromCode (87 + value))


hex4 : Int -> String
hex4 code =
    hexDigit ((code // 4096) |> modBy 16)
        ++ hexDigit ((code // 256) |> modBy 16)
        ++ hexDigit ((code // 16) |> modBy 16)
        ++ hexDigit (modBy 16 code)


escapeChar : Char -> String
escapeChar letter =
    case letter of
        '"' ->
            "\\\""

        '\\' ->
            "\\\\"

        '\n' ->
            "\\n"

        '\u{000D}' ->
            "\\r"

        '\t' ->
            "\\t"

        _ ->
            let
                code =
                    Char.toCode letter
            in
            if code < 0x20 then
                "\\u" ++ hex4 code

            else
                String.fromChar letter


encodeString : String -> String
encodeString text =
    "\"" ++ String.foldr (\letter rest -> escapeChar letter ++ rest) "" text ++ "\""


encodeArray : List String -> String
encodeArray items =
    "[" ++ String.join "," items ++ "]"


encodeFields : List ( String, String ) -> String
encodeFields fields =
    fields
        |> List.map (\( name, value ) -> encodeString name ++ ":" ++ value)
        |> String.join ","
        |> (\inside -> "{" ++ inside ++ "}")


maybeString : Maybe String -> String
maybeString found =
    case found of
        Just text ->
            encodeString text

        Nothing ->
            "null"


rangeJson : Range -> String
rangeJson range =
    let
        parts =
            rangeParts range
    in
    [ parts.offset, parts.line, parts.column, parts.endOffset, parts.endLine, parts.endColumn ]
        |> List.map String.fromInt
        |> encodeArray


moduleIdJson : ModuleId -> String
moduleIdJson home =
    encodeFields
        [ ( "package", encodeString home.package )
        , ( "name", encodeArray (List.map encodeString home.name) )
        ]


sourceFileJson : Page -> String
sourceFileJson page =
    encodeFields
        [ ( "id", moduleIdJson page.home )
        , ( "path", encodeString page.path )
        , ( "text", encodeString page.text )
        ]


placeJson : Place -> String
placeJson place =
    encodeFields
        [ ( "source", sourceFileJson place.page )
        , ( "range", rangeJson place.range )
        ]


kindJson : Kind -> String
kindJson kind =
    encodeString
        (case kind of
            ValueKind ->
                "value"

            FunctionKind ->
                "function"

            TypeKind ->
                "type"

            ConstructorKind ->
                "constructor"

            FieldKind ->
                "field"

            ModuleKind ->
                "module"
        )


itemJson : Item -> String
itemJson item =
    encodeFields
        [ ( "name", encodeString item.name )
        , ( "kind", kindJson item.kind )
        , ( "detail", encodeString item.detail )
        ]


outlineJson : Outline -> String
outlineJson outlineItem =
    case outlineItem of
        Outline item ->
            encodeFields
                [ ( "name", encodeString item.name )
                , ( "kind", kindJson item.kind )
                , ( "whole", rangeJson item.whole )
                , ( "range", rangeJson item.range )
                , ( "inside", encodeArray (List.map outlineJson item.inside) )
                ]


declaredJson : Declared -> String
declaredJson found =
    encodeFields
        [ ( "item", outlineJson found.item )
        , ( "type", encodeString found.typeText )
        , ( "doc", maybeString found.doc )
        ]


invariantTarget : String -> Maybe String
invariantTarget name =
    case String.indexes ".invariant" name of
        first :: _ ->
            Just (String.left first name)

        [] ->
            Nothing


lookItemJson : Maybe String -> Declared -> String
lookItemJson moduleName found =
    let
        (Outline item) =
            found.item

        fields =
            [ ( "name", encodeString item.name )
            , ( "kind", kindJson item.kind )
            , ( "line", String.fromInt (rangeParts item.range).line )
            ]
                ++ (if found.typeText == "" then
                        []

                    else
                        [ ( "type", encodeString found.typeText ) ]
                   )
                ++ (case found.doc of
                        Just doc ->
                            [ ( "doc", encodeString doc ) ]

                        Nothing ->
                            []
                   )
                ++ (case invariantTarget item.name of
                        Just target ->
                            [ ( "rule", encodeString target ) ]

                        Nothing ->
                            []
                   )
                ++ (case moduleName of
                        Just name ->
                            [ ( "module", encodeString name ) ]

                        Nothing ->
                            []
                   )
    in
    encodeFields fields


resultJson : (a -> String) -> Result String a -> String
resultJson encodeOk result =
    case result of
        Ok value ->
            encodeFields [ ( "ok", encodeOk value ) ]

        Err message ->
            encodeFields [ ( "error", encodeString message ) ]


resultPlacesJson : Result String (List Place) -> String
resultPlacesJson result =
    case result of
        Ok places ->
            encodeFields [ ( "ok", encodeArray (List.map placeJson places) ) ]

        Err message ->
            encodeFields [ ( "error", encodeString message ) ]
