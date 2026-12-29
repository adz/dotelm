module Editor.Rename exposing (..)

{-| Renaming a name across the application.
-}

import Catalog exposing (Catalog)
import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Editor.Core exposing (..)
import Editor.Explore exposing (..)
import Editor.Text exposing (..)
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


renamable : State -> Page -> Int -> Result String Range
renamable state page offset =
    case at state page offset of
        Nothing ->
            Err "There is no name here that can be changed."

        Just ( _, mention, symbol ) ->
            case symbol of
                HomeSymbol _ ->
                    Err "A module is named by its file. Move the file to rename it."

                GlobalSymbol (OperatorKey _) ->
                    Err "Operators cannot be renamed."

                GlobalSymbol key ->
                    let
                        name =
                            nameOfKey key
                    in
                    if name.home.package /= application then
                        Err (name.name ++ " belongs to " ++ name.home.package ++ ".")

                    else
                        Ok mention.range

                _ ->
                    Ok mention.range


validNewName : String -> Bool
validNewName name =
    case String.uncons name of
        Just ( first, rest ) ->
            Letters.isLetter (Char.toCode first)
                && String.all
                    (\letter ->
                        let
                            code =
                                Char.toCode letter
                        in
                        Letters.isLetter code || Letters.isDigit code || letter == '_'
                    )
                    rest

        Nothing ->
            False


escapeOneLine : String -> String
escapeOneLine text =
    text
        |> String.replace "\\" "\\\\"
        |> String.replace "\n" "\\n"
        |> String.replace "\u{000D}" "\\r"
        |> String.replace "\t" "\\t"


firstDiagnosticLine : Diagnostic -> String
firstDiagnosticLine error =
    let
        parts =
            rangeParts error.range
    in
    escapeOneLine error.path
        ++ ":"
        ++ String.fromInt parts.line
        ++ ":"
        ++ String.fromInt parts.column
        ++ ": "
        ++ error.code
        ++ ": expected "
        ++ escapeOneLine error.expected
        ++ "; found "
        ++ escapeOneLine error.found
        ++ ". "
        ++ escapeOneLine error.hint


replaceSorted : String -> String -> String -> List Range -> String
replaceSorted old new text ranges =
    let
        step range found =
            let
                start =
                    rangeStart range
            in
            String.slice 0 start found
                ++ new
                ++ String.dropLeft (start + String.length old) found
    in
    ranges
        |> List.sortBy rangeStart
        |> List.reverse
        |> List.foldl step text


rename : State -> Page -> Int -> String -> Result String (List Place)
rename state page offset name =
    case renamable state page offset of
        Err message ->
            Err message

        Ok _ ->
            case at state page offset of
                Nothing ->
                    Err "There is no name here that can be changed."

                Just ( _, _, symbol ) ->
                    let
                        found =
                            mentionsOf state symbol

                        old =
                            oldName found

                        places =
                            found
                                |> List.concatMap
                                    (\( other, items ) ->
                                        items
                                            |> List.map (\item -> { page = other, range = item.range })
                                    )

                        afterState =
                            renamedState state places old name
                    in
                    renameChecked state afterState name old found places symbol


oldName : List ( Page, List Mention ) -> String
oldName found =
    found
        |> firstJust
            (\( other, items ) ->
                case items of
                    item :: _ ->
                        Just
                            (String.slice
                                (rangeStart item.range)
                                (rangeEnd item.range)
                                other.text
                            )

                    [] ->
                        Nothing
            )
        |> Maybe.withDefault ""


renamedState : State -> List Place -> String -> String -> State
renamedState state places old name =
    let
        changedText =
            places
                |> List.map (.page >> .path)
                |> distinctBy identity
                |> List.filterMap
                    (\path ->
                        let
                            group =
                                places
                                    |> List.filter (\place -> place.page.path == path)
                        in
                        case group of
                            first :: _ ->
                                Just
                                    ( path
                                    , replaceSorted old name first.page.text (List.map .range group)
                                    )

                            [] ->
                                Nothing
                    )

        changedWritten =
            state.written
                |> List.map
                    (\item ->
                        case List.filter (\( path, _ ) -> path == item.path) changedText of
                            ( _, text ) :: _ ->
                                { item | text = text }

                            [] ->
                                item
                    )

        analysis =
            Project.editor Project.Everything state.settings state.catalog changedWritten
    in
    stateOf state.settings state.catalog changedWritten analysis


renameSymbol : Symbol -> String -> Symbol -> Symbol
renameSymbol oldSymbol name symbolNow =
    if symbolNow /= oldSymbol then
        symbolNow

    else
        case symbolNow of
            GlobalSymbol key ->
                let
                    moved =
                        { name = name, home = (nameOfKey key).home }

                    movedKey =
                        case key of
                            ValueKey _ ->
                                ValueKey moved

                            TypeKey _ ->
                                TypeKey moved

                            OperatorKey _ ->
                                OperatorKey moved
                in
                GlobalSymbol movedKey

            _ ->
                symbolNow


sameMeanings : State -> State -> Symbol -> String -> List ( Page, List Mention ) -> Bool
sameMeanings state afterState oldSymbol name found =
    found
        |> List.all
            (\( other, _ ) ->
                let
                    expected =
                        viewMentions other
                            |> List.map
                                (\item ->
                                    renameSymbol oldSymbol name (symbolOf state other.home item.meaning)
                                )

                    actual =
                        findPage afterState other.home
                            |> Maybe.map
                                (\afterPage ->
                                    viewMentions afterPage
                                        |> List.map
                                            (\item ->
                                                symbolOf afterState afterPage.home item.meaning
                                            )
                                )
                            |> Maybe.withDefault []
                in
                actual == expected
            )


newNameProblem : String -> String -> Maybe String
newNameProblem old name =
    if not (validNewName name) || isUpperName name /= isUpperName old then
        let
            first =
                if isUpperName old then
                    "a capital"

                else
                    "a small"
        in
        Just
            ("'"
                ++ name
                ++ "' cannot replace '"
                ++ old
                ++ "': a name here is letters, digits and _, starting with "
                ++ first
                ++ " letter."
            )

    else
        Nothing


damagedPath : List ( Page, List Mention ) -> Maybe String
damagedPath found =
    found
        |> firstJust
            (\( other, _ ) ->
                if List.isEmpty other.tree.errors then
                    Nothing

                else
                    Just other.path
            )


{-| The errors without the lines that are only missing: a program is right without those.
-}
mistakes : State -> List Diagnostic
mistakes state =
    state.errors |> List.filter (.code >> String.startsWith "L" >> not)


renameChecked :
    State
    -> State
    -> String
    -> String
    -> List ( Page, List Mention )
    -> List Place
    -> Symbol
    -> Result String (List Place)
renameChecked state afterState name old found places symbol =
    case newNameProblem old name of
        Just problem ->
            Err problem

        Nothing ->
            case damagedPath found of
                Just path ->
                    Err (path ++ " cannot be read completely. Correct its syntax first.")

                Nothing ->
                    if
                        found
                            |> List.any (\( _, items ) -> items |> List.any .isField)
                    then
                        Err ("'" ++ old ++ "' is also a field's name in a pattern here.")

                    else if not (sameMeanings state afterState symbol name found) then
                        Err ("'" ++ name ++ "' already means something where '" ++ old ++ "' is used.")

                    else
                        case List.head (mistakes afterState) of
                            Just error ->
                                if List.length (mistakes afterState) > List.length (mistakes state) then
                                    Err ("This would be an error: " ++ firstDiagnosticLine error)

                                else
                                    Ok places

                            Nothing ->
                                Ok places
