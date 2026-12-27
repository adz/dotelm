module Editor exposing (answer, service)

{-| Answers an editor's questions about a project. Nothing here changes the project, and places are offsets in the text.
-}

import Catalog exposing (Catalog)
import Dict
import Editor.Completion exposing (..)
import Editor.Core exposing (..)
import Editor.Explore exposing (..)
import Editor.Json exposing (..)
import Editor.Rename exposing (..)
import Project exposing (Page, Settings, Written)
import Syntax exposing (Declaration(..), Located(..))
import Told



-- DISPATCH


answer : Settings -> Catalog -> List Written -> List String -> String
answer settings catalog written question =
    let
        state =
            stateOf settings catalog written (Project.editor Project.Everything settings catalog written)
    in
    case question of
        [ "search", text ] ->
            search state (decodePath text)
                |> List.map
                    (\( page, item ) ->
                        encodeArray [ sourceFileJson page, outlineJson item ]
                    )
                |> encodeArray

        [ "modules" ] ->
            modulesAnswer state

        "look" :: moduleName :: _ ->
            lookModuleAnswer state moduleName

        "look-search" :: query :: by ->
            lookSearchAnswer state query (List.head by == Just "type")

        _ ->
            answerPage state question


{-| All that the running compiler tells after an edit, from one check: every error as `Told` writes them, the notices,
and without errors the types of what the modules in `changed` declare. `Nothing` stands for every module of the project.
-}
service : Settings -> Catalog -> List Written -> List String -> Maybe (List String) -> String
service settings catalog written notices changed =
    let
        analysis =
            Project.editor Project.Reached settings catalog written

        state =
            stateOf settings catalog written analysis

        isWanted page =
            case changed of
                Just paths ->
                    List.member page.path paths

                Nothing ->
                    True

        types =
            if List.isEmpty analysis.errors then
                analysis.pages
                    |> List.filter (\page -> page.home.package == application && isWanted page)
                    |> List.concatMap (typesIn state)

            else
                []
    in
    encodeFields
        [ ( "errors", encodeString (Told.lines analysis.errors) )
        , ( "notices", notices |> List.map encodeString |> encodeArray )
        , ( "types", types |> List.map encodeString |> encodeArray )
        ]


{-| Each value of a module with its type on one line. One with a signature has that as its author wrote it. Its full
type names no records, but writes out each with all that it has inside, which can take more memory than there is.
-}
typesIn : State -> Page -> List String
typesIn state page =
    let
        signatures =
            page.tree.declarations |> List.filterMap signature |> Dict.fromList

        signature (At _ declaration) =
            case declaration of
                TypeAnnotation (At _ name) (At range _) ->
                    Just ( name, String.slice (rangeStart range) (rangeEnd range) page.text |> onOneLine )

                _ ->
                    Nothing

        typeOf (Outline { name, kind }) =
            if kind == ValueKind || kind == FunctionKind then
                Dict.get name signatures
                    |> orElse (\_ -> schemeOf state { home = page.home, name = name } |> Maybe.map onOneLine)
                    |> Maybe.map (\written -> String.join "." (page.home.name ++ [ name ]) ++ " : " ++ written)

            else
                Nothing

        orElse next found =
            case found of
                Just _ ->
                    found

                Nothing ->
                    next ()

        onOneLine =
            String.words >> String.join " "
    in
    outline state page |> List.concatMap outlineFlatten |> List.filterMap typeOf


answerPage : State -> List String -> String
answerPage state question =
    case question of
        [ "definition", pagePath, offsetWord ] ->
            withPage state
                pagePath
                (\current page ->
                    definition current page (offsetOf offsetWord)
                        |> Maybe.map placeJson
                        |> Maybe.withDefault "null"
                )

        [ "references", pagePath, offsetWord, withDeclaration ] ->
            withPage state
                pagePath
                (\current page ->
                    references current page (offsetOf offsetWord) (withDeclaration == "yes")
                        |> List.map placeJson
                        |> encodeArray
                )

        [ "hover", pagePath, offsetWord ] ->
            withPage state
                pagePath
                (\current page ->
                    hover current page (offsetOf offsetWord)
                        |> Maybe.map
                            (\( text, doc, range ) ->
                                encodeArray [ encodeString text, maybeString doc, rangeJson range ]
                            )
                        |> Maybe.withDefault "null"
                )

        [ "outline", pagePath ] ->
            withPage state pagePath (\current page -> outline current page |> List.map outlineJson |> encodeArray)

        [ "declared", pagePath ] ->
            withPage state pagePath (\current page -> declared current page |> List.map declaredJson |> encodeArray)

        [ "imports", pagePath ] ->
            withPage state pagePath (\current page -> imports current page |> List.map encodeString |> encodeArray)

        [ "uses", pagePath ] ->
            withPage state pagePath (\current page -> uses current page |> List.map encodeString |> encodeArray)

        [ "importers", pagePath ] ->
            withPage state pagePath (\current page -> importers current page |> List.map moduleIdJson |> encodeArray)

        [ "affected", pagePath ] ->
            withPage state pagePath (\current page -> affected current page |> List.map moduleIdJson |> encodeArray)

        [ "conditions", pagePath, name ] ->
            withPage state
                pagePath
                (\current page ->
                    conditionsOf current { home = page.home, name = name }
                        |> List.map encodeString
                        |> encodeArray
                )

        _ ->
            answerEdit state question


answerEdit : State -> List String -> String
answerEdit state question =
    case question of
        [ "complete", pagePath, offsetWord ] ->
            withPage state
                pagePath
                (\current page ->
                    complete current page (offsetOf offsetWord)
                        |> List.map itemJson
                        |> encodeArray
                )

        [ "renamable", pagePath, offsetWord ] ->
            withPage state
                pagePath
                (\current page ->
                    renamable current page (offsetOf offsetWord)
                        |> resultJson rangeJson
                )

        "rename" :: pagePath :: offsetWord :: nameWords ->
            withPage state
                pagePath
                (\current page ->
                    rename current page (offsetOf offsetWord) (String.join " " nameWords)
                        |> resultPlacesJson
                )

        _ ->
            "null"


withPage : State -> String -> (State -> Page -> String) -> String
withPage state pagePath step =
    case findPageByPath state (decodePath pagePath) of
        Just page ->
            step state page

        Nothing ->
            "null"


offsetOf : String -> Int
offsetOf word =
    String.toInt word |> Maybe.withDefault -1


decodePath : String -> String
decodePath path =
    String.replace "%20" " " path


modulesAnswer : State -> String
modulesAnswer state =
    let
        modules =
            state.pages
                |> List.filter (\page -> page.home.package == application)
                |> List.sortBy (\page -> page.home.name)
                |> List.map
                    (\page ->
                        encodeFields
                            [ ( "name", encodeString (String.join "." page.home.name) )
                            , ( "path", encodeString page.path )
                            ]
                    )

        libraries =
            state.catalog.packages
                |> Dict.values
                |> List.concatMap .exposed
                |> List.map (String.join ".")
                |> List.sort
                |> distinctBy identity
                |> List.map encodeString
    in
    encodeFields
        [ ( "modules", encodeArray modules )
        , ( "libraries", encodeArray libraries )
        ]


lookModuleAnswer : State -> String -> String
lookModuleAnswer state moduleName =
    case findPageByName state moduleName of
        Nothing ->
            "null"

        Just page ->
            case lookableDeclared state page of
                Nothing ->
                    "null"

                Just found ->
                    encodeFields
                        [ ( "module", encodeString moduleName )
                        , ( "items", encodeArray (List.map (lookItemJson Nothing) found) )
                        ]


lookSearchAnswer : State -> String -> Bool -> String
lookSearchAnswer state query byType =
    lookSearch state (decodePath query) byType
        |> List.map
            (\( page, found ) ->
                lookItemJson (Just (String.join "." page.home.name)) { found | doc = Nothing }
            )
        |> encodeArray
