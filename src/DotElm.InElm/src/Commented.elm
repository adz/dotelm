module Commented exposing
    ( Block
    , Classification(..)
    , Protected
    , classify
    , commentInsideExposeAll
    , commented
    , converted
    , diagnostics
    , errorText
    , fromComments
    , importNotices
    , notice
    , notices
    , noticesUnder
    , protect
    , ranges
    , restore
    , ruled
    , toComments
    , told
    )

{-| Proof conditions around standard Elm tools: converting them to comments and back, protecting them from a formatter,
and noticing comments that are not checked.
-}

import Dict exposing (Dict)
import Letters
import Lexing exposing (Comment(..), CommentKind(..))
import Parsing
import Reports exposing (Diagnostic)
import Set exposing (Set)
import Syntax exposing (..)
import Told


type alias ConditionError =
    Parsing.Error


type alias Block =
    { range : Range
    , indentation : Int
    , lines : List String
    , isInvariant : Bool
    }


type alias Protected =
    { text : String, blocks : Dict String Block }


type Classification
    = ForeignModule
    | CommentInExposing
    | ProofConditions Parsing.Report
    | ParseFailed (List Parsing.Error)
    | Ready Parsing.Report


type alias Repeated =
    { name : String, before : String, after : String, range : Range }


rangeStartOffset : Range -> Int
rangeStartOffset (Range startOffset _ _ _ _ _) =
    startOffset


rangeStartLine : Range -> Int
rangeStartLine (Range _ startLine _ _ _ _) =
    startLine


rangeStartColumn : Range -> Int
rangeStartColumn (Range _ _ startColumn _ _ _) =
    startColumn


rangeEndOffset : Range -> Int
rangeEndOffset (Range _ _ _ endOffset _ _) =
    endOffset


rangeEndLine : Range -> Int
rangeEndLine (Range _ _ _ _ endLine _) =
    endLine



-- THE PLACES OF PROOF CONDITIONS


ranges : Parsing.Report -> List Range
ranges report =
    report.declarations
        |> List.concatMap rangesOfDeclaration


rangesOfDeclaration : Located Declaration -> List Range
rangesOfDeclaration declaration =
    case declaration of
        At _ (ConditionedValue _ conditions _) ->
            conditions |> List.map rangeOfCondition

        At declarationRange (InvariantDeclaration _ _ _) ->
            [ declarationRange ]

        At _ (ValueDeclaration _ _) ->
            []

        At _ (TypeAnnotation _ _) ->
            []

        At _ (TypeAlias _ _ _) ->
            []

        At _ (CustomType _ _ _) ->
            []

        At _ (PortDeclaration _ _) ->
            []

        At _ (InfixDeclaration _ _ _ _) ->
            []


rangeOfCondition : Located Condition -> Range
rangeOfCondition (At conditionRange _) =
    conditionRange



-- CONDITIONS AS COMMENTS


toComments : String -> Result (List Parsing.Error) String
toComments text =
    let
        report =
            Parsing.parse text

        lines =
            String.split "\n" text

        offending =
            ranges report |> List.filter (hasCodeBefore lines) |> List.head
    in
    if not (List.isEmpty report.errors) then
        Err report.errors

    else
        case offending of
            Just foundRange ->
                Err
                    [ { problem =
                            { expected = "condition on its own line"
                            , found = "code before the condition"
                            , hint = "Put the condition on a separate indented line before converting it."
                            }
                      , range = foundRange
                      }
                    ]

            Nothing ->
                let
                    marked =
                        ranges report
                            |> List.concatMap
                                (\conditionRange ->
                                    List.range
                                        (rangeStartLine conditionRange)
                                        (rangeEndLine conditionRange)
                                )
                            |> Set.fromList

                    markLine index line =
                        if Set.member (index + 1) marked then
                            "--@ " ++ line

                        else
                            line
                in
                lines
                    |> List.indexedMap markLine
                    |> String.join "\n"
                    |> Ok


hasCodeBefore : List String -> Range -> Bool
hasCodeBefore lines conditionRange =
    let
        before =
            case List.head (List.drop (rangeStartLine conditionRange - 1) lines) of
                Just conditionLine ->
                    String.left (rangeStartColumn conditionRange - 1) conditionLine

                Nothing ->
                    ""
    in
    String.trim before /= ""


fromComments : String -> Result (List Parsing.Error) String
fromComments text =
    let
        restored =
            text
                |> String.split "\n"
                |> List.map
                    (\writtenLine ->
                        let
                            content =
                                trimStartSpacesTabs writtenLine
                        in
                        if String.startsWith "--@ " content then
                            String.dropLeft 4 content

                        else
                            writtenLine
                    )
                |> String.join "\n"

        report =
            Parsing.parse restored
    in
    if List.isEmpty report.errors then
        Ok restored

    else
        Err report.errors


trimStartSpacesTabs : String -> String
trimStartSpacesTabs written =
    case String.uncons written of
        Just ( first, rest ) ->
            if first == ' ' || first == '\t' then
                trimStartSpacesTabs rest

            else
                written

        Nothing ->
            written



-- COMMENTED CONDITIONS AS NOTICES


notice : String -> Maybe Parsing.Error
notice text =
    if not (String.contains "--@" text) then
        Nothing

    else
        let
            ( _, comments ) =
                Lexing.scan text
        in
        comments |> List.filterMap commentNotice |> List.head


commentNotice : Comment -> Maybe Parsing.Error
commentNotice comment =
    case comment of
        Comment LineComment commentText offset line column endOffset endLine endColumn ->
            if isConditionComment commentText then
                Just
                    { problem =
                        { expected = "checked proof conditions"
                        , found = "commented conditions are not being checked"
                        , hint = "Run dotelm convert --from-comments FILE to check them."
                        }
                    , range = Range offset line column endOffset endLine endColumn
                    }

            else
                Nothing

        Comment BlockComment _ _ _ _ _ _ _ ->
            Nothing

        Comment DocumentationComment _ _ _ _ _ _ _ ->
            Nothing


isConditionComment : String -> Bool
isConditionComment commentText =
    if not (String.startsWith "--@" commentText) then
        False

    else
        let
            afterMarker =
                String.dropLeft 3 commentText

            afterSpace =
                String.trimLeft afterMarker
        in
        if String.length afterSpace == String.length afterMarker then
            False

        else
            [ "needs", "requires", "ensures", "invariant" ]
                |> List.any (\keyword -> startsWholeKeyword keyword afterSpace)


startsWholeKeyword : String -> String -> Bool
startsWholeKeyword keyword text =
    if not (String.startsWith keyword text) then
        False

    else
        case String.uncons (String.dropLeft (String.length keyword) text) of
            Just ( next, _ ) ->
                not (isWordCharacter next)

            Nothing ->
                True


isWordCharacter : Char -> Bool
isWordCharacter letter =
    let
        code =
            Char.toCode letter
    in
    if code <= 0x7F then
        Char.isAlphaNum letter || letter == '_'

    else
        Letters.isLetter code || Letters.isNumber code || letter == '_'


told : String -> String -> Parsing.Error -> String
told path kind reported =
    let
        (Range _ line column _ _ _) =
            reported.range
    in
    String.concat
        [ path
        , ":"
        , String.fromInt line
        , ":"
        , String.fromInt column
        , ": "
        , kind
        , ": "
        , reported.problem.found
        , ". "
        , reported.problem.hint
        ]


notices : List ( String, String ) -> List String
notices sources =
    sources
        |> List.filterMap
            (\( path, text ) ->
                notice text |> Maybe.map (told path "notice")
            )



-- REPEATED IMPORTS


importNotices : String -> List Parsing.Error
importNotices text =
    importsOf text
        |> Maybe.withDefault []
        |> repeated
        |> List.map
            (\repeatedItem ->
                { problem =
                    { expected = "one import of each type name"
                    , found =
                        "'"
                            ++ repeatedItem.name
                            ++ "' is imported from "
                            ++ repeatedItem.before
                            ++ " and from "
                            ++ repeatedItem.after
                    , hint = "The last one counts. Leave out the other."
                    }
                , range = repeatedItem.range
                }
            )


noticesUnder : Bool -> List ( String, String ) -> List String
noticesUnder lastCounts sources =
    sources
        |> List.concatMap
            (\( path, text ) ->
                (notice text |> Maybe.map (told path "notice") |> Maybe.map List.singleton |> Maybe.withDefault [])
                    ++ (if lastCounts then
                            importNotices text |> List.map (told path "warning")

                        else
                            []
                       )
            )


importsOf : String -> Maybe (List (Located Import))
importsOf text =
    let
        textLines =
            String.split "\n" text
    in
    case lastImportLine textLines of
        Nothing ->
            parseImports text

        Just lastIndex ->
            let
                more =
                    textLines
                        |> List.drop (lastIndex + 1)
                        |> takeWhile afterImportLine
                        |> List.length

                prefixText =
                    textLines
                        |> List.take (lastIndex + more + 1)
                        |> String.join "\n"
                        |> (\joined -> joined ++ "\n")
            in
            case parseImports prefixText of
                Just imports ->
                    Just imports

                Nothing ->
                    parseImports text


lastImportLine : List String -> Maybe Int
lastImportLine textLines =
    textLines
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, textLine ) -> String.startsWith "import " textLine)
        |> List.reverse
        |> List.head
        |> Maybe.map Tuple.first


takeWhile : (item -> Bool) -> List item -> List item
takeWhile predicate items =
    case items of
        first :: rest ->
            if predicate first then
                first :: takeWhile predicate rest

            else
                []

        [] ->
            []


afterImportLine : String -> Bool
afterImportLine textLine =
    String.trim textLine == "" || String.trimLeft textLine /= textLine


parseImports : String -> Maybe (List (Located Import))
parseImports text =
    let
        report =
            Parsing.parse text
    in
    if List.isEmpty report.errors then
        Just report.imports

    else
        Nothing


repeated : List (Located Import) -> List Repeated
repeated imports =
    let
        named =
            imports
                |> List.concatMap namedTypes

        gather ( home, At nameRange name ) ( found, homes ) =
            let
                nextFound =
                    case Dict.get name homes of
                        Just before ->
                            if before == home then
                                found

                            else
                                { name = name, before = before, after = home, range = nameRange } :: found

                        Nothing ->
                            found
            in
            ( nextFound, Dict.insert name home homes )
    in
    named
        |> List.foldl gather ( [], Dict.empty )
        |> Tuple.first
        |> List.reverse


namedTypes : Located Import -> List ( String, Located String )
namedTypes declaration =
    case declaration of
        At _ (Import (At _ parts) _ (Just exposingValue)) ->
            case exposingValue of
                At _ (Explicit items) ->
                    let
                        home =
                            String.join "." parts
                    in
                    items
                        |> List.filterMap
                            (\(At _ exposed) ->
                                case exposed of
                                    ExposedType exposedName _ ->
                                        Just ( home, exposedName )

                                    ExposedValue _ ->
                                        Nothing

                                    ExposedOperator _ ->
                                        Nothing
                            )

                At _ ExposeAll ->
                    []

        At _ (Import _ _ Nothing) ->
            []



-- SAVING CONDITIONS FROM A FORMATTER


protect : String -> Parsing.Report -> Protected
protect text report =
    let
        normalizedLines =
            String.replace "\u{000D}\n" "\n" text |> String.split "\n"

        prefix =
            freshPrefix text "-- DOTELM_PROOF_"

        invariantLines =
            report.declarations
                |> List.filterMap invariantStartLine
                |> Set.fromList

        blockEntries =
            ranges report
                |> List.indexedMap (makeBlock normalizedLines prefix invariantLines)

        blocks =
            Dict.fromList blockEntries

        starts =
            blockEntries
                |> List.map
                    (\( marker, block ) ->
                        ( rangeStartLine block.range - 1
                        , ( marker, rangeEndLine block.range, block.indentation )
                        )
                    )
                |> Dict.fromList

        protectedText =
            protectLines normalizedLines starts 0 []
                |> List.reverse
                |> String.join "\n"
    in
    { text = protectedText, blocks = blocks }


freshPrefix : String -> String -> String
freshPrefix text prefix =
    if String.contains prefix text then
        freshPrefix text (prefix ++ "_")

    else
        prefix


invariantStartLine : Located Declaration -> Maybe Int
invariantStartLine declaration =
    case declaration of
        At declarationRange (InvariantDeclaration _ _ _) ->
            Just (rangeStartLine declarationRange)

        At _ (ValueDeclaration _ _) ->
            Nothing

        At _ (ConditionedValue _ _ _) ->
            Nothing

        At _ (TypeAnnotation _ _) ->
            Nothing

        At _ (TypeAlias _ _ _) ->
            Nothing

        At _ (CustomType _ _ _) ->
            Nothing

        At _ (PortDeclaration _ _) ->
            Nothing

        At _ (InfixDeclaration _ _ _ _) ->
            Nothing


makeBlock : List String -> String -> Set Int -> Int -> Range -> ( String, Block )
makeBlock normalizedLines prefix invariantLines index conditionRange =
    let
        startLine =
            rangeStartLine conditionRange

        endLine =
            rangeEndLine conditionRange

        block =
            { range = conditionRange
            , indentation = rangeStartColumn conditionRange - 1
            , lines =
                normalizedLines
                    |> List.drop (startLine - 1)
                    |> List.take (max 0 (endLine - startLine + 1))
            , isInvariant = Set.member startLine invariantLines
            }
    in
    ( prefix ++ String.fromInt index, block )


protectLines :
    List String
    -> Dict Int ( String, Int, Int )
    -> Int
    -> List String
    -> List String
protectLines lines starts index found =
    case lines of
        [] ->
            found

        current :: rest ->
            case Dict.get index starts of
                Just ( marker, finish, indentation ) ->
                    let
                        skipped =
                            List.drop (finish - index - 1) rest
                    in
                    protectLines skipped
                        starts
                        finish
                        ((String.repeat indentation " " ++ marker) :: found)

                Nothing ->
                    protectLines rest starts (index + 1) (current :: found)


restore : Dict String Block -> String -> Result String String
restore blocks formatted =
    let
        ( restored, seen ) =
            formatted
                |> String.split "\n"
                |> List.foldl (restoreLine blocks) ( [], Set.empty )
    in
    if Set.size seen /= Dict.size blocks then
        Err "elm-format lost a proof placeholder"

    else
        Ok (List.reverse restored |> String.join "\n")


restoreLine :
    Dict String Block
    -> String
    -> ( List String, Set String )
    -> ( List String, Set String )
restoreLine blocks formattedLine ( restored, seen ) =
    let
        marker =
            String.trim formattedLine
    in
    case Dict.get marker blocks of
        Nothing ->
            ( formattedLine :: restored, seen )

        Just block ->
            let
                withoutGap =
                    if block.isInvariant then
                        dropTrailingBlanks restored

                    else
                        restored

                indentation =
                    String.length formattedLine - String.length (String.trimLeft formattedLine)
            in
            ( block.lines
                |> List.foldl (\originalLine found -> adjustLine block indentation originalLine :: found)
                    withoutGap
            , Set.insert marker seen
            )


dropTrailingBlanks : List String -> List String
dropTrailingBlanks restored =
    case restored of
        last :: earlier ->
            if String.trim last == "" then
                dropTrailingBlanks earlier

            else
                restored

        [] ->
            []


adjustLine : Block -> Int -> String -> String
adjustLine block indentation originalLine =
    let
        content =
            trimStartSpacesTabs originalLine

        before =
            String.length originalLine - String.length content
    in
    if content == "" then
        ""

    else
        String.repeat (max 0 (indentation + before - block.indentation)) " " ++ content



-- CLASSIFYING A FILE FOR THE FORMATTER


classify : String -> Classification
classify text =
    let
        report =
            Parsing.parse text
    in
    if not (List.isEmpty report.errors) then
        ParseFailed report.errors

    else
        case report.header of
            Nothing ->
                Ready report

            Just (At _ (Header kind _ _)) ->
                case kind of
                    Foreign ->
                        ForeignModule

                    Ordinary ->
                        classifyOrdinary report

                    Port ->
                        classifyOrdinary report

                    Effect _ ->
                        classifyOrdinary report


classifyOrdinary : Parsing.Report -> Classification
classifyOrdinary report =
    if commentInsideExposeAll report then
        CommentInExposing

    else if hasConditions report then
        ProofConditions report

    else
        Ready report


hasConditions : Parsing.Report -> Bool
hasConditions report =
    report.declarations
        |> List.any declarationHasCondition


declarationHasCondition : Located Declaration -> Bool
declarationHasCondition declaration =
    case declaration of
        At _ (ConditionedValue _ _ _) ->
            True

        At _ (InvariantDeclaration _ _ _) ->
            True

        At _ (ValueDeclaration _ _) ->
            False

        At _ (TypeAnnotation _ _) ->
            False

        At _ (TypeAlias _ _ _) ->
            False

        At _ (CustomType _ _ _) ->
            False

        At _ (PortDeclaration _ _) ->
            False

        At _ (InfixDeclaration _ _ _ _) ->
            False


commentInsideExposeAll : Parsing.Report -> Bool
commentInsideExposeAll report =
    case report.header of
        Nothing ->
            False

        Just (At _ (Header _ _ (At exposingRange exposingValue))) ->
            case exposingValue of
                Explicit _ ->
                    False

                ExposeAll ->
                    report.comments
                        |> List.any (commentInside (rangeStartOffset exposingRange) (rangeEndOffset exposingRange))


commentInside : Int -> Int -> Comment -> Bool
commentInside startOffset endOffset comment =
    case comment of
        Comment _ _ offset _ _ commentEnd _ _ ->
            offset >= startOffset && commentEnd <= endOffset


errorText : Maybe String -> List Parsing.Error -> String
errorText path errors =
    errors |> List.map (errorLine path) |> String.join "\n"


errorLine : Maybe String -> Parsing.Error -> String
errorLine path reported =
    let
        (Range _ line column _ _ _) =
            reported.range

        problem =
            reported.problem

        wording =
            "expected "
                ++ problem.expected
                ++ "; found "
                ++ problem.found
                ++ ". "
                ++ problem.hint
    in
    case path of
        Just givenPath ->
            givenPath ++ ":" ++ String.fromInt line ++ ":" ++ String.fromInt column ++ ": " ++ wording

        Nothing ->
            String.fromInt line ++ ":" ++ String.fromInt column ++ ": " ++ wording



-- THE COMPILER'S WISHES


commented : List ( String, String ) -> Result (List String) String
commented files =
    applyToFiles toComments files


ruled : List ( String, String ) -> Result (List String) String
ruled files =
    applyToFiles fromComments files


converted : Bool -> List ( String, String ) -> Result (List String) String
converted makeComments files =
    if makeComments then
        commented files

    else
        ruled files


applyToFiles :
    (String -> Result (List Parsing.Error) String)
    -> List ( String, String )
    -> Result (List String) String
applyToFiles step files =
    let
        prepared =
            files |> List.map (\( path, text ) -> ( path, step text ))

        problems =
            prepared
                |> List.concatMap
                    (\( path, result ) ->
                        case result of
                            Ok _ ->
                                []

                            Err errors ->
                                diagnostics path errors
                    )
    in
    if List.isEmpty problems then
        let
            changed =
                prepared
                    |> List.filterMap
                        (\( path, result ) ->
                            case result of
                                Ok text ->
                                    Just ( path, text )

                                Err _ ->
                                    Nothing
                        )
        in
        Ok (frameFiles changed)

    else
        Err [ Told.lines problems ]


frameFiles : List ( String, String ) -> String
frameFiles files =
    case files of
        [ ( _, text ) ] ->
            text

        _ ->
            files
                |> List.map
                    (\( path, text ) ->
                        "file "
                            ++ path
                            ++ " "
                            ++ String.fromInt (String.length text)
                            ++ "\n"
                            ++ text
                            ++ "\n"
                    )
                |> String.concat


diagnostics : String -> List Parsing.Error -> List Diagnostic
diagnostics path errors =
    let
        step reported ( counts, found ) =
            let
                (Range offset _ _ _ _ _) =
                    reported.range

                index =
                    Dict.get offset counts |> Maybe.withDefault 0

                diagnostic =
                    { id = path ++ ":" ++ String.fromInt offset ++ ":P001:" ++ String.fromInt index
                    , code = "P001"
                    , path = path
                    , range = reported.range
                    , expected = reported.problem.expected
                    , found = reported.problem.found
                    , hint = reported.problem.hint
                    , related = []
                    }
            in
            ( Dict.insert offset (index + 1) counts, diagnostic :: found )
    in
    errors
        |> List.foldl step ( Dict.empty, [] )
        |> Tuple.second
        |> List.reverse
