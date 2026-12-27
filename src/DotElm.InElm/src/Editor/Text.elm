module Editor.Text exposing (..)

{-| Finding words, lines and qualified names in source text.
-}

import Checked exposing (GlobalName, OriginKey(..), Scheme)
import Letters
import Syntax exposing (Range(..))
import TypeText


startPosition : Range -> ( Int, Int, Int )
startPosition (Range offset line column _ _ _) =
    ( offset, line, column )


endPosition : Range -> ( Int, Int, Int )
endPosition (Range _ _ _ offset line column) =
    ( offset, line, column )


wholeRange : Range -> Range -> Range
wholeRange first second =
    let
        ( startOffset, startLine, startColumn ) =
            startPosition first

        ( endOffset, endLine, endColumn ) =
            endPosition second
    in
    Range startOffset startLine startColumn endOffset endLine endColumn


isUpperName : String -> Bool
isUpperName text =
    case String.uncons text of
        Just ( first, _ ) ->
            Letters.isUpper (Char.toCode first)

        Nothing ->
            False


lineStartAt : String -> Int -> Int
lineStartAt text index =
    text
        |> String.indexes "\n"
        |> List.filter (\found -> found <= index)
        |> List.reverse
        |> List.head
        |> Maybe.map ((+) 1)
        |> Maybe.withDefault 0


charAt : String -> Int -> Maybe Char
charAt text index =
    String.slice index (index + 1) text |> String.uncons |> Maybe.map Tuple.first


isWordChar : Char -> Bool
isWordChar letter =
    let
        code =
            Char.toCode letter
    in
    Letters.isLetter code || Letters.isDigit code || letter == '_'


isUpperCaseChar : Char -> Bool
isUpperCaseChar letter =
    Letters.isUpper (Char.toCode letter)


wordStart : String -> Int -> Int
wordStart text offset =
    if offset > 0 then
        case charAt text (offset - 1) of
            Just letter ->
                if isWordChar letter then
                    wordStart text (offset - 1)

                else
                    offset

            Nothing ->
                offset

    else
        offset


wordStop : String -> Int -> Int
wordStop text offset =
    if offset < String.length text then
        case charAt text offset of
            Just letter ->
                if isWordChar letter then
                    wordStop text (offset + 1)

                else
                    offset

            Nothing ->
                offset

    else
        offset


nameOfKey : OriginKey -> GlobalName
nameOfKey key =
    case key of
        ValueKey name ->
            name

        TypeKey name ->
            name

        OperatorKey name ->
            name


schemeText : Scheme -> String
schemeText scheme =
    TypeText.mono scheme.variables (TypeText.short scheme.body)


has : Int -> Range -> Bool
has offset range =
    let
        (Range start _ _ stop _ _) =
            range
    in
    start <= offset && offset <= stop


isSpaceChar : Char -> Bool
isSpaceChar letter =
    List.member letter [ ' ', '\t', '\n', '\u{000D}', '\u{000B}', '\u{000C}' ]


dropSpaces : String -> String
dropSpaces text =
    dropWhileChar isSpaceChar text


dropWhileChar : (Char -> Bool) -> String -> String
dropWhileChar step text =
    case String.uncons text of
        Just ( letter, rest ) ->
            if step letter then
                dropWhileChar step rest

            else
                text

        Nothing ->
            text


takeWhileChar : (Char -> Bool) -> String -> ( String, String )
takeWhileChar step text =
    case String.uncons text of
        Just ( letter, rest ) ->
            if step letter then
                let
                    ( found, after ) =
                        takeWhileChar step rest
                in
                ( String.cons letter found, after )

            else
                ( "", text )

        Nothing ->
            ( "", text )


isModuleChar : Char -> Bool
isModuleChar letter =
    isWordChar letter || letter == '.'


importKeywordLine : String -> Bool
importKeywordLine line =
    if not (String.startsWith "import" line) then
        False

    else
        let
            rest =
                String.dropLeft 6 line
        in
        case String.uncons rest of
            Just ( first, _ ) ->
                if not (isSpaceChar first) then
                    False

                else
                    String.all isModuleChar (dropSpaces rest)

            Nothing ->
                False


parseImportExposing : String -> Maybe String
parseImportExposing line =
    if not (String.startsWith "import" line) then
        Nothing

    else
        let
            rest =
                String.dropLeft 6 line
        in
        case String.uncons rest of
            Just ( first, _ ) ->
                if not (isSpaceChar first) then
                    Nothing

                else
                    parseAfterImport (dropSpaces rest)

            Nothing ->
                Nothing


parseAfterImport : String -> Maybe String
parseAfterImport text =
    let
        ( modulePath, afterModule ) =
            takeWhileChar isModuleChar text
    in
    if String.isEmpty modulePath then
        Nothing

    else
        case String.uncons afterModule of
            Just ( space, _ ) ->
                if not (isSpaceChar space) then
                    Nothing

                else
                    parseAfterModule modulePath (dropSpaces afterModule)

            Nothing ->
                Nothing


parseAfterModule : String -> String -> Maybe String
parseAfterModule modulePath afterSpaces =
    if not (String.startsWith "as" afterSpaces) then
        exposingTail modulePath afterSpaces

    else
        let
            afterAs =
                String.dropLeft 2 afterSpaces
        in
        case String.uncons afterAs of
            Just ( asSpace, _ ) ->
                if isSpaceChar asSpace then
                    parseAlias modulePath (dropSpaces afterAs)

                else
                    Nothing

            Nothing ->
                Nothing


parseAlias : String -> String -> Maybe String
parseAlias modulePath afterAsSpaces =
    let
        ( aliasName, afterAlias ) =
            takeWhileChar isWordChar afterAsSpaces
    in
    if String.isEmpty aliasName then
        Nothing

    else
        case String.uncons afterAlias of
            Just ( aliasSpace, _ ) ->
                if isSpaceChar aliasSpace then
                    exposingTail modulePath (dropSpaces afterAlias)

                else
                    Nothing

            Nothing ->
                Nothing


exposingTail : String -> String -> Maybe String
exposingTail modulePath text =
    if not (String.startsWith "exposing" text) then
        Nothing

    else
        let
            after =
                String.dropLeft 8 text |> dropSpaces
        in
        case String.uncons after of
            Just ( open, _ ) ->
                if open == '(' then
                    Just modulePath

                else
                    Nothing

            Nothing ->
                Nothing


afterLastSpace : String -> String
afterLastSpace line =
    case String.indexes " " line |> List.reverse |> List.head of
        Just index ->
            String.dropLeft (index + 1) line

        Nothing ->
            line


trailingQualifierRun : String -> String
trailingQualifierRun text =
    let
        length =
            String.length text

        start =
            findQualifierStart text (length - 1)
    in
    String.slice start length text


findQualifierStart : String -> Int -> Int
findQualifierStart text index =
    if index < 0 then
        0

    else
        case charAt text index of
            Just letter ->
                if isWordChar letter || letter == '.' then
                    findQualifierStart text (index - 1)

                else
                    index + 1

            Nothing ->
                index + 1


validQualifier : String -> Bool
validQualifier text =
    let
        parts =
            String.split "." text

        validSegment part =
            case String.uncons part of
                Just ( first, rest ) ->
                    isUpperCaseChar first && String.all isWordChar rest

                Nothing ->
                    False
    in
    not (List.isEmpty parts) && List.all validSegment parts


qualifiedBeforeDot : String -> Maybe String
qualifiedBeforeDot line =
    if not (String.endsWith "." line) then
        Nothing

    else
        let
            run =
                trailingQualifierRun (String.dropRight 1 line)
        in
        if validQualifier run then
            Just run

        else
            Nothing
