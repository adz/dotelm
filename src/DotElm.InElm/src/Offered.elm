module Offered exposing (Entry, Page, answer, ask, index, pages, search)

{-| What the modules of the libraries and of a project offer, read from their source without checking it. It answers
with the same text as `dotelm docs`, also when a project has mistakes.
-}

import Catalog exposing (Catalog)
import Dict exposing (Dict)
import Lexing exposing (Comment(..), CommentKind(..))
import Parsing
import Project exposing (Written)
import Suggestions
import Syntax exposing (..)


type alias Entry =
    { name : String, written : String, about : String }


{-| `package` is empty for a module of the project itself.
-}
type alias Page =
    { name : String, package : String, about : String, entries : List Entry }


{-| Reads the pages of the libraries and of the project, in the order in which `dotelm docs` lists them.
-}
pages : Catalog -> List Written -> List Page
pages catalog written =
    let
        fromPackage ( packageId, package ) =
            package.exposed
                |> List.filterMap
                    (\moduleName ->
                        case Dict.get moduleName package.sources of
                            Just source ->
                                pageWithPackage (withoutVersion packageId) source.text source.tree

                            Nothing ->
                                Nothing
                    )

        fromProject source =
            pageWithPackage "" source.text (Parsing.parse source.text)
    in
    ((Dict.toList catalog.packages |> List.concatMap fromPackage) ++ List.filterMap fromProject written)
        |> List.sortBy .name


withoutVersion : String -> String
withoutVersion package =
    package |> String.split "@" |> List.head |> Maybe.withDefault package


pageWithPackage : String -> String -> Parsing.Report -> Maybe Page
pageWithPackage package text report =
    case report.header of
        Nothing ->
            Nothing

        Just (At headerRange (Header _ (At _ moduleParts) (At _ listed))) ->
            Just
                { name = String.join "." moduleParts
                , package = package
                , about = aboutModule report text headerRange
                , entries = exposedEntries text report listed
                }


{-| The comment that says what a module is for. Lists of names for a site, and headings that only stand above one, are
left out.
-}
aboutModule : Parsing.Report -> String -> Range -> String
aboutModule report text headerRange =
    let
        after =
            rangeEnd headerRange

        first =
            List.foldl min
                (String.length text)
                (List.map (rangeStart << locatedRange) report.imports
                    ++ List.map (rangeStart << locatedRange) report.declarations
                )
    in
    documents report.comments
        |> List.filter (\comment -> commentStart comment >= after && commentEnd comment <= first)
        |> List.head
        |> Maybe.map (insideComment text)
        |> Maybe.withDefault ""
        |> withoutDocsAndEmptyHeadings


locatedRange : Located item -> Range
locatedRange (At range _) =
    range


withoutDocsAndEmptyHeadings : String -> String
withoutDocsAndEmptyHeadings text =
    removeHeadings (removeAtDocs text ++ "\n#")
        |> trimRightBy (\letter -> letter == '#' || letter == '\n' || letter == ' ')


{-| Removes a line starting with `@docs` and continuation lines that end with a comma, as `Docs.fs` does. The pattern
is `^@docs(.*,[ ]*\n)*.*$` in multiline mode.
-}
removeAtDocs : String -> String
removeAtDocs text =
    text |> String.split "\n" |> stripAtDocs |> String.join "\n"


stripAtDocs : List String -> List String
stripAtDocs lines =
    case lines of
        [] ->
            []

        line :: rest ->
            if String.startsWith "@docs" line then
                if not (List.isEmpty rest) && endsWithCommaAndSpaces (String.dropLeft 5 line) then
                    afterCommaLines rest

                else
                    "" :: stripAtDocs rest

            else
                line :: stripAtDocs rest


afterCommaLines : List String -> List String
afterCommaLines lines =
    case lines of
        [] ->
            []

        current :: rest ->
            if not (List.isEmpty rest) && endsWithCommaAndSpaces current then
                afterCommaLines rest

            else
                "" :: stripAtDocs rest


endsWithCommaAndSpaces : String -> Bool
endsWithCommaAndSpaces line =
    String.endsWith "," (trimTrailingSpaces line)


trimTrailingSpaces : String -> String
trimTrailingSpaces text =
    text |> String.toList |> List.reverse |> dropWhile (\letter -> letter == ' ') |> List.reverse |> String.fromList


{-| Removes a heading line whose following text up to the next heading is only whitespace, as `Docs.fs` does with
`^#.*\n\s*(?=#)` in multiline mode.
-}
removeHeadings : String -> String
removeHeadings text =
    stripHeadings (String.toList text) True [] |> String.fromList


stripHeadings : List Char -> Bool -> List Char -> List Char
stripHeadings remaining atLineStart kept =
    case remaining of
        [] ->
            List.reverse kept

        letter :: rest ->
            if atLineStart && letter == '#' then
                case afterHeading rest of
                    Just ( next, startsLine ) ->
                        stripHeadings next startsLine kept

                    Nothing ->
                        stripHeadings rest False (letter :: kept)

            else
                stripHeadings rest (letter == '\n') (letter :: kept)


afterHeading : List Char -> Maybe ( List Char, Bool )
afterHeading chars =
    case firstNewline chars of
        Nothing ->
            Nothing

        Just afterNewline ->
            skipHeadingSpace True afterNewline


firstNewline : List Char -> Maybe (List Char)
firstNewline chars =
    case chars of
        [] ->
            Nothing

        letter :: rest ->
            if letter == '\n' then
                Just rest

            else
                firstNewline rest


skipHeadingSpace : Bool -> List Char -> Maybe ( List Char, Bool )
skipHeadingSpace lastWasNewline chars =
    case chars of
        [] ->
            Nothing

        letter :: rest ->
            if isWhitespace letter then
                skipHeadingSpace (letter == '\n') rest

            else if letter == '#' then
                Just ( chars, lastWasNewline )

            else
                Nothing


documents : List Comment -> List Comment
documents comments =
    comments
        |> List.filter
            (\comment ->
                case commentKind comment of
                    DocumentationComment ->
                        True

                    LineComment ->
                        False

                    BlockComment ->
                        False
            )


commentKind : Comment -> CommentKind
commentKind (Comment kind _ _ _ _ _ _ _) =
    kind


commentStart : Comment -> Int
commentStart (Comment _ _ start _ _ _ _ _) =
    start


commentEnd : Comment -> Int
commentEnd (Comment _ _ _ _ _ finish _ _) =
    finish


insideComment : String -> Comment -> String
insideComment text comment =
    let
        full =
            slice text (Range (commentStart comment) 0 0 (commentEnd comment) 0 0) |> trimWhitespace
    in
    if String.length full < 5 then
        ""

    else
        String.slice 3 (String.length full - 2) full |> trimWhitespace


slice : String -> Range -> String
slice text (Range start _ _ finish _ _) =
    if finish <= start then
        ""

    else
        String.slice start finish text


rangeStart : Range -> Int
rangeStart (Range start _ _ _ _ _) =
    start


rangeEnd : Range -> Int
rangeEnd (Range _ _ _ finish _ _) =
    finish


{-| Only the nearest comment can stand right above something, for any other has that one below it.
-}
above : Parsing.Report -> String -> Int -> String
above report text place =
    let
        nearer comment found =
            if commentEnd comment <= place then
                Just comment

            else
                found

        standsAbove comment =
            if isBlank (String.slice (commentEnd comment) place text) then
                Just comment

            else
                Nothing
    in
    documents report.comments
        |> List.foldl nearer Nothing
        |> Maybe.andThen standsAbove
        |> Maybe.map (insideComment text)
        |> Maybe.withDefault ""


isBlank : String -> Bool
isBlank text =
    String.toList text |> List.all isWhitespace


declared : String -> Parsing.Report -> ( Dict String Entry, Dict String ( Entry, String ) )
declared text report =
    let
        annotated =
            report.declarations
                |> List.filterMap (annotatedEntry text report)
                |> Dict.fromList

        values =
            List.foldl (valueEntry text report annotated) annotated report.declarations
    in
    ( values, report.declarations |> List.filterMap (typeEntry text report) |> Dict.fromList )


annotatedEntry : String -> Parsing.Report -> Located Declaration -> Maybe ( String, Entry )
annotatedEntry text report located =
    case located of
        At declarationRange (TypeAnnotation (At _ valueName) (At typeRange _)) ->
            Just
                ( valueName
                , { name = valueName
                  , written = oneLine (slice text typeRange)
                  , about = above report text (rangeStart declarationRange)
                  }
                )

        At _ (ValueDeclaration _ _) ->
            Nothing

        At _ (ConditionedValue _ _ _) ->
            Nothing

        At _ (InvariantDeclaration _ _ _) ->
            Nothing

        At _ (Deriving _ _) ->
            Nothing

        At _ (TypeAlias _ _ _) ->
            Nothing

        At _ (CustomType _ _ _) ->
            Nothing

        At _ (PortDeclaration _ _) ->
            Nothing

        At _ (InfixDeclaration _ _ _ _) ->
            Nothing

        At _ (ForeignValue _ _) ->
            Nothing


valueEntry :
    String
    -> Parsing.Report
    -> Dict String Entry
    -> Located Declaration
    -> Dict String Entry
    -> Dict String Entry
valueEntry text report annotated declaration found =
    case declaration of
        At declarationRange (ValueDeclaration head _) ->
            addNamedValue text report head declarationRange found

        At declarationRange (ConditionedValue head _ _) ->
            addNamedValue text report head declarationRange found

        At declarationRange (ForeignValue name _) ->
            addNamedValue text report (Named name []) declarationRange found

        At _ (InfixDeclaration _ _ (At _ operatorName) (At _ functionName)) ->
            case Dict.get functionName annotated of
                Just known ->
                    let
                        shown =
                            "(" ++ operatorName ++ ")"
                    in
                    Dict.insert shown { known | name = shown } found

                Nothing ->
                    found

        At _ (InvariantDeclaration _ _ _) ->
            found

        At _ (Deriving _ _) ->
            found

        At _ (TypeAnnotation _ _) ->
            found

        At _ (TypeAlias _ _ _) ->
            found

        At _ (CustomType _ _ _) ->
            found

        At _ (PortDeclaration _ _) ->
            found


addNamedValue : String -> Parsing.Report -> BindingHead -> Range -> Dict String Entry -> Dict String Entry
addNamedValue text report head declarationRange found =
    case head of
        Named (At _ valueName) _ ->
            if Dict.member valueName found then
                found

            else
                Dict.insert valueName
                    { name = valueName, written = "", about = above report text (rangeStart declarationRange) }
                    found

        Destructuring _ ->
            found


typeEntry : String -> Parsing.Report -> Located Declaration -> Maybe ( String, ( Entry, String ) )
typeEntry text report located =
    case located of
        At declarationRange (TypeAlias (At _ typeName) _ _) ->
            Just
                ( typeName
                , ( { name = typeName
                    , written = slice text declarationRange
                    , about = above report text (rangeStart declarationRange)
                    }
                  , ""
                  )
                )

        At declarationRange (CustomType (At _ typeName) parameters _) ->
            let
                head =
                    "type " ++ String.join " " (typeName :: List.map (\(At _ parameter) -> parameter) parameters)
            in
            Just
                ( typeName
                , ( { name = typeName
                    , written = slice text declarationRange
                    , about = above report text (rangeStart declarationRange)
                    }
                  , head
                  )
                )

        At _ (ValueDeclaration _ _) ->
            Nothing

        At _ (ConditionedValue _ _ _) ->
            Nothing

        At _ (InvariantDeclaration _ _ _) ->
            Nothing

        At _ (Deriving _ _) ->
            Nothing

        At _ (TypeAnnotation _ _) ->
            Nothing

        At _ (PortDeclaration _ _) ->
            Nothing

        At _ (InfixDeclaration _ _ _ _) ->
            Nothing

        At _ (ForeignValue _ _) ->
            Nothing


exposedEntries : String -> Parsing.Report -> Exposing -> List Entry
exposedEntries text report listed =
    let
        ( values, types ) =
            declared text report

        typed isOpen typeName =
            case Dict.get typeName types of
                Just ( entry, head ) ->
                    if isOpen || head == "" then
                        Just entry

                    else
                        Just { entry | written = head }

                Nothing ->
                    Nothing
    in
    case listed of
        ExposeAll ->
            (Dict.values types |> List.map (\( entry, _ ) -> entry)) ++ Dict.values values

        Explicit items ->
            List.filterMap
                (\item ->
                    case item of
                        At _ (ExposedValue (At _ valueName)) ->
                            Dict.get valueName values

                        At _ (ExposedOperator (At _ operatorName)) ->
                            Dict.get ("(" ++ trimParens operatorName ++ ")") values

                        At _ (ExposedType (At _ typeName) isOpen) ->
                            typed isOpen typeName
                )
                items


trimParens : String -> String
trimParens text =
    text |> trimLeftBy isParen |> trimRightBy isParen


isParen : Char -> Bool
isParen letter =
    letter == '(' || letter == ')'


oneLine : String -> String
oneLine text =
    let
        step letter ( inSpace, kept ) =
            if isWhitespace letter then
                if inSpace then
                    ( True, kept )

                else
                    ( True, ' ' :: kept )

            else
                ( False, letter :: kept )
    in
    String.toList text
        |> List.foldl step ( False, [] )
        |> Tuple.second
        |> List.reverse
        |> String.fromList
        |> trimWhitespace


isWhitespace : Char -> Bool
isWhitespace letter =
    let
        code =
            Char.toCode letter
    in
    (code >= 9 && code <= 13)
        || List.member code [ 32, 0x85, 0xA0, 0x1680, 0x2028, 0x2029, 0x202F, 0x205F, 0x3000 ]
        || (code >= 0x2000 && code <= 0x200A)


trimWhitespace : String -> String
trimWhitespace text =
    text |> trimLeftBy isWhitespace |> trimRightBy isWhitespace


trimLeftBy : (Char -> Bool) -> String -> String
trimLeftBy unwanted text =
    text |> String.toList |> dropWhile unwanted |> String.fromList


trimRightBy : (Char -> Bool) -> String -> String
trimRightBy unwanted text =
    text |> String.toList |> List.reverse |> dropWhile unwanted |> List.reverse |> String.fromList


dropWhile : (item -> Bool) -> List item -> List item
dropWhile unwanted items =
    case items of
        first :: rest ->
            if unwanted first then
                dropWhile unwanted rest

            else
                items

        [] ->
            []


{-| The first sentence of a description, on one line, without a colon at its end.
-}
brief : String -> String
brief about =
    let
        first =
            oneLine (firstParagraph about)

        sentence =
            sentenceIn first

        chosen =
            if sentence == "" then
                first

            else
                sentence
    in
    trimRightBy (\letter -> letter == ':') chosen


firstParagraph : String -> String
firstParagraph text =
    paragraphPrefix text []


paragraphPrefix : String -> List Char -> String
paragraphPrefix remaining found =
    case String.uncons remaining of
        Just ( letter, rest ) ->
            if letter == '\n' && startsBlank rest then
                String.fromList (List.reverse found)

            else
                paragraphPrefix rest (letter :: found)

        Nothing ->
            String.fromList (List.reverse found)


startsBlank : String -> Bool
startsBlank text =
    let
        step letter ( isInside, hasNewline ) =
            if isInside then
                if isWhitespace letter then
                    ( True, hasNewline || letter == '\n' )

                else
                    ( False, hasNewline )

            else
                ( False, hasNewline )
    in
    String.toList text |> List.foldl step ( True, False ) |> Tuple.second


sentenceIn : String -> String
sentenceIn text =
    sentencePrefix text []


sentencePrefix : String -> List Char -> String
sentencePrefix remaining found =
    case String.uncons remaining of
        Just ( letter, rest ) ->
            if isSentenceEnd letter && (String.isEmpty rest || startsWithSpace rest) then
                String.fromList (List.reverse (letter :: found))

            else
                sentencePrefix rest (letter :: found)

        Nothing ->
            ""


isSentenceEnd : Char -> Bool
isSentenceEnd letter =
    letter == '.' || letter == '!' || letter == '?' || letter == ':'


startsWithSpace : String -> Bool
startsWithSpace text =
    case String.uncons text of
        Just ( letter, _ ) ->
            isWhitespace letter

        Nothing ->
            False


isType : Entry -> Bool
isType entry =
    String.startsWith "type " entry.written


lineOf : Entry -> String
lineOf entry =
    if isType entry then
        oneLine entry.written

    else if entry.written == "" then
        entry.name

    else
        entry.name ++ " : " ++ entry.written


wide : List String -> Int
wide names =
    List.foldl (\item longest -> max longest (String.length item)) 0 names


origin : Page -> List String
origin page =
    case page.package of
        "" ->
            []

        "elm/core" ->
            [ "In the package elm/core." ]

        package ->
            [ "In the package " ++ package ++ ". To use it: dotelm install " ++ package ]


purposes : Dict String String
purposes =
    Dict.fromList
        [ ( "Array", "Lists with quick access to any place." )
        , ( "Basics", "Numbers, comparisons, Bool and the operators. Every module has these without an import." )
        , ( "Bitwise", "Operations on the bits of an Int." )
        , ( "Bytes", "Data that is no text, as bytes." )
        , ( "Bytes.Decode", "Reads values out of bytes." )
        , ( "Bytes.Encode", "Writes values as bytes." )
        , ( "Char", "Letters, digits and other characters." )
        , ( "Debug", "Shows values while you write a program, and `todo` for what is not written yet." )
        , ( "File", "Files that a host lets someone choose. A program's own files are in FileSystem." )
        , ( "File.Download", "Gives a file to whoever uses a host's program." )
        , ( "File.Select", "Asks whoever uses a host's program to choose files." )
        , ( "Html", "The parts of a page: headings, text, lists, tables, forms." )
        , ( "Html.Attributes", "What a part of a page has: a class, a link, a value, a style." )
        , ( "Html.Events", "The messages that a part of a page gives, such as when someone presses it." )
        , ( "Html.Keyed", "Lists in a page whose items have names, so that they can move." )
        , ( "Html.Lazy", "Parts of a page that are made again only when what they show changes." )
        , ( "Json.Decode", "Reads JSON into values." )
        , ( "Json.Encode", "Writes values as JSON." )
        , ( "List", "Lists: map, filter, sort, fold and the like." )
        , ( "Maybe", "A value that may be missing." )
        , ( "Parser", "Reads text of any form into values, and says where it is wrong." )
        , ( "Parser.Advanced", "The same with your own types for what is wrong and where the parser was." )
        , ( "Platform", "Programs without a page, for a host to run." )
        , ( "Platform.Cmd", "Work that a hosted program asks for." )
        , ( "Platform.Sub", "Events that a hosted program listens to." )
        , ( "Process", "Waits, and runs tasks beside each other." )
        , ( "Random", "Random values of any kind." )
        , ( "Regex", "Finds, replaces and splits text with JavaScript's patterns." )
        , ( "Result", "A value, or what went wrong." )
        , ( "String", "Text: split, join, convert, trim and the like." )
        , ( "Task", "Work outside the program that may fail, one after the other." )
        , ( "Time", "The time now, time zones, days and months." )
        , ( "Tuple", "Pairs of values." )
        , ( "Url", "Takes a web address apart." )
        , ( "Url.Builder", "Makes a web address." )
        , ( "Url.Parser", "Turns the path of a web address into a value." )
        , ( "Url.Parser.Query", "Reads what comes after the ? of a web address." )
        , ( "Web", "A web server: routes, forms, pages and JSON." )
        , ( "Web.Path", "Paths that match requests and make links." )
        , ( "VirtualDom", "What Html is made of. A package of your own may need it." )
        ]


purpose : Page -> String
purpose page =
    Dict.get page.name purposes |> Maybe.withDefault (brief page.about)


padRight : Int -> String -> String
padRight width text =
    if String.length text < width then
        text ++ String.repeat (width - String.length text) " "

    else
        text


index : List Page -> List String
index foundPages =
    let
        width =
            wide (List.map .name foundPages)

        lines =
            foundPages
                |> List.map (\page -> trimRightBy isWhitespace (padRight width page.name ++ "  " ++ purpose page))
    in
    lines
        ++ [ ""
           , "dotelm docs MODULE        what a module has"
           , "dotelm docs MODULE.name   all about one of them"
           , "dotelm docs --search TEXT the names, types and descriptions with these words"
           ]


contents : Page -> List String
contents page =
    [ page.name ]
        ++ origin page
        ++ [ "" ]
        ++ (if page.about == "" then
                []

            else
                [ page.about, "" ]
           )
        ++ List.map lineOf page.entries


whole : Page -> Entry -> List String
whole page entry =
    (if isType entry then
        entry.written

     else
        page.name ++ "." ++ lineOf entry
    )
        :: (if entry.about == "" then
                []

            else
                [ "", entry.about ]
           )


ask : List Page -> String -> Result String (List String)
ask foundPages wanted =
    case List.filter (\page -> page.name == wanted) foundPages |> List.head of
        Just page ->
            Ok (contents page)

        Nothing ->
            let
                ( memberName, among, within ) =
                    resolveWithin foundPages wanted

                found =
                    namedEntries among memberName
            in
            if List.isEmpty found then
                Err (missingReason foundPages memberName wanted within)

            else
                found
                    |> List.map (\( page, entry ) -> whole page entry)
                    |> joinBlocks
                    |> Ok


resolveWithin : List Page -> String -> ( String, List Page, Maybe Page )
resolveWithin foundPages wanted =
    case List.filter (\page -> String.startsWith (page.name ++ ".") wanted) foundPages |> List.head of
        Just page ->
            ( String.dropLeft (String.length page.name + 1) wanted, [ page ], Just page )

        Nothing ->
            ( wanted, foundPages, Nothing )


namedEntries : List Page -> String -> List ( Page, Entry )
namedEntries foundPages wantedName =
    let
        isNamed entry =
            entry.name == wantedName || entry.name == "(" ++ wantedName ++ ")"

        inPage page =
            page.entries |> List.filter isNamed |> List.map (\entry -> ( page, entry ))
    in
    foundPages |> List.concatMap inPage


missingReason : List Page -> String -> String -> Maybe Page -> String
missingReason foundPages memberName wanted within =
    case within of
        Just page ->
            let
                names =
                    page.entries |> List.map .name |> String.join ", "
            in
            page.name ++ " has no " ++ memberName ++ ". It has: " ++ names ++ "."

        Nothing ->
            let
                modules =
                    List.map (\page -> String.split "." page.name) foundPages

                like =
                    Suggestions.forModule (String.split "." wanted) modules
            in
            "There is nothing called " ++ wanted ++ ". " ++ like


joinBlocks : List (List String) -> List String
joinBlocks blocks =
    case blocks of
        [] ->
            []

        first :: rest ->
            List.foldl (\block kept -> kept ++ ("" :: block)) first rest


most : Int
most =
    30


search : List Page -> String -> List String
search foundPages wanted =
    searchBy most foundPages wanted (String.contains "->" wanted)


searchType : List Page -> String -> List String
searchType foundPages wanted =
    searchBy most foundPages wanted True


searchBy : Int -> List Page -> String -> Bool -> List String
searchBy limit foundPages wanted isOfType =
    let
        found =
            searchInPages (searchWords wanted isOfType) isOfType foundPages
    in
    if List.isEmpty found then
        [ "Nothing has " ++ wanted ++ "." ]

    else
        List.take limit found
            ++ (if List.length found > limit then
                    [ "and " ++ String.fromInt (List.length found - limit) ++ " more" ]

                else
                    []
               )


searchWords : String -> Bool -> List String
searchWords wanted isOfType =
    if isOfType then
        [ oneLine wanted ]

    else
        wanted |> String.split " " |> List.filter (\word -> word /= "")


searchInPages : List String -> Bool -> List Page -> List String
searchInPages words isOfType foundPages =
    foundPages
        |> List.concatMap
            (\page ->
                page.entries
                    |> List.filterMap
                        (\entry ->
                            case searchPlace words isOfType page entry of
                                Just rank ->
                                    Just ( rank, searchShown page entry )

                                Nothing ->
                                    Nothing
                        )
            )
        |> List.sortBy Tuple.first
        |> List.map Tuple.second


searchPlace : List String -> Bool -> Page -> Entry -> Maybe Int
searchPlace words isOfType page entry =
    let
        name =
            page.name ++ "." ++ entry.name

        contains word text =
            String.contains (String.toLower word) (String.toLower text)

        hasAll text =
            List.all (\word -> contains word text) words
    in
    if hasAll name then
        Just 0

    else if hasAll (name ++ " " ++ oneLine entry.written) then
        Just 1

    else if isOfType then
        Nothing

    else if hasAll (name ++ " " ++ brief entry.about) then
        Just 2

    else if hasAll (name ++ " " ++ entry.written ++ " " ++ entry.about) then
        Just 3

    else
        Nothing


searchShown : Page -> Entry -> String
searchShown page entry =
    if isType entry then
        page.name ++ ": " ++ lineOf entry

    else
        page.name ++ "." ++ lineOf entry


allContents : List Page -> List String
allContents foundPages =
    foundPages |> List.map contents |> List.concatMap (\lines -> lines ++ [ "" ])


linesText : List String -> String
linesText lines =
    lines |> List.map (\line -> line ++ "\n") |> String.concat


answer : Catalog -> List Written -> List String -> List String -> Result (List String) String
answer catalog written options question =
    let
        foundPages =
            pages catalog written

        text =
            String.join " " question
    in
    if List.member "--search" options then
        Ok (linesText (search foundPages text))

    else if List.member "--type" options then
        Ok (linesText (searchType foundPages text))

    else if List.member "--all" options then
        Ok (linesText (allContents foundPages))

    else
        case question of
            [] ->
                Ok (linesText (index foundPages))

            _ ->
                ask foundPages text
                    |> Result.map linesText
                    |> Result.mapError (\reason -> [ reason ])
