module Layout exposing (laidOut)

{-| Elm in the one standard layout, which is that of elm-format. What was on one line stays on one line, and what was
divided over lines gets a line for each part.
-}

import Box exposing (Box, indent, isOne, one, prefix, row, stack, suffix)
import Dict
import Documentation exposing (documentText, documented)
import ForeignSyntax
import LeadingBar
import Lexing exposing (Comment(..), CommentKind(..))
import Parsing
import Set
import Syntax exposing (..)


{-| `comments` has those of the part that is being laid out.
-}
type alias Source =
    { text : String, comments : List Comment, hasLongTexts : Bool }


laidOut : String -> Parsing.Report -> String
laidOut written report =
    let
        source =
            { text = written, comments = [], hasLongTexts = String.contains "\"\"\"" written }

        header =
            report.header
                |> Maybe.map
                    (headerBox
                        (introduction |> Maybe.map (commentText source >> documented) |> Maybe.withDefault [])
                        { source | comments = report.comments |> splitAt headerEnd [] |> Tuple.first |> List.reverse }
                    )
                |> Maybe.withDefault []

        bodyStart =
            report.declarations |> List.head |> Maybe.map startOf

        firstBodyPart =
            List.minimum (List.map startOf report.imports ++ List.map startOf report.foreignImports)
                |> Maybe.map Just
                |> Maybe.withDefault bodyStart

        importEnd =
            List.maximum (List.map endOf report.imports ++ List.map endOf report.foreignImports)

        headerEnd =
            report.header |> Maybe.map endOf |> Maybe.withDefault 0

        ( beforeHeader, _ ) =
            report.comments |> splitAt (report.header |> Maybe.map startOf |> Maybe.withDefault 0) []

        introduction =
            report.comments
                |> List.filter
                    (\comment ->
                        (commentStart comment >= headerEnd)
                            && isDocument comment
                            && (firstBodyPart
                                    |> Maybe.map (\start -> commentStart comment < start)
                                    |> Maybe.withDefault True
                               )
                    )
                |> List.head

        afterIntroduction =
            introduction
                |> Maybe.map commentEnd
                |> Maybe.withDefault headerEnd
                |> max (importEnd |> Maybe.withDefault 0)

        entries =
            topEntries source
                (report.comments |> List.filter (\comment -> commentStart comment >= afterIntroduction))
                report.declarations
                []

        elmImports =
            report.imports
                |> List.sortBy (\(At _ (Import (At _ name) _ _)) -> name)
                |> togetherByName
                |> List.map (importBox source)

        imports =
            elmImports ++ List.map (contentOf >> ForeignSyntax.importText >> one) report.foreignImports

        beforeBody =
            case ( entries, imports ) of
                ( ( LooseComment, _ ) :: _, [] ) ->
                    1

                ( ( LooseComment, _ ) :: _, _ ) ->
                    3

                _ ->
                    2

        beforeImports =
            report.comments
                |> List.filter
                    (\comment ->
                        (commentStart comment >= headerEnd)
                            && (commentStart comment < (importEnd |> Maybe.withDefault 0))
                            && (Just comment /= introduction)
                    )
                |> List.map (commentBox source)

        parts =
            [ beforeHeader |> List.reverse |> List.map (commentBox source)
            , if List.isEmpty beforeHeader then
                []

              else
                [ Box.blank, Box.blank ]
            , header
            , introduction |> Maybe.map (\comment -> Box.blank :: [ commentBox source comment ]) |> Maybe.withDefault []
            , if List.isEmpty beforeImports then
                []

              else
                Box.blank :: beforeImports
            , if List.isEmpty imports then
                []

              else
                Box.blank :: imports
            , if List.isEmpty entries then
                []

              else
                List.repeat beforeBody Box.blank ++ spaced 2 entries
            ]
                |> List.concat
    in
    case parts of
        first :: rest ->
            Box.text (stack first rest) ++ "\n"

        [] ->
            ""


{-| The declarations and the comments between them, in the order of the source. Both lists are in that order too, so
each is walked through once.
-}
topEntries : Source -> List Comment -> List (Located Declaration) -> List ( Entry, Box ) -> List ( Entry, Box )
topEntries source comments declarations found =
    let
        loose comment =
            ( kindOf comment, commentBox source comment )
    in
    case declarations of
        [] ->
            List.reverse ((comments |> List.reverse |> List.map loose) ++ found)

        declaration :: rest ->
            let
                ( rules, otherDeclarations ) =
                    rest |> List.partition (\item -> startOf item < endOf declaration)

                ( before, others ) =
                    comments |> splitAt (startOf declaration) []

                ( inside, after ) =
                    withEnding declaration (others |> splitAt (endOf declaration) [])
            in
            topEntries source
                after
                otherDeclarations
                (declarationEntry { source | comments = List.reverse inside } rules declaration
                    :: List.map loose before
                    ++ found
                )


{-| A comment after the last case of a type, on the same line, belongs to that case.
-}
withEnding : Located Declaration -> ( List Comment, List Comment ) -> ( List Comment, List Comment )
withEnding declaration ( inside, after ) =
    case ( contentOf declaration, after ) of
        ( CustomType _ _ _, comment :: rest ) ->
            if isLineComment comment && commentLine comment == lastLine declaration then
                ( comment :: inside, rest )

            else
                ( inside, after )

        _ ->
            ( inside, after )


{-| The comments before this place, the last first, and the others.
-}
splitAt : Int -> List Comment -> List Comment -> ( List Comment, List Comment )
splitAt place before comments =
    case comments of
        comment :: rest ->
            if commentStart comment < place then
                splitAt place (comment :: before) rest

            else
                ( before, comments )

        [] ->
            ( before, [] )



-- PLACES


startOf : Located a -> Int
startOf (At (Range from _ _ _ _ _) _) =
    from


endOf : Located a -> Int
endOf (At (Range _ _ _ to _ _) _) =
    to


firstLine : Located a -> Int
firstLine (At (Range _ line _ _ _ _) _) =
    line


lastLine : Located a -> Int
lastLine (At (Range _ _ _ _ line _) _) =
    line


{-| Whether it has a new line, apart from those in texts with three quotes.
-}
isDivided : Source -> Located a -> Bool
isDivided source found =
    (firstLine found /= lastLine found)
        && (not source.hasLongTexts || hasLineOutside (String.split "\"\"\"" (sliceOf source found)))


hasLineOutside : List String -> Bool
hasLineOutside parts =
    case parts of
        outside :: _ :: rest ->
            String.contains "\n" outside || hasLineOutside rest

        [ outside ] ->
            String.contains "\n" outside

        [] ->
            False


{-| Whether each part begins on the line where the part before it ends.
-}
isInOneLine : Located a -> List (Located a) -> Bool
isInOneLine first rest =
    case rest of
        next :: others ->
            lastLine first == firstLine next && isInOneLine next others

        [] ->
            True


contentOf : Located a -> a
contentOf (At _ found) =
    found


sliceOf : Source -> Located a -> String
sliceOf source found =
    String.slice (startOf found) (endOf found) source.text


{-| Whether it has round brackets of its own. The tree leaves them out, but its place begins with them. A part that
begins with another part has brackets only when that part begins later.
-}
isBracketed : Source -> Located a -> Maybe Int -> Bool
isBracketed source found first =
    (String.slice (startOf found) (startOf found + 1) source.text == "(")
        && (first |> Maybe.map (\start -> start > startOf found) |> Maybe.withDefault True)



-- COMMENTS


commentStart : Comment -> Int
commentStart (Comment _ _ from _ _ _ _ _) =
    from


commentEnd : Comment -> Int
commentEnd (Comment _ _ _ _ _ to _ _) =
    to


isDocument : Comment -> Bool
isDocument (Comment kind _ _ _ _ _ _ _) =
    kind == DocumentationComment


commentBox : Source -> Comment -> Box
commentBox source comment =
    if isDocument comment then
        Box.comment (documentText (commentText source comment))

    else
        Box.comment (commentText source comment)


commentText : Source -> Comment -> String
commentText source comment =
    String.slice (commentStart comment) (commentEnd comment) source.text
        |> String.split "\n"
        |> List.map String.trimRight
        |> String.join "\n"


within : Source -> Int -> Int -> List Comment
within source from to =
    source.comments |> List.filter (\comment -> commentStart comment >= from && commentStart comment < to)


{-| Comments before something: beside it when that fits on one line, and else on lines of their own.
-}
below : Source -> List Comment -> Box -> Box
below source comments box =
    case comments |> List.map (commentBox source) of
        [] ->
            box

        (first :: rest) as boxes ->
            case ( List.any isLineComment comments, allOne (boxes ++ [ box ]) ) of
                ( False, Just texts ) ->
                    one (String.join " " texts)

                _ ->
                    stack first (rest ++ [ box ])


{-| Comments before the body of something, always on lines of their own.
-}
above : Source -> List Comment -> Box -> Box
above source comments box =
    stacked ((comments |> List.map (commentBox source)) ++ [ box ])


isLineComment : Comment -> Bool
isLineComment (Comment kind _ _ _ _ _ _ _) =
    kind == LineComment


commentLine : Comment -> Int
commentLine (Comment _ _ _ line _ _ _ _) =
    line


{-| The comments before and after a sign, such as the comma between two items.
-}
aroundSign : Source -> String -> Int -> Int -> ( List Comment, List Comment )
aroundSign source sign from to =
    let
        go start before rest =
            case rest of
                [] ->
                    ( List.reverse before, [] )

                comment :: others ->
                    if String.contains sign (String.slice start (commentStart comment) source.text) then
                        ( List.reverse before, rest )

                    else
                        go (commentEnd comment) (comment :: before) others
    in
    go from [] (within source from to)



-- WHAT STANDS UNDER EACH OTHER


type Entry
    = LooseComment
    | Document
    | Fixity
    | Named (Maybe String)


kindOf : Comment -> Entry
kindOf comment =
    if isDocument comment then
        Document

    else
        LooseComment


{-| How many empty lines come between two parts, where `usual` is the number between two definitions.
-}
between : Int -> Entry -> Entry -> Int
between usual before after =
    case ( before, after ) of
        ( LooseComment, LooseComment ) ->
            0

        ( _, LooseComment ) ->
            if usual == 1 then
                1

            else
                usual + 1

        ( LooseComment, _ ) ->
            if usual == 1 then
                0

            else
                usual

        ( Document, _ ) ->
            0

        ( Fixity, Fixity ) ->
            0

        ( Named (Just name), Named (Just other) ) ->
            if name == other then
                0

            else
                usual

        _ ->
            usual


spaced : Int -> List ( Entry, Box ) -> List Box
spaced usual entries =
    case entries of
        ( kind, box ) :: ((( next, _ ) :: _) as rest) ->
            box :: List.repeat (between usual kind next) Box.blank ++ spaced usual rest

        [ ( _, box ) ] ->
            [ box ]

        [] ->
            []



-- THE HEADER AND THE IMPORTS


headerBox : List (List String) -> Source -> Located Header -> List Box
headerBox groups source ((At _ (Header kind name exposing_)) as whole) =
    let
        start =
            case kind of
                Ordinary ->
                    "module "

                Port ->
                    "port module "

                Foreign ->
                    "foreign module "

                Effect _ ->
                    "effect module "

        first =
            start ++ dotted name ++ " exposing"

        ( list, isOnLines ) =
            exposedInGroups source groups exposing_
    in
    if isOnLines then
        [ stack (one first) [ indent list ] ]

    else
        [ prefix (first ++ " ") list ]


{-| What a module exposes, in the order of its documentation, with a line for each group; and whether it is on lines of
its own.
-}
exposedInGroups : Source -> List (List String) -> Located Exposing -> ( Box, Bool )
exposedInGroups source groups found =
    case contentOf found of
        ExposeAll ->
            ( one "(..)", False )

        Explicit items ->
            let
                ( amongItems, after ) =
                    within source (startOf found) (endOf found)
                        |> List.partition (\comment -> commentStart comment < lastEnd 0 items)

                known =
                    items |> List.map (\item -> ( exposedName item, item )) |> Dict.fromList

                inDocuments =
                    groups
                        |> List.map (List.filterMap (\name -> Dict.get name known))
                        |> List.filter (not << List.isEmpty)

                listed =
                    inDocuments |> List.concatMap (List.map exposedName) |> Set.fromList

                others =
                    known
                        |> Dict.filter (\name _ -> not (Set.member name listed))
                        |> Dict.values
                        |> inOrder

                lists =
                    if List.isEmpty inDocuments && isDivided source found then
                        others |> List.map List.singleton

                    else
                        inDocuments ++ [ others ] |> List.filter (not << List.isEmpty)

                boxes =
                    lists |> List.map (List.map exposedText >> String.join ", " >> one)
            in
            if not (List.isEmpty amongItems) || (List.isEmpty inDocuments && not (List.isEmpty after)) then
                ( exposed source found, isDivided source found )

            else if List.length lists > 1 || not (List.isEmpty after) then
                ( signed source "( " ", " (plain boxes)
                    ++ List.map (commentBox source) after
                    ++ [ one ")" ]
                    |> stacked
                , True
                )

            else
                ( row [ "(", lists |> List.concat |> List.map exposedText |> String.join ", ", ")" ], False )


exposedName : Located Exposed -> String
exposedName item =
    case contentOf item of
        ExposedValue name ->
            contentOf name

        ExposedType name _ ->
            contentOf name

        ExposedOperator name ->
            "(" ++ contentOf name ++ ")"


{-| Operators, then types, then values.
-}
inOrder : List (Located Exposed) -> List (Located Exposed)
inOrder items =
    let
        place item =
            case contentOf item of
                ExposedOperator name ->
                    ( 1, contentOf name )

                ExposedType name _ ->
                    ( 2, contentOf name )

                ExposedValue name ->
                    ( 3, contentOf name )
    in
    items |> List.sortBy place


dotted : QualifiedName -> String
dotted name =
    String.join "." (contentOf name)


exposed : Source -> Located Exposing -> Box
exposed source found =
    case contentOf found of
        ExposeAll ->
            one "(..)"

        Explicit items ->
            let
                sorted =
                    if List.isEmpty (within source (startOf found) (endOf found)) then
                        items
                            |> List.map (\item -> ( exposedName item, item ))
                            |> Dict.fromList
                            |> Dict.values
                            |> inOrder

                    else
                        items
            in
            if isDivided source found then
                sorted
                    |> partsIn source "," found (exposedText >> one)
                    |> underItems source
                    |> grouped source "(" ")" True

            else
                row [ "(", sorted |> List.map exposedText |> String.join ", ", ")" ]


exposedText : Located Exposed -> String
exposedText item =
    case contentOf item of
        ExposedValue name ->
            contentOf name

        ExposedType name isOpen ->
            if isOpen then
                contentOf name ++ "(..)"

            else
                contentOf name

        ExposedOperator name ->
            "(" ++ contentOf name ++ ")"


withoutZeros : String -> String
withoutZeros digits =
    if String.startsWith "0" digits then
        withoutZeros (String.dropLeft 1 digits)

    else
        digits


{-| Imports of one module become one, when only their lists of names differ.
-}
togetherByName : List (Located Import) -> List (Located Import)
togetherByName imports =
    case imports of
        first :: second :: rest ->
            case together (contentOf first) (contentOf second) of
                Just (Import name alias names) ->
                    togetherByName (withContent (Import name alias names) first :: rest)

                Nothing ->
                    first :: togetherByName (second :: rest)

        _ ->
            imports


together : Import -> Import -> Maybe Import
together (Import name alias names) (Import other otherAlias others) =
    let
        isSame =
            (contentOf name == contentOf other)
                && (otherAlias == Nothing || Maybe.map contentOf alias == Maybe.map contentOf otherAlias)
    in
    case ( isSame, names, others ) of
        ( True, Just (At range (Explicit items)), Just (At _ (Explicit more)) ) ->
            Just (Import name alias (Just (At range (Explicit (items ++ more)))))

        ( True, Just (At _ (Explicit _)), Nothing ) ->
            Just (Import name alias names)

        _ ->
            Nothing


withContent : a -> Located b -> Located a
withContent content (At range _) =
    At range content


importBox : Source -> Located Import -> Box
importBox source (At _ (Import name alias exposing_)) =
    let
        first =
            "import "
                ++ dotted name
                ++ (alias
                        |> Maybe.map contentOf
                        |> Maybe.andThen
                            (\as_ ->
                                if as_ == dotted name then
                                    Nothing

                                else
                                    Just (" as " ++ as_)
                            )
                        |> Maybe.withDefault ""
                   )
    in
    case exposing_ of
        Nothing ->
            one first

        Just found ->
            if isDivided source found then
                stack (one first) [ indent (stack (one "exposing") [ indent (exposed source found) ]) ]

            else
                prefix (first ++ " exposing ") (exposed source found)



-- PARTS WITH BRACKETS AND COMMAS


{-| An item with the comments around it: those before its comma, and one on the same line after it.
-}
type alias Part =
    { before : List Comment, box : Box, ending : Maybe Comment }


type alias Parts =
    { parts : List Part, after : List Comment }


{-| With each comment under the item before it, as in tuples and in the cases of a type.
-}
underItems : Source -> Parts -> Parts
underItems source found =
    let
        under part following =
            { part | box = besideAfter source following (ended source part), ending = Nothing }

        go parts =
            case parts of
                part :: ((next :: _) as rest) ->
                    under part next.before :: go rest

                [ part ] ->
                    [ under part found.after ]

                [] ->
                    []
    in
    if List.isEmpty found.after && List.all (\part -> List.isEmpty part.before) found.parts then
        found

    else
        { parts = go found.parts |> List.map (\part -> { part | before = [] }), after = [] }


plain : List Box -> Parts
plain boxes =
    { parts = boxes |> List.map (\box -> { before = [], box = box, ending = Nothing }), after = [] }


{-| The items between two places, with the sign that divides them.
-}
partsOf : Source -> String -> Int -> Int -> (Located a -> Box) -> List (Located a) -> Parts
partsOf source sign from to toBox items =
    if List.isEmpty (within source from to) then
        plain (items |> List.map toBox)

    else
        let
            ending item comments =
                case comments of
                    first :: rest ->
                        if isLineComment first && commentLine first == lastLine item then
                            ( Just first, rest )

                        else
                            ( Nothing, comments )

                    [] ->
                        ( Nothing, [] )

            go before after rest found =
                case rest of
                    [] ->
                        { parts = List.reverse found, after = before ++ after }

                    item :: others ->
                        let
                            ( next, following ) =
                                case others of
                                    other :: _ ->
                                        aroundSign source sign (endOf item) (startOf other)

                                    [] ->
                                        ( within source (endOf item) to, [] )

                            ( own, left ) =
                                ending item next
                        in
                        go left
                            following
                            others
                            ({ before = before, box = below source after (toBox item), ending = own } :: found)
        in
        go [] (within source from (items |> List.head |> Maybe.map startOf |> Maybe.withDefault to)) items []


ended : Source -> Part -> Box
ended source part =
    case part.ending of
        Just comment ->
            suffix (" " ++ commentText source comment) part.box

        Nothing ->
            part.box


{-| Each on a line of its own, with the sign before it.
-}
signed : Source -> String -> String -> Parts -> List Box
signed source first other found =
    (found.parts
        |> List.indexedMap
            (\index part ->
                apart source part.before
                    ++ [ prefix
                            (if index == 0 then
                                first

                             else
                                other
                            )
                            (ended source part)
                       ]
            )
        |> List.concat
    )
        ++ apart source found.after


apart : Source -> List Comment -> List Box
apart source comments =
    if List.isEmpty comments then
        []

    else
        Box.blank :: List.map (commentBox source) comments


stacked : List Box -> Box
stacked boxes =
    case boxes of
        first :: rest ->
            stack first rest

        [] ->
            one ""


grouped : Source -> String -> String -> Bool -> Parts -> Box
grouped source open close isForced found =
    let
        hasComments =
            not (List.isEmpty found.after)
                || List.any (\part -> part.ending /= Nothing || not (List.isEmpty part.before)) found.parts
    in
    case ( isForced || hasComments, allOne (found.parts |> List.map .box) ) of
        ( False, Just [] ) ->
            one (open ++ close)

        ( False, Just texts ) ->
            row [ open, " ", String.join ", " texts, " ", close ]

        _ ->
            if List.isEmpty found.parts then
                if hasComments then
                    stack (prefix open (stacked (found.after |> List.map (commentBox source)))) [ one close ]

                else
                    one (open ++ close)

            else
                stacked (signed source (open ++ " ") ", " found ++ [ one close ])


allOne : List Box -> Maybe (List String)
allOne boxes =
    boxes
        |> List.foldr
            (\box found -> found |> Maybe.andThen (\texts -> isOne box |> Maybe.map (\written -> written :: texts)))
            (Just [])


{-| Next to each other, or each of the others further in on a line of its own.
-}
spacedOrIndented : Bool -> Box -> List Box -> Box
spacedOrIndented isForced first rest =
    case ( isForced, allOne (first :: rest) ) of
        ( False, Just texts ) ->
            one (String.join " " texts)

        _ ->
            stack first (List.map indent rest)


{-| Items with the comments that stand before each.
-}
commented : Source -> Int -> (Located a -> Box) -> List (Located a) -> List Box
commented source from toBox items =
    if List.isEmpty source.comments then
        items |> List.map toBox

    else
        case items of
            [] ->
                []

            item :: rest ->
                below source (within source from (startOf item)) (toBox item)
                    :: commented source (endOf item) toBox rest



-- TYPES


type Around
    = Alone
    | InFunction
    | InApplication


typeBox : Source -> Around -> Located TypeSyntax -> Box
typeBox source around found =
    case contentOf found of
        TypeVariable name ->
            one (contentOf name)

        TypeName name ->
            one (dotted name)

        UnitType ->
            one "()"

        TypeApplication function arguments ->
            spacedOrIndented (isDivided source found)
                (typeBox source InApplication function)
                (arguments |> commented source (endOf function) (typeBox source InApplication))
                |> bracketedWhen (around == InApplication)

        FunctionType _ _ ->
            functionParts source found
                |> partsIn source "->" found (typeBox source InFunction)
                |> functionBox source (isDivided source found)
                |> bracketedWhen (around /= Alone)

        TupleType items ->
            items
                |> partsIn source "," found (typeBox source Alone)
                |> underItems source
                |> grouped source "(" ")" (isDivided source found)

        RecordType base fields ->
            let
                field item =
                    case contentOf item of
                        TypeField name kind ->
                            pair ":"
                                (isDivided source item)
                                (contentOf name)
                                (below source (within source (endOf name) (startOf kind)) (typeBox source Alone kind))
            in
            recordBox source found base field fields


functionBox : Source -> Bool -> Parts -> Box
functionBox source isForced found =
    let
        after part =
            (part.before |> List.map (commentBox source))
                ++ [ if isOne part.box == Nothing then
                        stack (one "->") [ indent part.box ]

                     else
                        prefix "-> " (ended source part)
                   ]
    in
    case ( isForced, allOne (found.parts |> List.map .box) ) of
        ( False, Just texts ) ->
            one (String.join " -> " texts)

        _ ->
            case found.parts of
                first :: rest ->
                    stack (ended source first) (rest |> List.concatMap after)

                [] ->
                    one ""


partsIn : Source -> String -> Located whole -> (Located a -> Box) -> List (Located a) -> Parts
partsIn source sign whole toBox items =
    partsOf source sign (startOf whole) (endOf whole) toBox items


{-| `a -> b -> c` as its parts. A function in brackets is one part.
-}
functionParts : Source -> Located TypeSyntax -> List (Located TypeSyntax)
functionParts source found =
    case contentOf found of
        FunctionType argument result ->
            case contentOf result of
                FunctionType first _ ->
                    if isBracketed source result (Just (startOf first)) then
                        [ argument, result ]

                    else
                        argument :: functionParts source result

                _ ->
                    [ argument, result ]

        _ ->
            [ found ]


{-| Brackets round something that would be read differently without them.
-}
bracketedWhen : Bool -> Box -> Box
bracketedWhen isNeeded box =
    if isNeeded then
        inBrackets box

    else
        box


inBrackets : Box -> Box
inBrackets box =
    case isOne box of
        Just written ->
            row [ "(", written, ")" ]

        Nothing ->
            stack (prefix "(" box) [ one ")" ]


{-| `name = value` or `name : type`, with the value below when it has several lines.
-}
pair : String -> Bool -> String -> Box -> Box
pair sign isForced name value =
    case ( isForced, isOne value ) of
        ( False, Just written ) ->
            row [ name, " ", sign, " ", written ]

        _ ->
            stack (row [ name, " ", sign ]) [ indent value ]


recordBox : Source -> Located whole -> Maybe Name -> (Located field -> Box) -> List (Located field) -> Box
recordBox source found base toBox fields =
    case base of
        Nothing ->
            fields |> partsIn source "," found toBox |> grouped source "{" "}" (isDivided source found)

        Just name ->
            let
                items =
                    partsOf source "," (endOf name) (endOf found) toBox fields
            in
            case ( isDivided source found, allOne (items.parts |> List.map .box) ) of
                ( False, Just texts ) ->
                    row [ "{ ", contentOf name, " | ", String.join ", " texts, " }" ]

                _ ->
                    (signed source "| " ", " items |> List.map indent)
                        ++ [ one "}" ]
                        |> stack (row [ "{ ", contentOf name ])



-- PATTERNS


patternBox : Source -> Bool -> Located Pattern -> Box
patternBox source isInside found =
    let
        items patterns =
            patterns |> List.map (patternBox source False) |> plain
    in
    case contentOf found of
        VariablePattern name ->
            one (contentOf name)

        WildcardPattern ->
            one "_"

        NumberPattern _ ->
            one (sliceWithoutBrackets source found)

        StringPattern _ ->
            one (sliceWithoutBrackets source found)

        CharacterPattern _ ->
            one (sliceWithoutBrackets source found)

        ConstructorPattern name arguments ->
            spacedOrIndented False (one (dotted name)) (arguments |> List.map (patternBox source True))
                |> bracketedWhen (isInside && not (List.isEmpty arguments))

        UnitPattern ->
            one "()"

        TuplePattern patterns ->
            grouped source "(" ")" (isDivided source found) (items patterns)

        ListPattern patterns ->
            grouped source "[" "]" (isDivided source found) (items patterns)

        RecordPattern names ->
            grouped source "{" "}" False (names |> List.map (contentOf >> one) |> plain)

        ConsPattern first rest ->
            consParts source found
                |> List.map (patternBox source True)
                |> (\parts ->
                        case allOne parts of
                            Just texts ->
                                one (String.join " :: " texts)

                            Nothing ->
                                patternBox source False rest
                                    |> prefix ":: "
                                    |> List.singleton
                                    |> spacedOrIndented True (patternBox source True first)
                   )
                |> bracketedWhen isInside

        AliasPattern pattern name ->
            suffix (" as " ++ contentOf name) (patternBox source (needsBrackets pattern) pattern)
                |> bracketedWhen isInside


needsBrackets : Located Pattern -> Bool
needsBrackets pattern =
    case contentOf pattern of
        ConsPattern _ _ ->
            True

        AliasPattern _ _ ->
            True

        ConstructorPattern _ (_ :: _) ->
            True

        _ ->
            False


consParts : Source -> Located Pattern -> List (Located Pattern)
consParts source found =
    case contentOf found of
        ConsPattern first rest ->
            case contentOf rest of
                ConsPattern next _ ->
                    if isBracketed source rest (Just (startOf next)) then
                        [ first, rest ]

                    else
                        first :: consParts source rest

                _ ->
                    [ first, rest ]

        _ ->
            [ found ]


{-| A literal as it was written.
-}
sliceWithoutBrackets : Source -> Located a -> String
sliceWithoutBrackets source found =
    withoutBrackets (sliceOf source found)


withoutBrackets : String -> String
withoutBrackets written =
    if String.startsWith "(" written && String.endsWith ")" written then
        withoutBrackets (written |> String.dropLeft 1 |> String.dropRight 1 |> String.trim)

    else if String.contains "\\r" written then
        written
            |> String.split "\\\\"
            |> List.map (String.replace "\\r" "\\u{000D}")
            |> String.join "\\\\"
            |> visible

    else
        visible written


{-| Characters that nobody can see are written as their numbers.
-}
visible : String -> String
visible written =
    if String.any isInvisible written then
        written
            |> String.toList
            |> List.map
                (\letter ->
                    if isInvisible letter then
                        "\\u{" ++ String.padLeft 4 '0' (hexadecimal (Char.toCode letter)) ++ "}"

                    else
                        String.fromChar letter
                )
            |> String.concat

    else
        written


isInvisible : Char -> Bool
isInvisible letter =
    let
        code =
            Char.toCode letter

        isIn ( from, to ) =
            code >= from && code <= to
    in
    (code >= 0x7F && List.any isIn invisible) || (code < 0x20 && code /= 0x0A)


{-| Control and format characters, and separators of lines.
-}
invisible : List ( Int, Int )
invisible =
    [ ( 0x7F, 0xA0 )
    , ( 0xAD, 0xAD )
    , ( 0x0600, 0x0605 )
    , ( 0x061C, 0x061C )
    , ( 0x06DD, 0x06DD )
    , ( 0x070F, 0x070F )
    , ( 0x0890, 0x0891 )
    , ( 0x08E2, 0x08E2 )
    , ( 0x180E, 0x180E )
    , ( 0x200B, 0x200F )
    , ( 0x2028, 0x202E )
    , ( 0x2060, 0x206F )
    , ( 0xE000, 0xF8FF )
    , ( 0xFEFF, 0xFEFF )
    , ( 0xFFF0, 0xFFFB )
    , ( 0x000110BD, 0x000110BD )
    , ( 0x000110CD, 0x000110CD )
    , ( 0x00013430, 0x0001343F )
    , ( 0x000E0000, 0x0010FFFF )
    ]


hexadecimal : Int -> String
hexadecimal number =
    let
        digit =
            String.slice (modBy 16 number) (modBy 16 number + 1) "0123456789ABCDEF"
    in
    if number < 16 then
        digit

    else
        hexadecimal (number // 16) ++ digit


{-| Hexadecimal digits are capitals, and there are 2, 4, 8 or 16 of them.
-}
numberText : String -> String
numberText written =
    if String.startsWith "0x" written then
        let
            digits =
                written |> String.dropLeft 2 |> String.toUpper |> withoutZeros

            count =
                String.length digits

            width =
                [ 2, 4, 8, 16 ] |> List.filter (\size -> size >= count) |> List.head |> Maybe.withDefault count
        in
        "0x" ++ String.padLeft width '0' digits

    else
        written



-- EXPRESSIONS


{-| Where an expression stands, which decides whether it needs brackets.
-}
type Place
    = Free
    | Operand
    | Argument


expressionBox : Source -> Located Expression -> Box
expressionBox source found =
    placedBox source Free found


placedBox : Source -> Place -> Located Expression -> Box
placedBox source place found =
    if List.isEmpty source.comments || String.slice (startOf found) (startOf found + 1) source.text /= "(" then
        bareExpression source found |> bracketedWhen (isMixedUp place found)

    else
        case justInside source found of
            ( [], [], _ ) ->
                bareExpression source found |> bracketedWhen (isMixedUp place found)

            ( before, after, others ) ->
                if hasOwnBrackets source found then
                    bareExpression { source | comments = others } found
                        |> below source before
                        |> besideAfter source after
                        |> inBrackets

                else
                    bareExpression source found |> bracketedWhen (isMixedUp place found)


{-| Whether it would be read differently here without brackets.
-}
isMixedUp : Place -> Located Expression -> Bool
isMixedUp place found =
    case contentOf found of
        OperatorChain _ _ ->
            place /= Free

        Lambda _ _ ->
            place /= Free

        IfExpression _ _ _ ->
            place /= Free

        LetExpression _ _ ->
            place /= Free

        CaseExpression _ _ ->
            place /= Free

        DoExpression _ _ ->
            place /= Free

        Application _ _ ->
            place == Argument

        _ ->
            False


besideAfter : Source -> List Comment -> Box -> Box
besideAfter source after box =
    if List.any isLineComment after then
        stack box (after |> List.map (commentBox source))

    else
        spacedOrStacked box (after |> List.map (commentBox source))


{-| The comments directly after the opening bracket, those directly before the closing one, and the others.
-}
justInside : Source -> Located a -> ( List Comment, List Comment, List Comment )
justInside source found =
    let
        isOnly signs from to =
            String.slice from to source.text |> String.all (\letter -> List.member letter signs)

        first from before rest =
            case rest of
                comment :: others ->
                    if isOnly [ '(', ' ', '\n' ] from (commentStart comment) then
                        first (commentEnd comment) (comment :: before) others

                    else
                        ( List.reverse before, rest )

                [] ->
                    ( List.reverse before, [] )

        last to after rest =
            case rest of
                comment :: others ->
                    if isOnly [ ')', ' ', '\n' ] (commentEnd comment) to then
                        last (commentStart comment) (comment :: after) others

                    else
                        ( after, List.reverse rest )

                [] ->
                    ( after, [] )

        ( opening, inner ) =
            first (startOf found) [] (within source (startOf found) (endOf found))

        ( closing, middle ) =
            last (endOf found) [] (List.reverse inner)
    in
    ( opening, closing, middle )


{-| Whether it has round brackets that are not part of it, as in a tuple.
-}
hasOwnBrackets : Source -> Located Expression -> Bool
hasOwnBrackets source found =
    case contentOf found of
        UnitExpression ->
            False

        TupleExpression _ ->
            False

        OperatorFunction _ ->
            False

        FieldAccess record _ ->
            isBracketed source found (Just (startOf record))

        Application function _ ->
            isBracketed source found (Just (startOf function))

        OperatorChain left _ ->
            isBracketed source found (Just (startOf left))

        _ ->
            isBracketed source found Nothing


bareExpression : Source -> Located Expression -> Box
bareExpression source found =
    let
        items =
            partsIn source "," found (expressionBox source)
    in
    case contentOf found of
        Reference name ->
            one (dotted name)

        NumberLiteral _ ->
            one (numberText (sliceWithoutBrackets source found))

        StringLiteral _ ->
            one (sliceWithoutBrackets source found)

        TextWith _ ->
            one (sliceWithoutBrackets source found)

        CharacterLiteral _ ->
            one (sliceWithoutBrackets source found)

        UnitExpression ->
            one "()"

        TupleExpression parts ->
            grouped source "(" ")" (isDivided source found) (underItems source (items parts))

        ListExpression parts ->
            grouped source "[" "]" (isDivided source found) (items parts)

        RecordExpression fields ->
            recordBox source found Nothing (fieldBox source) fields

        RecordUpdate name fields ->
            recordBox source found (Just name) (fieldBox source) fields

        FieldAccess record name ->
            suffix ("." ++ contentOf name) (placedBox source Argument record)

        Accessor name ->
            one ("." ++ contentOf name)

        OperatorFunction name ->
            one ("(" ++ contentOf name ++ ")")

        Application function arguments ->
            applicationBox source function arguments

        OperatorChain left operations ->
            chainBox source found left operations

        Negation inner ->
            prefix "-" (placedBox source Argument inner)

        IfExpression condition yes no ->
            conditionalBox source found condition yes no

        Lambda parameters body ->
            lambdaBox source found parameters body

        LetExpression declarations body ->
            letBox source found declarations body

        CaseExpression value branches ->
            caseBox source found value branches

        DoExpression steps last ->
            stack (one "do") [ indent (stepsBox source found steps last) ]


fieldBox : Source -> Located RecordField -> Box
fieldBox source found =
    case contentOf found of
        RecordField name value ->
            let
                box =
                    withComments source (endOf name) value
            in
            pair "=" (isDivided source found) (contentOf name) box


{-| An expression with the comments between this place and it.
-}
withComments : Source -> Int -> Located Expression -> Box
withComments source from found =
    if List.isEmpty source.comments then
        expressionBox source found

    else
        above source (within source from (startOf found)) (expressionBox source found)


applicationBox : Source -> Located Expression -> List (Located Expression) -> Box
applicationBox source function arguments =
    let
        first =
            placedBox source Argument function

        rest =
            arguments |> commented source (endOf function) (placedBox source Argument)

        isOnOneLine =
            isInOneLine function arguments

        startsOnFirst =
            arguments
                |> List.head
                |> Maybe.map (\argument -> firstLine argument == lastLine function)
                |> Maybe.withDefault True
    in
    case ( isOnOneLine, allOne (first :: rest) ) of
        ( True, Just texts ) ->
            one (String.join " " texts)

        _ ->
            case ( startsOnFirst, isOne first, rest ) of
                ( True, Just name, argument :: others ) ->
                    case isOne argument of
                        Just written ->
                            stack (row [ name, " ", written ]) (List.map indent others)

                        Nothing ->
                            stack first (List.map indent rest)

                _ ->
                    stack first (List.map indent rest)


{-| An operator before what comes after it. A long one, such as a name in a parser, stands above.
-}
operatorBefore : String -> Box -> Box
operatorBefore operator next =
    case isOne next of
        Just written ->
            row [ operator, " ", written ]

        Nothing ->
            if String.length operator < 4 then
                prefix (operator ++ " ") next

            else
                stack (one operator) [ indent next ]


chainBox : Source -> Located Expression -> Located Expression -> List Operation -> Box
chainBox source whole left operations =
    let
        isForced =
            not (isInOneLine left (operations |> List.map (\(Operation _ right) -> right)))

        operandBox before isLast right =
            below source
                (within source (endOf before) (startOf right))
                (placedBox source
                    (if isLast && contentOf before == "<|" && not (isBracketed source right Nothing) then
                        Free

                     else
                        Operand
                    )
                    right
                )

        joined start found =
            spacedOrIndented isForced start (List.reverse found)

        go start found end rest =
            case rest of
                [] ->
                    joined start found

                (Operation operator right) :: others ->
                    let
                        comments =
                            within source end (startOf operator)

                        next =
                            operandBox operator (List.isEmpty others) right
                    in
                    if contentOf operator == "<|" then
                        spacedOrIndented isForced
                            ((comments |> List.map (commentBox source))
                                ++ [ one "<|" ]
                                |> spacedOrStacked (joined start found)
                            )
                            [ go next [] (endOf right) others ]

                    else
                        go start
                            (below source comments (operatorBefore (contentOf operator) next) :: found)
                            (endOf right)
                            others
    in
    go (placedBox source Operand left) [] (endOf left) operations


spacedOrStacked : Box -> List Box -> Box
spacedOrStacked first rest =
    case allOne (first :: rest) of
        Just texts ->
            one (String.join " " texts)

        Nothing ->
            stack first rest


conditionalBox : Source -> Located Expression -> Located Expression -> Located Expression -> Located Expression -> Box
conditionalBox source whole condition yes no =
    let
        asked word start test accepted =
            let
                after =
                    aroundSign source "then" (endOf test) (startOf accepted)
                        |> Tuple.first
                        |> List.map (commentBox source)
            in
            questioned word
                "then"
                ((word == "if" && firstLine test /= firstLine start) || not (List.isEmpty after))
                (stack (withComments source (startOf start) test) after)

        branches word start test accepted refused =
            let
                ( beforeElse, afterElse ) =
                    aroundSign source "else" (endOf accepted) (startOf refused)

                afterThen =
                    aroundSign source "then" (endOf test) (startOf accepted) |> Tuple.second
            in
            asked word start test accepted
                ++ [ indent
                        (beforeElse
                            |> List.map (commentBox source)
                            |> stack (above source afterThen (expressionBox source accepted))
                        )
                   , Box.blank
                   ]
                ++ (case ( contentOf refused, isBracketed source refused Nothing, afterElse ) of
                        ( IfExpression next then_ else_, False, [] ) ->
                            branches "else if" refused next then_ else_

                        ( IfExpression next then_ else_, False, comments ) ->
                            if firstLine next /= firstLine refused then
                                one "else"
                                    :: List.map (commentBox source) comments
                                    ++ branches "if" refused next then_ else_

                            else
                                [ one "else", indent (above source comments (expressionBox source refused)) ]

                        _ ->
                            [ one "else", indent (above source afterElse (expressionBox source refused)) ]
                   )
    in
    stacked (branches "if" whole condition yes no)


{-| `case value of` and `if value then`, on one line or with the value on lines of its own.
-}
questioned : String -> String -> Bool -> Box -> List Box
questioned word end isForced box =
    case ( isForced, isOne box ) of
        ( False, Just written ) ->
            [ row [ word, " ", written, " ", end ] ]

        _ ->
            [ one word, indent box, one end ]


lambdaBox : Source -> Located Expression -> List (Located Pattern) -> Located Expression -> Box
lambdaBox source found parameters body =
    let
        head =
            parameters |> List.map (patternBox source True) |> allOne |> Maybe.withDefault []

        lastParameter =
            parameters |> List.reverse |> List.head |> Maybe.map endOf |> Maybe.withDefault (startOf found)

        inner =
            withComments source lastParameter body

        isForced =
            parameters |> List.any (\parameter -> firstLine parameter /= firstLine body)
    in
    case ( isForced || isDivided source body, isOne inner ) of
        ( False, Just written ) ->
            row [ "\\", String.join " " head, " -> ", written ]

        _ ->
            stack (row [ "\\", String.join " " head, " ->" ]) [ indent inner ]


letBox : Source -> Located Expression -> List (Located Declaration) -> Located Expression -> Box
letBox source found declarations body =
    let
        ( beforeIn, afterIn ) =
            aroundSign source "in" (lastEnd (startOf found) declarations) (startOf body)
    in
    stack (one "let")
        [ indent (declarationsBox source (startOf found) declarations beforeIn)
        , one "in"
        , above source afterIn (expressionBox source body)
        ]


lastEnd : Int -> List (Located a) -> Int
lastEnd start items =
    items |> List.reverse |> List.head |> Maybe.map endOf |> Maybe.withDefault start


declarationsBox : Source -> Int -> List (Located Declaration) -> List Comment -> Box
declarationsBox source from declarations after =
    let
        loose =
            List.map (\comment -> ( LooseComment, commentBox source comment ))

        entries start rest =
            case rest of
                [] ->
                    loose after

                item :: others ->
                    loose (within source start (startOf item))
                        ++ (declarationEntry { source | comments = within source (startOf item) (endOf item) } [] item
                                :: entries (endOf item) others
                           )
    in
    stacked (spaced 1 (entries from declarations))


caseBox : Source -> Located Expression -> Located Expression -> List (Located CaseBranch) -> Box
caseBox source found value branches =
    let
        ( beforeOf, afterOf ) =
            branches
                |> List.head
                |> Maybe.map startOf
                |> Maybe.withDefault (endOf value)
                |> aroundSign source "of" (endOf value)

        subject =
            stack (withComments source (startOf found) value) (beforeOf |> List.map (commentBox source))

        branch start item =
            case contentOf item of
                CaseBranch pattern body ->
                    above source
                        (within source start (startOf item))
                        (stack
                            (suffix " ->" (patternBox source False pattern))
                            [ indent (withComments source (endOf pattern) body) ]
                        )

        all start rest =
            case rest of
                [] ->
                    []

                [ item ] ->
                    [ indent (branch start item) ]

                item :: others ->
                    indent (branch start item) :: Box.blank :: all (endOf item) others

        firstBranch =
            afterOf |> List.head |> Maybe.map commentStart |> Maybe.withDefault (endOf value)
    in
    stacked (questioned "case" "of" (firstLine value /= firstLine found) subject ++ all firstBranch branches)


stepsBox : Source -> Located Expression -> List (Located DoStep) -> Located Expression -> Box
stepsBox source found steps last =
    let
        step item =
            case contentOf item of
                NamedStep pattern value ->
                    let
                        isBelow =
                            isDivided source item && firstLine value /= lastLine pattern
                    in
                    case ( isBelow, isOne (expressionBox source value) ) of
                        ( False, Just written ) ->
                            suffix (" <- " ++ written) (patternBox source False pattern)

                        _ ->
                            stack
                                (suffix " <-" (patternBox source False pattern))
                                [ indent (withComments source (endOf pattern) value) ]

                PlainStep value ->
                    expressionBox source value

                LetStep declarations ->
                    stack (one "let") [ indent (declarationsBox source (startOf item) declarations []) ]

        end =
            steps |> List.reverse |> List.head |> Maybe.map endOf |> Maybe.withDefault (startOf found)
    in
    case (steps |> commented source (startOf found) step) ++ [ withComments source end last ] of
        first :: rest ->
            stack first rest

        [] ->
            one ""



-- DECLARATIONS


{-| With the rules that are inside a type.
-}
declarationEntry : Source -> List (Located Declaration) -> Located Declaration -> ( Entry, Box )
declarationEntry source rules found =
    let
        valueOf head conditions body =
            stack (suffix " =" (headBox source head))
                ((conditions |> List.map (conditionBox source >> indent))
                    ++ [ indent (withComments source (endOfHead head conditions) body) ]
                )
    in
    case contentOf found of
        ValueDeclaration head body ->
            ( Named (nameOf head), valueOf head [] body )

        ConditionedValue head conditions body ->
            ( Named (nameOf head), valueOf head conditions body )

        ForeignValue name lines ->
            ( Named (Just (contentOf name))
            , stack (one (contentOf name ++ " ="))
                (lines |> commented source (endOf name) (contentOf >> ForeignSyntax.lineText >> one) |> List.map indent)
            )

        InvariantDeclaration _ pattern body ->
            ( Named Nothing
            , spacedOrIndented (firstLine body /= firstLine found)
                (suffix " ->" (prefix "invariant " (patternBox source True pattern)))
                [ expressionBox source body ]
            )

        Deriving _ modules ->
            ( Named Nothing, one ("deriving " ++ String.join ", " (List.map contentOf modules)) )

        TypeAnnotation name kind ->
            ( Named (Just (contentOf name)), annotationBox source found (contentOf name) kind )

        TypeAlias name parameters kind ->
            ( Named Nothing
            , stack (row [ "type alias ", nameWith name parameters, " =" ])
                (ruleBoxes source (startOf found) rules
                    ++ [ indent
                            (below source
                                (within source (endOfRules (startOf found) rules) (startOf kind))
                                (typeBox source Alone kind)
                            )
                       ]
                )
            )

        CustomType name parameters constructors ->
            let
                nameEnd =
                    lastEnd (endOf name) parameters

                shown =
                    nameWith name parameters
            in
            ( Named Nothing
            , if List.isEmpty rules && not (hasLeadingBar source nameEnd constructors) then
                customTypeBox source found shown nameEnd constructors

              else
                barredTypeBox source found shown ( nameEnd, rules ) constructors
            )

        PortDeclaration name kind ->
            ( Named Nothing, annotationBox source found ("port " ++ contentOf name) kind )

        InfixDeclaration _ _ _ _ ->
            ( Fixity, one (sliceOf source found) )


hasLeadingBar : Source -> Int -> List (Located Constructor) -> Bool
hasLeadingBar source nameEnd constructors =
    case constructors of
        first :: _ ->
            LeadingBar.find source.text (within source nameEnd (startOf first)) nameEnd (startOf first) /= Nothing

        [] ->
            False


ruleBoxes : Source -> Int -> List (Located Declaration) -> List Box
ruleBoxes source from rules =
    rules |> commented source from (declarationEntry source [] >> Tuple.second) |> List.map indent


endOfRules : Int -> List (Located Declaration) -> Int
endOfRules from rules =
    rules |> List.reverse |> List.head |> Maybe.map endOf |> Maybe.withDefault from


endOfHead : BindingHead -> List (Located Condition) -> Int
endOfHead head conditions =
    case ( List.reverse conditions, head ) of
        ( last :: _, _ ) ->
            endOf last

        ( [], Syntax.Named name parameters ) ->
            parameters |> List.reverse |> List.head |> Maybe.map endOf |> Maybe.withDefault (endOf name)

        ( [], Destructuring pattern ) ->
            endOf pattern


nameOf : BindingHead -> Maybe String
nameOf head =
    case head of
        Syntax.Named name _ ->
            Just (contentOf name)

        Destructuring _ ->
            Nothing


nameWith : Name -> List Name -> String
nameWith name parameters =
    (name :: parameters) |> List.map contentOf |> String.join " "


headBox : Source -> BindingHead -> Box
headBox source head =
    case head of
        Syntax.Named name parameters ->
            spacedOrIndented False (one (contentOf name)) (parameters |> List.map (patternBox source True))

        Destructuring pattern ->
            patternBox source True pattern


conditionBox : Source -> Located Condition -> Box
conditionBox source found =
    let
        asked word body =
            spacedOrIndented (firstLine body /= firstLine found) (one word) [ expressionBox source body ]
    in
    case contentOf found of
        Condition Requires body ->
            asked "requires" body

        Condition Ensures body ->
            asked "ensures" body

        Needs names ->
            row [ "needs ", names |> List.map contentOf |> String.join ", " ]

        Returns pattern ->
            prefix "returns " (patternBox source True pattern)

        Naming declarations ->
            stack (one "let") [ indent (declarationsBox source (startOf found) declarations []) ]


annotationBox : Source -> Located Declaration -> String -> Located TypeSyntax -> Box
annotationBox source found name kind =
    pair ":" False name (below source (within source (startOf found) (startOf kind)) (typeBox source Alone kind))


customTypeBox : Source -> Located Declaration -> String -> Int -> List (Located Constructor) -> Box
customTypeBox source found name nameEnd constructors =
    let
        ( before, _ ) =
            constructors
                |> List.head
                |> Maybe.map startOf
                |> Maybe.withDefault (endOf found)
                |> aroundSign source "=" nameEnd

        start =
            before |> List.reverse |> List.head |> Maybe.map commentEnd |> Maybe.withDefault nameEnd

        items =
            constructors
                |> partsOf source "|" start (endOfCases source found) (constructorBox source)
                |> underItems source
                |> signed source "= " "| "
    in
    if List.isEmpty constructors then
        one ("type " ++ name)

    else if List.isEmpty before then
        stack (one ("type " ++ name)) (items |> List.map indent)

    else
        stack (one "type") ((one name :: List.map (commentBox source) before ++ items) |> List.map indent)


{-| The rules, and then the cases with a `|` before each. A comment stays above the case that it was written above.
-}
barredTypeBox :
    Source
    -> Located Declaration
    -> String
    -> ( Int, List (Located Declaration) )
    -> List (Located Constructor)
    -> Box
barredTypeBox source found name ( nameEnd, rules ) constructors =
    let
        from =
            endOfRules nameEnd rules

        first =
            constructors |> List.head |> Maybe.map startOf |> Maybe.withDefault from

        cases =
            constructors |> partsOf source "|" first (endOfCases source found) (constructorBox source)

        caseBoxes part =
            List.map (commentBox source) part.before ++ [ prefix "| " (ended source part) ]
    in
    stack (one ("type " ++ name ++ " ="))
        (ruleBoxes source nameEnd rules
            ++ List.map indent
                (List.map (commentBox source) (within source from first)
                    ++ List.concatMap caseBoxes cases.parts
                    ++ List.map (commentBox source) cases.after
                )
        )


constructorBox : Source -> Located Constructor -> Box
constructorBox source found =
    case contentOf found of
        Constructor title arguments ->
            arguments
                |> commented source (endOf title) (typeBox source InApplication)
                |> spacedOrIndented False (one (contentOf title))


{-| A comment after the last case, on the same line, belongs to it.
-}
endOfCases : Source -> Located Declaration -> Int
endOfCases source found =
    source.comments
        |> List.reverse
        |> List.head
        |> Maybe.map commentEnd
        |> Maybe.withDefault 0
        |> max (endOf found)
