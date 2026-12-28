module Box exposing (Box, blank, comment, indent, isOne, lines, one, prefix, row, stack, suffix, text)

{-| Lines of text that are put inside each other. The place of a line is known only when everything around it is,
because an indentation goes to the next column that is a multiple of four.
-}


{-| The spaces and indentations before a line, the outermost first. The other lines of a text with quotes stay where
they were, and count as one with the line before them. Those of a comment stay too, but divide what they are in.
-}
type Line
    = Line (List Pad) String
    | OfText String
    | OfComment String
    | Blank


type Pad
    = Spaces Int
    | Indent


{-| Never without a line.
-}
type alias Box =
    ( Line, List Line )


{-| Code on one line, or a text with quotes on several.
-}
one : String -> Box
one written =
    kept OfText written


comment : String -> Box
comment written =
    kept OfComment written


kept : (String -> Line) -> String -> Box
kept toLine written =
    case String.split "\n" written of
        first :: rest ->
            ( Line [] first, rest |> List.map toLine )

        [] ->
            ( Line [] written, [] )


blank : Box
blank =
    ( Blank, [] )


isOne : Box -> Maybe String
isOne ( first, rest ) =
    case first of
        Line [] written ->
            rest
                |> List.foldl
                    (\line found ->
                        case ( line, found ) of
                            ( OfText more, Just texts ) ->
                                Just (more :: texts)

                            _ ->
                                Nothing
                    )
                    (Just [ written ])
                |> Maybe.map (List.reverse >> String.join "\n")

        _ ->
            Nothing


lines : Box -> List Line
lines ( first, rest ) =
    first :: rest


stack : Box -> List Box -> Box
stack ( first, rest ) below =
    ( first, rest ++ List.concatMap lines below )


padded : Pad -> Line -> Line
padded pad line =
    case line of
        Line pads written ->
            Line (pad :: pads) written

        _ ->
            line


indent : Box -> Box
indent ( first, rest ) =
    ( padded Indent first, rest |> List.map (padded Indent) )


{-| Puts a text before the first line, and as many spaces before the others.
-}
prefix : String -> Box -> Box
prefix before ( first, rest ) =
    let
        joined =
            case first of
                Line pads written ->
                    Line [] (before ++ spacesOf (String.length before) pads ++ written)

                _ ->
                    Line [] (String.trimRight before)
    in
    ( joined, rest |> List.map (padded (Spaces (String.length before))) )


suffix : String -> Box -> Box
suffix after ( first, rest ) =
    let
        ended line =
            case line of
                Line pads written ->
                    Line pads (written ++ after)

                OfText written ->
                    OfText (written ++ after)

                OfComment written ->
                    OfComment (written ++ after)

                Blank ->
                    Line [] after
    in
    case List.reverse rest of
        last :: before ->
            ( first, List.reverse (ended last :: before) )

        [] ->
            ( ended first, [] )


row : List String -> Box
row parts =
    one (String.concat parts)


column : Int -> List Pad -> Int
column from pads =
    case pads of
        [] ->
            from

        (Spaces count) :: rest ->
            column (from + count) rest

        Indent :: rest ->
            column ((from // 4 + 1) * 4) rest


spacesOf : Int -> List Pad -> String
spacesOf from pads =
    String.repeat (column from pads - from) " "


text : Box -> String
text box =
    let
        written line =
            case line of
                Line _ "" ->
                    ""

                Line pads found ->
                    spacesOf 0 pads ++ found

                OfText found ->
                    found

                OfComment found ->
                    found

                Blank ->
                    ""
    in
    lines box |> List.map written |> String.join "\n"
