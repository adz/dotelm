module Documentation exposing (documentText, documented)

{-| Comments that document a module or a definition.
-}


{-| Documentation with empty lines round its headings and its `@docs` lines. Its other text stays as it was written.
-}
documentText : String -> String
documentText written =
    let
        go lines before isInCode found =
            case lines of
                [] ->
                    List.reverse found

                line :: rest ->
                    let
                        kind =
                            if isInCode then
                                Prose

                            else
                                lineKind line

                        isFence =
                            String.startsWith "```" (String.trimLeft line)
                    in
                    case kind of
                        Empty ->
                            go rest before isInCode (line :: found)

                        _ ->
                            go rest kind (xor isInCode isFence) (line :: emptyLines before kind found)

        startsBeside =
            written |> String.lines |> List.head |> Maybe.withDefault "" |> String.dropLeft 3 |> String.trim |> (/=) ""

        content =
            written
                |> String.dropLeft 3
                |> String.dropRight 2
                |> String.trimRight
                |> String.split "\n"
                |> dropBlank
                |> List.reverse
                |> dropBlank
                |> List.reverse

        made =
            case content of
                first :: rest ->
                    if isBlock first && not startsBeside then
                        "" :: go content Empty False []

                    else
                        go (String.trimLeft first :: rest |> List.map docsLine) Empty False []

                [] ->
                    []

        isLong =
            List.member "" made || List.any (\line -> lineKind line /= Prose) made
    in
    case made of
        [] ->
            "{-| -}"

        first :: _ ->
            String.concat
                [ if first == "" then
                    "{-|\n"

                  else
                    "{-| "
                , String.join "\n" made
                , if isLong then
                    "\n\n-}"

                  else
                    "\n-}"
                ]


{-| Code, a list or a quotation, which would be read as ordinary text beside the start of the comment.
-}
isBlock : String -> Bool
isBlock line =
    [ "  ", "- ", "* ", "+ ", "1.", "```", ">", "|" ] |> List.any (\start -> String.startsWith start line)


dropBlank : List String -> List String
dropBlank lines =
    case lines of
        line :: rest ->
            if String.trim line == "" then
                dropBlank rest

            else
                lines

        [] ->
            []


dropEmpty : List String -> List String
dropEmpty lines =
    case lines of
        "" :: rest ->
            dropEmpty rest

        _ ->
            lines


{-| The names of a `@docs` line, with one space after each comma.
-}
docsLine : String -> String
docsLine line =
    if String.startsWith "@docs" line then
        line
            |> String.dropLeft 5
            |> String.split ","
            |> List.map String.trim
            |> List.filter ((/=) "")
            |> String.join ", "
            |> (++) "@docs "

    else
        line


type LineKind
    = Empty
    | Heading
    | DocsLine
    | Prose


lineKind : String -> LineKind
lineKind line =
    if line == "" then
        Empty

    else if String.startsWith "@docs" line then
        DocsLine

    else if String.startsWith "#" line && String.startsWith " " (String.replace "#" "" line) then
        Heading

    else
        Prose


{-| The lines so far, the last first, with as many empty ones as belong between these two kinds.
-}
emptyLines : LineKind -> LineKind -> List String -> List String
emptyLines before kind found =
    let
        exactly count =
            List.repeat count "" ++ dropEmpty found
    in
    case ( before, kind ) of
        ( _, Heading ) ->
            exactly 2

        ( Heading, _ ) ->
            exactly 1

        ( DocsLine, DocsLine ) ->
            if List.head found == Just "" then
                exactly 1

            else
                found

        ( DocsLine, _ ) ->
            exactly 1

        ( Empty, DocsLine ) ->
            exactly 1

        ( _, DocsLine ) ->
            exactly 1

        _ ->
            found


{-| The names after each `@docs` of an introduction.
-}
documented : String -> List (List String)
documented introduction =
    let
        names line =
            line |> String.split "," |> List.map String.trim |> List.filter (\name -> name /= "" && name /= "-}")

        go lines isOpen found =
            case ( lines, found ) of
                ( [], _ ) ->
                    List.reverse found

                ( line :: rest, _ ) ->
                    let
                        trimmed =
                            String.trim line

                        written =
                            trimmed |> String.replace "{-|" "" |> String.trim
                    in
                    if String.startsWith "@docs" written then
                        go rest (String.endsWith "," trimmed) (names (String.dropLeft 5 written) :: found)

                    else if isOpen then
                        case found of
                            last :: others ->
                                go rest (String.endsWith "," trimmed) ((last ++ names trimmed) :: others)

                            [] ->
                                go rest False found

                    else
                        go rest False found
    in
    go (String.split "\n" introduction) False []
