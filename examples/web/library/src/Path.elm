module Path exposing (Path, int, link, match, s, slash, string, top)

{-| Paths that both match requests and make links, so the two cannot disagree.

    customer : Path (Int -> a) a
    customer =
        s "customers" |> slash int

    Path.link customer 42 == "/customers/42"

-}

import Url


{-| A path that gives its parts to an `a`, and leaves a `b`.
-}
type Path a b
    = Path
        { match : a -> List String -> Maybe ( b, List String )
        , build : (List String -> b) -> a
        }


{-| The path with nothing in it.
-}
top : Path a a
top =
    Path
        { match = \value segments -> Just ( value, segments )
        , build = \done -> done []
        }


{-| One fixed segment.
-}
s : String -> Path a a
s text =
    Path
        { match =
            \value segments ->
                case segments of
                    first :: rest ->
                        if first == text then
                            Just ( value, rest )

                        else
                            Nothing

                    [] ->
                        Nothing
        , build = \done -> done [ text ]
        }


int : Path (Int -> a) a
int =
    segment String.toInt String.fromInt


{-| A segment of any text, except an empty one.
-}
string : Path (String -> a) a
string =
    segment
        (\text ->
            if text == "" then
                Nothing

            else
                Just text
        )
        identity


segment : (String -> Maybe part) -> (part -> String) -> Path (part -> a) a
segment read write =
    Path
        { match =
            \value segments ->
                case segments of
                    first :: rest ->
                        read first |> Maybe.map (\part -> ( value part, rest ))

                    [] ->
                        Nothing
        , build = \done part -> done [ write part ]
        }


{-| Adds a second path after the first: `s "customers" |> slash int`.
-}
slash : Path b c -> Path a b -> Path a c
slash (Path second) (Path first) =
    Path
        { match =
            \value segments ->
                first.match value segments
                    |> Maybe.andThen (\( next, rest ) -> second.match next rest)
        , build = \done -> first.build (\before -> second.build (\after -> done (before ++ after)))
        }


{-| The link to a path, once it has all its parts. One that still misses a part is a function, not a `String`.
-}
link : Path a String -> a
link (Path path) =
    path.build (\segments -> "/" ++ String.join "/" (List.map Url.percentEncode segments))


{-| What the parts of a whole path give, if it matches. A slash at the end is part of no path.
-}
match : Path a b -> a -> String -> Maybe b
match (Path path) value text =
    segmentsOf text
        |> Maybe.andThen (path.match value)
        |> Maybe.andThen
            (\( result, rest ) ->
                if List.isEmpty rest then
                    Just result

                else
                    Nothing
            )


segmentsOf : String -> Maybe (List String)
segmentsOf text =
    case String.split "/" text of
        [ "" ] ->
            Nothing

        [ "", "" ] ->
            Just []

        "" :: segments ->
            List.foldr (\part -> Maybe.map2 (::) (Url.percentDecode part)) (Just []) segments

        _ ->
            Nothing
