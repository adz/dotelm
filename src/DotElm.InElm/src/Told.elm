module Told exposing (escaped, lines, mistakes, places, unescaped)

{-| Errors as text for the tool, which shows them to people and to editors. Each error is a line that starts with
`error`, and after it come lines that start with `related`. A tab stands between the fields.
-}

import Reports exposing (Diagnostic, Related)
import Syntax exposing (Range(..))


lines : List Diagnostic -> String
lines errors =
    errors |> List.concatMap one |> List.map (\fields -> String.join "\t" fields ++ "\n") |> String.concat


{-| What is wrong with the project as a whole, and so has no place in it. The mark tells it from trouble of the
compiler's own.
-}
mistakes : List String -> List String
mistakes texts =
    [ "mistake\t" ++ String.join "\n" texts ]


one : Diagnostic -> List (List String)
one error =
    ([ "error", escaped error.id, error.code, escaped error.path ]
        ++ places error.range
        ++ List.map escaped [ error.expected, error.found, error.hint ]
    )
        :: List.map beside error.related


beside : Related -> List String
beside { path, range, message } =
    [ "related", escaped path ] ++ places range ++ [ escaped message ]


places : Range -> List String
places (Range offset line column endOffset endLine endColumn) =
    [ offset, line, column, endOffset, endLine, endColumn ] |> List.map String.fromInt


{-| What an error quotes from a file can hold anything.
-}
escaped : String -> String
escaped text =
    text
        |> String.replace "\\" "\\\\"
        |> String.replace "\t" "\\t"
        |> String.replace "\n" "\\n"
        |> String.replace "\u{000D}" "\\r"


unescaped : String -> String
unescaped text =
    if String.contains "\\" text then
        text
            |> String.split "\\\\"
            |> List.map (String.replace "\\t" "\t" >> String.replace "\\n" "\n" >> String.replace "\\r" "\u{000D}")
            |> String.join "\\"

    else
        text
