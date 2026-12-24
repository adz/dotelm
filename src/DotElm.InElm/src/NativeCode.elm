module NativeCode exposing (Function, Statement(..), function, prototype)

{-| The small part of C that programs are written in, and how it is put into text. Expressions are texts.
-}


{-| `Labelled` is a place that `goto` can reach, with what is done there. `Forever` starts over until something
returns.
-}
type Statement
    = Line String
    | Choice String (List Statement) (List Statement)
    | Labelled String (List Statement)
    | Forever (List Statement)


{-| Every value takes one word, so all parameters and results have the same type.
-}
type alias Function =
    { name : String, parameters : List String, body : List Statement }


heading : Function -> String
heading { name, parameters } =
    "static V "
        ++ name
        ++ "("
        ++ (if List.isEmpty parameters then
                "void"

            else
                parameters |> List.map (\parameter -> "V " ++ parameter) |> String.join ", "
           )
        ++ ")"


prototype : Function -> String
prototype written =
    heading written ++ ";\n"


function : Function -> List String
function written =
    (heading written ++ " {\n") :: block written.body [ "}\n" ]


{-| The lines of some statements, before the lines that come after them.
-}
block : List Statement -> List String -> List String
block statements rest =
    statements |> List.foldr lines rest


lines : Statement -> List String -> List String
lines statement rest =
    case statement of
        Line text ->
            text :: ";\n" :: rest

        Choice condition yes [] ->
            "if (" :: condition :: ") {\n" :: block yes ("}\n" :: rest)

        Choice condition yes no ->
            "if (" :: condition :: ") {\n" :: block yes ("} else {\n" :: block no ("}\n" :: rest))

        Labelled name inside ->
            name :: ": {\n" :: block inside ("}\n" :: rest)

        Forever inside ->
            "for (;;) {\n" :: block inside ("}\n" :: rest)
