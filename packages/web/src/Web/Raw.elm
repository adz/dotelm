foreign module Web.Raw exposing (serve, toString)

{-| What a server does outside Elm.
-}

import Html exposing (Html)
import Task exposing (Task)


{-| Answers each request with the function, all of them at once. It is given the method, the link as it was sent, the
headers with small letters in their names, and the body. It gives a status, headers and a body.
-}
serve :
    String
    -> Int
    -> (String -> String -> List ( String, String ) -> String -> Task Never ( Int, List ( String, String ), String ))
    -> Task String ()


toString : Html Never -> String
toString =
    pure "It writes Elm values, which never change, into a text"
