foreign module Server exposing (WebApp, serve)

import Task exposing (Task)


type WebApp


{-| Answers every request with the function: method, path and form fields in; status, headers and body out.
-}
serve : (String -> String -> List ( String, String ) -> Task Never ( Int, List ( String, String ), String )) -> WebApp
serve =
    pure
