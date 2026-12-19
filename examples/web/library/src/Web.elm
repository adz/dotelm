module Web exposing (Form, Problem, Response, Route, WebApp, field, get, notFound, page, post, problem, redirect, serve)

{-| Routes, answers and the server. Everything but the server itself is Elm.
-}

import Dict exposing (Dict)
import Html exposing (Html)
import Path exposing (Path)
import Server
import Task exposing (Task)


type alias WebApp =
    Server.WebApp


type Response
    = Response Int (List ( String, String )) String


{-| What went wrong, for whoever runs the server. Visitors only see that something did.
-}
type Problem
    = Problem String
    | NotFound


type Form
    = Form (Dict String String)


type Route
    = Route String (Form -> String -> Maybe (Task Problem Response))


problem : String -> Problem
problem =
    Problem


notFound : Problem
notFound =
    NotFound


{-| A path and what answers it. The handler takes exactly what the path gives.
-}
get : Path a (Task Problem Response) -> a -> Route
get path handler =
    Route "GET" (\_ -> Path.match path handler)


post : Path a (Task Problem Response) -> (Form -> a) -> Route
post path handler =
    Route "POST" (\form -> Path.match path (handler form))


field : String -> Form -> String
field name (Form fields) =
    Dict.get name fields |> Maybe.withDefault ""


page : String -> List Html -> Response
page title body =
    Response 200 [ ( "content-type", "text/html; charset=utf-8" ) ] (Html.toString title body)


redirect : String -> Response
redirect link =
    Response 303 [ ( "location", link ) ] ""


serve : List Route -> WebApp
serve routes =
    Server.serve
        (\method path fields ->
            answer routes method path (Form (Dict.fromList fields))
                |> Task.map (\(Response status headers body) -> ( status, headers, body ))
        )


{-| The first route that fits answers.
-}
answer : List Route -> String -> String -> Form -> Task Never Response
answer routes method path form =
    case routes of
        [] ->
            Task.succeed missing

        (Route wanted run) :: rest ->
            if wanted /= method then
                answer rest method path form

            else
                case run form path of
                    Nothing ->
                        answer rest method path form

                    Just task ->
                        task |> Task.onError (failed >> Task.succeed)


failed : Problem -> Response
failed found =
    case found of
        NotFound ->
            missing

        Problem _ ->
            withStatus 500 (page "Error" [ Html.h1 "Something went wrong" ])


missing : Response
missing =
    withStatus 404 (page "Not found" [ Html.h1 "Not found" ])


withStatus : Int -> Response -> Response
withStatus status (Response _ headers body) =
    Response status headers body
