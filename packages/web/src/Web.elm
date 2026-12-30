module Web exposing
    ( Route, get, post, put, delete, serve
    , Request, field, query, header, body, json
    , Answer, page, pageWith, text, encode, redirect, refused, notFound, problem, withStatus, withHeader
    )

{-| A web server: what it answers to which request.

    import Html
    import Html.Attributes
    import Task exposing (Task)
    import Web
    import Web.Path as Path exposing (Path)

    main : Task String ()
    main =
        Web.serve "127.0.0.1"
            8080
            [ Web.get Path.top start
            , Web.get greeting greet
            ]

    greeting : Path (String -> a) a
    greeting =
        Path.s "hello" |> Path.slash Path.string

    start : Web.Request -> Task Web.Answer Web.Answer
    start _ =
        Web.page "Start" [ Html.a [ Html.Attributes.href (Path.link greeting "Ada") ] [ Html.text "Hello" ] ]
            |> Task.succeed

    greet : Web.Request -> String -> Task Web.Answer Web.Answer
    greet _ name =
        Web.page "Hello" [ Html.h1 [] [ Html.text $"Hello {name}" ] ]
            |> Task.succeed

A handler is given the request and the parts of the path. It is a task that gives an answer, and what it fails with is
an answer too. So work that can go wrong says there what the visitor gets:

    Orders.find id
        |> Task.mapError Web.problem
        |> Task.map (\order -> Web.page order.name [ view order ])


# Routes

@docs Route, get, post, put, delete, serve


# Requests

@docs Request, field, query, header, body, json


# Answers

@docs Answer, page, pageWith, text, encode, redirect, refused, notFound, problem, withStatus, withHeader

-}

import Html exposing (Html)
import Html.Attributes
import Json.Decode
import Json.Encode
import Task exposing (Task)
import Terminal
import Url
import Web.Path as Path exposing (Path)
import Web.Raw


{-| A method and a path, and what answers them.
-}
type Route
    = Route String (Request -> String -> Maybe (() -> Task Answer Answer))


{-| What someone asked.
-}
type Request
    = Request
        { method : String
        , path : String
        , query : List ( String, String )
        , headers : List ( String, String )
        , body : String
        }


{-| What someone gets for it.
-}
type Answer
    = Answer
        { status : Int
        , headers : List ( String, String )
        , body : String
        , problem : Maybe String
        }



-- ROUTES


{-| For pages and everything else that only shows something.
-}
get : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
get =
    route "GET"


{-| For forms and everything else that changes something.
-}
post : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
post =
    route "POST"


{-| -}
put : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
put =
    route "PUT"


{-| -}
delete : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
delete =
    route "DELETE"


route : String -> Path parts (Task Answer Answer) -> (Request -> parts) -> Route
route method path handler =
    Route method (\request asked -> Path.matchLater path (\() -> handler request) asked)


{-| Answers requests at an address and a port until the program is stopped. The first route that fits counts.

At `127.0.0.1` only this computer can ask, and at `0.0.0.0` others can too. It speaks HTTP: put a server that speaks
HTTPS, such as Caddy or nginx, before it when others can reach it.

  - A request that another website made a browser send is refused when it could change something. So a form needs no
    token against that.
  - A request with more than a million bytes is refused too.
  - A fault in a handler gives status 500 and is written to the error output, and the other requests go on.

-}
serve : String -> Int -> List Route -> Task String ()
serve address number routes =
    needs Terminal, Web
    Web.Raw.serve address
        number
        (\method target headers content ->
            requestOf method target headers content
                |> answer routes
                |> Task.andThen (told (method ++ " " ++ target))
        )


{-| Writes what went wrong to the error output, and gives the answer in its parts.
-}
told : String -> Answer -> Task Never ( Int, List ( String, String ), String )
told asked (Answer given) =
    let
        parts : ( Int, List ( String, String ), String )
        parts =
            ( given.status, given.headers, given.body )
    in
    case given.problem of
        Nothing ->
            Task.succeed parts

        Just what ->
            Terminal.writeError (asked ++ ": " ++ what ++ "\n")
                |> Task.map (\_ -> parts)
                |> Task.onError (\_ -> Task.succeed parts)


requestOf : String -> String -> List ( String, String ) -> String -> Request
requestOf method target headers content =
    let
        parts : List String
        parts =
            String.split "?" target
    in
    Request
        { method = method
        , path = parts |> List.head |> Maybe.withDefault ""
        , query = parts |> List.drop 1 |> String.join "?" |> pairs
        , headers = headers
        , body = content
        }


answer : List Route -> Request -> Task Never Answer
answer routes ((Request { method }) as request) =
    if changes method && isFromElsewhere request then
        refused 403 "This request came from another website." |> Task.succeed

    else
        case routes |> List.filterMap (fits request) of
            [] ->
                Task.succeed notFound

            fitting ->
                fitting
                    |> List.filter (\( wanted, _ ) -> wanted == method || (wanted == "GET" && method == "HEAD"))
                    |> List.head
                    |> Maybe.map (\( _, work ) -> work () |> Task.onError Task.succeed)
                    |> Maybe.withDefault (Task.succeed (wrongMethod (List.map Tuple.first fitting)))


{-| The work of a route comes back as a function, so that only the route that answers does any.
-}
fits : Request -> Route -> Maybe ( String, () -> Task Answer Answer )
fits ((Request { path }) as request) (Route method run) =
    run request path |> Maybe.map (Tuple.pair method)


wrongMethod : List String -> Answer
wrongMethod allowed =
    refused 405 "This cannot be done here." |> withHeader "allow" (String.join ", " allowed)


changes : String -> Bool
changes method =
    not (List.member method [ "GET", "HEAD", "OPTIONS" ])


{-| Browsers say where a request came from. One that says nothing about it is no browser, or a very old one.
-}
isFromElsewhere : Request -> Bool
isFromElsewhere request =
    case ( header "sec-fetch-site" request, header "origin" request ) of
        ( Just site, _ ) ->
            site /= "same-origin" && site /= "none"

        ( Nothing, Just origin ) ->
            Just (origin |> String.split "://" |> List.drop 1 |> String.join "://") /= header "host" request

        ( Nothing, Nothing ) ->
            False



-- REQUESTS


{-| What was filled in under this name in a form. An empty field gives `Just ""`.
-}
field : String -> Request -> Maybe String
field name (Request request) =
    if request |> .headers |> first "content-type" |> Maybe.map isForm |> Maybe.withDefault False then
        pairs request.body |> first name

    else
        Nothing


isForm : String -> Bool
isForm kind =
    kind |> String.toLower |> String.startsWith "application/x-www-form-urlencoded"


{-| What the link says after `?`: `query "page" request` is `Just "2"` for `/orders?page=2`.
-}
query : String -> Request -> Maybe String
query name (Request request) =
    first name request.query


{-| A header, whatever the size of the letters in its name.
-}
header : String -> Request -> Maybe String
header name (Request { headers }) =
    first (String.toLower name) headers


{-| The whole text that was sent.
-}
body : Request -> String
body (Request request) =
    request.body


{-| Reads what was sent as JSON. When it is something else, the answer says what is wrong with it, with status 400.

    Web.json Orders.decoder request
        |> Task.andThen (Orders.place >> Task.mapError Web.problem)

-}
json : Json.Decode.Decoder value -> Request -> Task Answer value
json decoder request =
    case Json.Decode.decodeString decoder (body request) of
        Ok value ->
            Task.succeed value

        Err error ->
            text (Json.Decode.errorToString error) |> withStatus 400 |> Task.fail


first : name -> List ( name, value ) -> Maybe value
first name all =
    all |> List.filter (\( other, _ ) -> other == name) |> List.head |> Maybe.map Tuple.second


{-| Names and values as forms and links write them. What cannot be read is left out.
-}
pairs : String -> List ( String, String )
pairs written =
    written |> String.split "&" |> List.filterMap pair


pair : String -> Maybe ( String, String )
pair written =
    case String.split "=" written of
        [ "" ] ->
            Nothing

        name :: value ->
            Maybe.map2 Tuple.pair (plain name) (plain (String.join "=" value))

        [] ->
            Nothing


plain : String -> Maybe String
plain written =
    written |> String.replace "+" " " |> Url.percentDecode



-- ANSWERS


{-| A page with a title. Nothing in it can give a message, because it runs no program in the browser: use links and
forms. That is why it is `Html Never`, which every page without `Html.Events` fits.
-}
page : String -> List (Html Never) -> Answer
page title content =
    pageWith { title = title, language = "en", head = [] } content


{-| A page with more in its head, such as a style:

    Web.pageWith
        { title = "Orders", language = "en", head = [ Html.node "style" [] [ Html.text "body { margin: 2rem }" ] ] }
        [ Html.h1 [] [ Html.text "Orders" ] ]

-}
pageWith : { title : String, language : String, head : List (Html Never) } -> List (Html Never) -> Answer
pageWith { title, language, head } content =
    let
        whole : Html Never
        whole =
            Html.node "html"
                [ Html.Attributes.lang language ]
                [ Html.node "head"
                    []
                    (Html.node "meta" [ Html.Attributes.attribute "charset" "utf-8" ] []
                        :: Html.node "meta"
                            [ Html.Attributes.name "viewport"
                            , Html.Attributes.attribute "content" "width=device-width, initial-scale=1"
                            ]
                            []
                        :: Html.node "title" [] [ Html.text title ]
                        :: head
                    )
                , Html.node "body" [] content
                ]
    in
    of_ "text/html; charset=utf-8" ("<!doctype html>" ++ Web.Raw.toString whole)
        |> withHeader "content-security-policy" noScripts


{-| Tells the browser too that nothing here may run, should something get into a page after all.
-}
noScripts : String
noScripts =
    [ "script-src 'none'", "object-src 'none'", "base-uri 'none'", "frame-ancestors 'self'" ]
        |> String.join "; "


{-| Text without any form.
-}
text : String -> Answer
text =
    of_ "text/plain; charset=utf-8"


{-| JSON, for other programs.
-}
encode : Json.Encode.Value -> Answer
encode value =
    of_ "application/json" (Json.Encode.encode 0 value)


of_ : String -> String -> Answer
of_ kind content =
    Answer
        { status = 200
        , headers = [ ( "content-type", kind ), ( "x-content-type-options", "nosniff" ) ]
        , body = content
        , problem = Nothing
        }


{-| Sends the browser on to another page. Give this after a form did its work: then nothing is sent twice when someone
loads the page again.
-}
redirect : String -> Answer
redirect link =
    Answer { status = 303, headers = [ ( "location", link ) ], body = "", problem = Nothing }


{-| A page that says why not, with a status such as 403 or 409.
-}
refused : Int -> String -> Answer
refused status why =
    page why [ Html.h1 [] [ Html.text why ] ] |> withStatus status


{-| -}
notFound : Answer
notFound =
    refused 404 "There is nothing here."


{-| Something went wrong that the visitor can do nothing about. They only see that it did. What it was is written to the
error output, with the method and the link.
-}
problem : String -> Answer
problem what =
    case refused 500 "Something went wrong." of
        Answer given ->
            Answer { given | problem = Just what }


{-| -}
withStatus : Int -> Answer -> Answer
withStatus status (Answer given) =
    Answer { given | status = status }


{-| Adds a header. One that the answer has already gets the new value, except `set-cookie`, of which there can be
several:

    Web.text style |> Web.withHeader "content-type" "text/css"

-}
withHeader : String -> String -> Answer -> Answer
withHeader name value (Answer given) =
    let
        stays ( other, _ ) =
            String.toLower other /= String.toLower name || String.toLower name == "set-cookie"
    in
    Answer { given | headers = List.filter stays given.headers ++ [ ( name, value ) ] }
