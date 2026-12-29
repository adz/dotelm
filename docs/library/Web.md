# Web

In the package dotelm/web. To use it: `dotelm install dotelm/web`

A web server: what it answers to which request.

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

## Route

```elm
type Route
```

A method and a path, and what answers them.

## get

```elm
get : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
```

For pages and everything else that only shows something.

## post

```elm
post : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
```

For forms and everything else that changes something.

## put

```elm
put : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
```

## delete

```elm
delete : Path parts (Task Answer Answer) -> (Request -> parts) -> Route
```

## serve

```elm
serve : String -> Int -> List Route -> Task String ()
```

Answers requests at an address and a port until the program is stopped. The first route that fits counts.

At `127.0.0.1` only this computer can ask, and at `0.0.0.0` others can too. It speaks HTTP: put a server that speaks
HTTPS, such as Caddy or nginx, before it when others can reach it.

  - A request that another website made a browser send is refused when it could change something. So a form needs no
    token against that.
  - A request with more than a million bytes is refused too.
  - A fault in a handler gives status 500 and is written to the error output, and the other requests go on.

## Request

```elm
type Request
```

What someone asked.

## field

```elm
field : String -> Request -> Maybe String
```

What was filled in under this name in a form. An empty field gives `Just ""`.

## query

```elm
query : String -> Request -> Maybe String
```

What the link says after `?`: `query "page" request` is `Just "2"` for `/orders?page=2`.

## header

```elm
header : String -> Request -> Maybe String
```

A header, whatever the size of the letters in its name.

## body

```elm
body : Request -> String
```

The whole text that was sent.

## json

```elm
json : Json.Decode.Decoder value -> Request -> Task Answer value
```

Reads what was sent as JSON. When it is something else, the answer says what is wrong with it, with status 400.

    Web.json Orders.decoder request
        |> Task.andThen (Orders.place >> Task.mapError Web.problem)

## Answer

```elm
type Answer
```

What someone gets for it.

## page

```elm
page : String -> List (Html Never) -> Answer
```

A page with a title. Nothing in it can give a message, because it runs no program in the browser: use links and
forms. That is why it is `Html Never`, which every page without `Html.Events` fits.

## pageWith

```elm
pageWith : { title : String, language : String, head : List (Html Never) } -> List (Html Never) -> Answer
```

A page with more in its head, such as a style:

    Web.pageWith
        { title = "Orders", language = "en", head = [ Html.node "style" [] [ Html.text "body { margin: 2rem }" ] ] }
        [ Html.h1 [] [ Html.text "Orders" ] ]

## text

```elm
text : String -> Answer
```

Text without any form.

## encode

```elm
encode : Json.Encode.Value -> Answer
```

JSON, for other programs.

## redirect

```elm
redirect : String -> Answer
```

Sends the browser on to another page. Give this after a form did its work: then nothing is sent twice when someone
loads the page again.

## refused

```elm
refused : Int -> String -> Answer
```

A page that says why not, with a status such as 403 or 409.

## notFound

```elm
notFound : Answer
```

## problem

```elm
problem : String -> Answer
```

Something went wrong that the visitor can do nothing about. They only see that it did. What it was is written to the
error output, with the method and the link.

## withStatus

```elm
withStatus : Int -> Answer -> Answer
```

## withHeader

```elm
withHeader : String -> String -> Answer -> Answer
```

Adds a header. One that the answer has already gets the new value, except `set-cookie`, of which there can be
several:

    Web.text style |> Web.withHeader "content-type" "text/css"
