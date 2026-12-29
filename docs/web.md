# Serving web pages

This guide shows a program that answers browsers and other programs over HTTP. First add the packages that it uses:

```bash
dotelm install dotelm/web elm/html
```

## A first page

`src/Main.elm`:

```elm
module Main exposing (main)

import Html
import Html.Attributes exposing (href)
import Task exposing (Task)
import Web
import Web.Path as Path exposing (Path)


main : Task String ()
main =
    needs Web
    Web.serve "127.0.0.1" 8080
        [ Web.get Path.top start
        , Web.get greeting greet
        ]


greeting : Path (String -> a) a
greeting =
    Path.s "hello" |> Path.slash Path.string


start : Web.Request -> Task Web.Answer Web.Answer
start _ =
    Web.page "Start" [ Html.a [ href (Path.link greeting "Ada") ] [ Html.text "Say hello" ] ]
        |> Task.succeed


greet : Web.Request -> String -> Task Web.Answer Web.Answer
greet _ name =
    Web.page "Hello" [ Html.h1 [] [ Html.text $"Hello {name}" ] ]
        |> Task.succeed
```

Run it with `dotelm run --project .`, and open `http://127.0.0.1:8080`. It answers until you stop it.

A `Path` matches requests and makes links. When you change one, every link to it changes too, and a link that misses a
part doesn't compile. An argument too few gives a function, which is legal Elm, so that error comes where the link's
`String` is needed. `Path.rest` takes all
segments that are left, such as those of a folder. For a segment of a new kind, write a function beside `Path.int`: only Elm's own packages may declare
operators, and `</>` is elm/url's. `Web.get` keeps a path together with its handler, so routes with any arguments fit in
one list.

## Forms

A form sends its fields with a POST. Do the work, then send the browser on to a page, so that loading the page again
sends nothing twice:

```elm
rename : Web.Request -> Int -> Task Web.Answer Web.Answer
rename request id =
    case Web.field "name" request of
        Just name ->
            Customers.rename id name
                |> Task.mapError Web.problem
                |> Task.map (\_ -> Web.redirect (Path.link customer id))

        Nothing ->
            Web.refused 400 "The name is missing." |> Task.fail
```

## JSON

`Web.json` reads what another program sent, and `Web.encode` answers with JSON. A line `deriving Json` in a type writes
the decoder and the encoder for it ([deriving.md](deriving.md)):

```elm
type alias Line =
    deriving Json
    { name : String, count : Int }


double : Web.Request -> Task Web.Answer Web.Answer
double request =
    Web.json lineFromJson request
        |> Task.map (\line -> { line | count = line.count * 2 } |> lineToJson |> Web.encode)
```

- **Text that doesn't fit** gives status 400, with what is wrong in words.
- **A decoder written by hand** works too, such as `Web.json (Json.Decode.list Json.Decode.int) request`.
- **It takes** `dotelm install dotelm/json` and `dotelm install elm/json`, and `import Json` in the module.

## When something goes wrong

| What | What the visitor gets |
| --- | --- |
| `Web.notFound`, or no route fits | 404 |
| `Web.refused 409 "Already paid."` | the status and the text |
| `Web.problem "the disk is full"` | 500 and "Something went wrong." The text goes to the error output |
| a header that is not plain letters, such as `/über` in a link | 500. What is wrong goes to the error output |
| a fault in the program | 500. The fault goes to the error output, and the program goes on |

## What the server does by itself

- Requests are answered beside each other, so a slow one holds nobody up.
- Everything in a page is escaped, and a page can't run a script.
- When another website makes a browser send a form here, the answer is 403.
- When the server is stopped, answers under way get four seconds. Whoever still waits then, or comes later, gets 503.
- When a visitor leaves, the work for them is still finished. A server that is stopped waits for it too.
- A request with more than a million bytes gets 413.

## What it doesn't do yet

- **HTTPS**: let a server such as Caddy or nginx speak it, and pass requests on.
- **Files**, such as pictures and uploads: a body is text.
- **Signing in**: there are headers to build it with, and no library for it.
- **Code in the browser**: a page has links and forms, and no events.
- **Programs through C** (`--target c`) can't use this library. With `--as exe` the server is one file.
