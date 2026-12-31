/// The `Web` library with its real server, as a browser and other programs meet it.
module DotElm.Tests.WebTests

open System
open System.IO
open System.Net
open System.Net.Http
open System.Net.Sockets
open System.Text
open System.Threading
open DotElm
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Core
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

let private app =
    """module Main exposing (main)

import Html exposing (Html, a, input, text)
import Html.Attributes exposing (..)
import Json.Decode
import Json.Encode
import Process
import Task exposing (Task)
import Web
import Web.Path as Path exposing (Path)


main : Task String ()
main =
    Web.serve "127.0.0.1" PORT
        [ Web.get Path.top start
        , Web.get order showOrder
        , Web.post order saveOrder
        , Web.get note (\_ id title -> Web.text (String.fromInt id ++ ": " ++ title) |> Task.succeed)
        , Web.post sum add
        , Web.get (Path.s "broken") (\_ -> Task.fail (Web.problem "the disk is full"))
        , Web.get (Path.s "fault" |> Path.slash Path.int) (\_ number -> deep number |> Task.succeed)
        , Web.get (Path.s "always") (\_ -> deep 1 |> Task.succeed)
        , Web.get (Path.s "pair") asked
        , Web.post (Path.s "pair") (\_ -> deep 1 |> Task.succeed)
        , Web.get (Path.s "slow") (\_ -> Process.sleep 60000 |> Task.map (\_ -> Web.text "late"))
        , Web.get (Path.s "asked") asked
        , Web.get (Path.s "style.css") (\_ -> styled |> Task.succeed)
        , Web.get tree (\_ parts -> String.join "|" (Path.link tree parts :: parts) |> Web.text |> Task.succeed)
        , Web.get (Path.s "far") (\_ -> Web.redirect "/über" |> Task.succeed)
        , Web.get (Path.s "split") (\_ -> Web.text "" |> Web.withHeader "x-a" "1\r\nx-b: 2" |> Task.succeed)
        ]


order : Path (Int -> a) a
order =
    Path.s "orders" |> Path.slash Path.int


note : Path (Int -> String -> a) a
note =
    order |> Path.slash (Path.s "notes") |> Path.slash Path.string


tree : Path (List String -> a) a
tree =
    Path.s "tree" |> Path.slash Path.rest


styled : Web.Answer
styled =
    Web.text "a{}"
        |> Web.withHeader "Content-Type" "text/css"
        |> Web.withHeader "set-cookie" "a=1"
        |> Web.withHeader "Set-Cookie" "b=2"


sum : Path a a
sum =
    Path.s "sum"


start : Web.Request -> Task Web.Answer Web.Answer
start _ =
    Web.page "Start <1>" [ a [ href (Path.link note 7 "a/b") ] [ text "note" ] ] |> Task.succeed


showOrder : Web.Request -> Int -> Task Web.Answer Web.Answer
showOrder request id =
    if id == 8 then
        Task.fail Web.notFound

    else
        Web.page "Order" [ view id (Web.query "as" request |> Maybe.withDefault "nobody") ] |> Task.succeed


view : Int -> String -> Html msg
view id who =
    Html.form [ method "post", action (Path.link order id) ] [ input [ name "who", value who ] [] ]


saveOrder : Web.Request -> Int -> Task Web.Answer Web.Answer
saveOrder request id =
    case Web.field "who" request of
        Just who ->
            Web.redirect (Path.link order id)
                |> Web.withHeader "x-who" (String.length who |> String.fromInt)
                |> Task.succeed

        Nothing ->
            Web.refused 400 "Who is missing." |> Task.fail


add : Web.Request -> Task Web.Answer Web.Answer
add request =
    Web.json (Json.Decode.list Json.Decode.int) request
        |> Task.map (List.sum >> Json.Encode.int >> Web.encode)


asked : Web.Request -> Task Web.Answer Web.Answer
asked request =
    [ Web.header "X-One" request, Web.header "x-none" request, Web.query "a b" request, Web.query "c" request ]
        |> List.map (Maybe.withDefault "-")
        |> String.join "|"
        |> Web.text
        |> Task.succeed


deep : Int -> Web.Answer
deep number =
    9223372036854775807 + number |> String.fromInt |> Web.text
"""

let private make (text: string) = Generated.finishedWith own [ source "Main" text ] "Main.main"

let private freePort () =
    use listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    (listener.LocalEndpoint :?> IPEndPoint).Port

let private start (port: int) (stop: CancellationToken) =
    let image = make (app.Replace("PORT", string port))
    let services =
        Services.None.With<IClock>(SystemClock()) |> DotElm.Web.Raw.Services |> DotElm.Terminal.ThisTerminal.Add
    Host.Run(Host.Load(new MemoryStream(image)), services, stop)

let private send (client: HttpClient) (method: string) (link: string) (kind: string) (body: string) headers = task {
    use request = new HttpRequestMessage(HttpMethod method, link)
    if body <> "" then request.Content <- new StringContent(body, Encoding.UTF8, kind)
    for name, value: string in headers do
        request.Headers.TryAddWithoutValidation(name, value) |> ignore
    let! response = client.SendAsync request
    let! text = response.Content.ReadAsStringAsync()
    return int response.StatusCode, text, response
}

/// Asks until the server is there.
let private ready (client: HttpClient) (running: Tasks.Task) = task {
    let mutable is = false
    while not is do
        if running.IsCompleted then do! running
        try
            let! _ = client.GetAsync "/"
            is <- true
        with :? HttpRequestException ->
            do! Tasks.Task.Delay 20
}

let private withServer (work: HttpClient -> Tasks.Task) : Tasks.Task = task {
    let port = freePort ()
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 60.)
    let running = start port stop.Token
    use handler = new SocketsHttpHandler(AllowAutoRedirect = false)
    use client = new HttpClient(handler, BaseAddress = Uri $"http://127.0.0.1:{port}")
    do! ready client running
    do! work client
    stop.Cancel()
    // It ends by itself, also with an answer still under way.
    let! ended = Tasks.Task.WhenAny(running, Tasks.Task.Delay 20_000)
    Assert.Same(running, ended)
    // Nobody can listen at a port that is still held.
    use after = new TcpListener(IPAddress.Loopback, port)
    after.Start()
}

let private form = "application/x-www-form-urlencoded"

[<Fact>]
let ``a request gets the answer of the route that fits`` () =
    withServer (fun client -> task {
        let get link = send client "GET" link "" "" []
        let! status, page, response = get "/"
        Assert.Equal(200, status)
        Assert.Equal("text/html; charset=utf-8", string response.Content.Headers.ContentType)
        Assert.Contains("script-src 'none'", String.Join("", response.Headers.GetValues "content-security-policy"))
        Assert.StartsWith("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">", page)
        Assert.Contains("<title>Start &lt;1&gt;</title>", page)
        Assert.Contains("<body><a href=\"/orders/7/notes/a%2Fb\">note</a></body>", page)
        let! _, note, _ = get "/orders/7/notes/a%2Fb"
        Assert.Equal("7: a/b", note)
        let! _, order, _ = get "/orders/7?as=%22Ada+L%22&as=Bob"
        Assert.Contains(
            """<form method="post" action="/orders/7"><input name="who" value="&quot;Ada L&quot;"></form>""",
            order
        )
        for link, parts in
            [
                "/tree", ""
                "/tree/src/Main.elm", "|src|Main.elm"
                "/tree/a%2Fb/", "|a/b|"
                "/tree/..%2Fsecret", "|../secret"
            ] do
            let! _, told, _ = get link
            Assert.Equal(link + parts, told)
        for link in [ "/orders"; "/orders/7/"; "/orders/x"; "/orders/8"; "/orders/7/notes/%C3"; "/other" ] do
            let! status, _, _ = get link
            Assert.Equal((link, 404), (link, status))
        let! _, asked, _ = send client "GET" "/asked?a%20b=1%2B1&c=x=y" "" "" [ "X-ONE", "yes" ]
        Assert.Equal("yes|-|1+1|x=y", asked)
        let! _, _, response = get "/style.css"
        Assert.Equal("text/css", String.Join("|", response.Content.Headers.NonValidated["Content-Type"]))
        Assert.Equal("a=1|b=2", String.Join("|", response.Headers.GetValues "set-cookie"))
        let! status, none, _ = send client "HEAD" "/orders/7" "" "" []
        Assert.Equal((200, ""), (status, none))
        let! status, _, response = send client "POST" "/asked" form "a=1" []
        Assert.Equal(405, status)
        Assert.Equal("GET", String.Join("", response.Content.Headers.Allow))
    })

[<Fact>]
let ``what was sent is read as a form or as JSON`` () =
    withServer (fun client -> task {
        let! status, _, response = send client "POST" "/orders/7" form "x=&who=%C3%A9+%26" []
        Assert.Equal(303, status)
        Assert.Equal("/orders/7", string response.Headers.Location)
        Assert.Equal("3", String.Join("", response.Headers.GetValues "x-who"))
        let! status, page, _ = send client "POST" "/orders/7" "text/plain" "who=me" []
        Assert.Equal(400, status)
        Assert.Contains("<h1>Who is missing.</h1>", page)
        let! status, sum, response = send client "POST" "/sum" "application/json" "[1,2,39]" []
        Assert.Equal((200, "42"), (status, sum))
        Assert.Equal("application/json", string response.Content.Headers.ContentType)
        let! status, wrong, _ = send client "POST" "/sum" "application/json" "[1,\"2\"]" []
        Assert.Equal(400, status)
        Assert.Contains("INT", wrong)
        let! status, _, _ = send client "POST" "/sum" "application/json" (String('1', 1_000_001)) []
        Assert.Equal(413, status)
        // No text in UTF-8 has these.
        use! response = client.PostAsync("/sum", new ByteArrayContent [| 0xC3uy; 0x28uy |])
        Assert.Equal(HttpStatusCode.BadRequest, response.StatusCode)
    })

[<Fact>]
let ``another website cannot make a browser change something`` () =
    withServer (fun client -> task {
        let post headers = task {
            let! status, _, _ = send client "POST" "/orders/7" form "who=me" headers
            return status
        }
        let own = client.BaseAddress.GetLeftPart UriPartial.Authority
        for headers, expected in
            [
                [ "Sec-Fetch-Site", "same-origin"; "Origin", own ], 303
                [ "Sec-Fetch-Site", "none" ], 303
                [ "Origin", own ], 303
                [ "Sec-Fetch-Site", "cross-site" ], 403
                [ "Sec-Fetch-Site", "same-site" ], 403
                [ "Origin", "https://elsewhere.example" ], 403
                [ "Origin", "null" ], 403
            ] do
            let! status = post headers
            Assert.Equal((headers, expected), (headers, status))
        let! status, _, _ = send client "GET" "/" "" "" [ "Sec-Fetch-Site", "cross-site" ]
        Assert.Equal(200, status)
    })

[<Fact>]
let ``what goes wrong in one answer stays there`` () =
    withServer (fun client -> task {
        let late = client.GetAsync "/slow"
        let! status, page, _ = send client "GET" "/broken" "" "" []
        Assert.Equal(500, status)
        Assert.DoesNotContain("disk", page)
        // A header cannot hold these, and HTTP has no way to say them.
        for link in [ "/far"; "/split" ] do
            let! status, page, response = send client "GET" link "" "" []
            Assert.Equal((link, 500, ""), (link, status, page))
            Assert.False(response.Headers.Contains "x-b")
        let! status, page, _ = send client "GET" "/fault/1" "" "" []
        Assert.Equal((500, ""), (status, page))
        let! _, page, _ = send client "GET" "/fault/0" "" "" []
        Assert.Equal("9223372036854775807", page)
        let! pages = Tasks.Task.WhenAll [ for _ in 1..200 -> client.GetStringAsync "/orders/7" ]
        Assert.Equal(1, pages |> Array.distinct |> Array.length)
        Assert.False late.IsCompleted
    })

/// Every page is asked for beside `/always`, which fails as soon as it is worked out.
[<Fact>]
let ``only the page that was asked for is worked out`` () =
    withServer (fun client -> task {
        let get = send client "GET"
        for link in [ "/asked"; "/pair" ] do
            let! status, text, _ = get link "" "" []
            Assert.Equal((link, 200, "-|-|-|-"), (link, status, text))
        let! unknown, _, _ = get "/fault/1/more" "" "" []
        Assert.Equal(404, unknown)
        let! wrongMethod, _, response = send client "PUT" "/always" "" "" []
        Assert.Equal((405, "GET"), (wrongMethod, response.Content.Headers.Allow |> String.concat ", "))
        let! broken, _, _ = get "/always" "" "" []
        Assert.Equal(500, broken)
        let! still, _, _ = get "/asked" "" "" []
        Assert.Equal(200, still)
    })

[<Fact>]
let ``whoever still waits when the program is stopped is told that it is not there any more`` () : Tasks.Task = task {
    let port = freePort ()
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 60.)
    let running = start port stop.Token
    use client = new HttpClient(BaseAddress = Uri $"http://127.0.0.1:{port}")
    do! ready client running
    let waiting = [ for _ in 1..5 -> client.GetAsync "/slow" ]
    // Long enough for all of them to arrive.
    do! Tasks.Task.Delay 500
    stop.Cancel()
    let! answers = Tasks.Task.WhenAll waiting
    Assert.Equal<int list>([ 503; 503; 503; 503; 503 ], [ for answer in answers -> int answer.StatusCode ])
    let! _ = Tasks.Task.WhenAny(running, Tasks.Task.Delay 20_000)
    Assert.True running.IsCompleted
}

[<Fact>]
let ``a server watches no files in the folder it is started in`` () =
    withServer (fun _ -> task { Assert.Empty(Watched.inCurrentFolder ()) })

[<Fact>]
let ``a port that is taken is a failure that says so`` () =
    use listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 60.)
    Assert.Equal(1, (start port stop.Token).GetAwaiter().GetResult())

[<Fact>]
let ``a page with messages and a handler for another path do not compile`` () =
    let errors (before: string) (after: string) =
        Assert.Equal(2, app.Split(before).Length)
        let text = app.Replace("PORT", "80").Replace(before, after)
        let found = Libraries.errorsOf [ source "Main" text ]
        Assert.NotEmpty found
        String.Join("\n", found |> List.map _.Code)
    Assert.Contains(
        "T001",
        errors "|> Maybe.withDefault \"nobody\") ]" "|> Maybe.withDefault \"nobody\") |> Html.map (always 1) ]"
    )
    Assert.Contains("T001", errors "Web.get order showOrder" "Web.get note showOrder")
    Assert.Contains("T001", errors "Path.link note 7 \"a/b\"" "Path.link note 7")
