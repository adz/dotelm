/// The web app as its users would meet it. This project uses only public parts of the compiler and the libraries.
module Example.Web.Tests.WebTests

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Http
open System.Threading
open Example.Web
open Microsoft.Data.Sqlite
open Termacy.Elm
open Termacy.Elm.Core
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Xunit

let private root =
    let rec up folder =
        if File.Exists(Path.Combine(folder, "Termacy.Elm.slnx")) then
            folder
        else
            up (Path.GetDirectoryName folder)

    up AppContext.BaseDirectory

let private web = Path.Combine(root, "examples", "web")

let private catalog =
    lazy
        (match
            Bootstrap.load root
            |> Result.bind (Bootstrap.add (Path.Combine(web, "library")))
         with
         | Ok catalog -> catalog
         | Error problems -> failwith (Diagnostics.text problems))

let private app = File.ReadAllText(Path.Combine(web, "app", "src", "Main.elm"))

let private make text =
    Build.program
        "Web"
        catalog.Value
        [ typeof<Order>.Assembly; typeof<WebApp>.Assembly ]
        [ { Id = { Package = "app"; Name = [ "Main" ] }
            Path = "src/Main.elm"
            Text = text } ]
        (Build.Purpose.Run "Main.main")

let private load text =
    match make text with
    | Ok image -> Host.Load(new MemoryStream(image))
    | Error problems -> failwith problems

let private compiled = lazy load app

type private Database() =
    let path = Path.Combine(Path.GetTempPath(), $"elm-web-{Guid.NewGuid():N}.db")
    let connection = new SqliteConnection($"Data Source={path};Pooling=False")

    let run text =
        use command = connection.CreateCommand(CommandText = text)
        use reader = command.ExecuteReader()

        [ while reader.Read() do
              String.Join("|", [ for column in 0 .. reader.FieldCount - 1 -> string (reader.GetValue column) ]) ]

    do
        connection.Open()

        run
            "create table customer (id integer primary key, name text not null); insert into customer values (7, 'Ada'), (42, '<b>\"Bob\" & Co</b>')"
        |> ignore

    member _.Path = path
    member _.Run text = run text
    member _.Names = run "select id, name from customer order by id"

    interface IDisposable with
        member _.Dispose() =
            connection.Dispose()
            SqliteConnection.ClearAllPools()
            File.Delete path

let private get path =
    { Method = "GET"
      Path = path
      Form = [] }

let private post path form =
    { Method = "POST"
      Path = path
      Form = form }

/// The answers to requests, one after another, by one image.
let private answers (image: ElmImage) (database: Database) requests =
    let server = ScriptedServer requests

    let services =
        Services.None.With<IClock>(SimulatedClock()).With<IDatabase>(SqliteDatabase database.Path).With<IWebServer>
            server

    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 20.)
    Assert.Equal(0, Host.Run(image, services, stop.Token).GetAwaiter().GetResult())
    List.ofSeq server.Responses

let private check title body =
    $"""<!doctype html><html lang="en"><head><meta charset="utf-8"><title>{title}</title></head><body>{body}</body></html>"""

[<Fact>]
let ``pages read the database, change it, and cannot be given markup`` () =
    use database = new Database()

    let found =
        answers
            compiled.Value
            database
            [ get "/"
              get "/customers/42"
              post "/customers/7" [ "name", "Robert'); drop table customer;--" ]
              get "/customers/7" ]

    Assert.Equal<int list>([ 200; 200; 303; 200 ], found |> List.map _.Status)

    Assert.Equal(
        check
            "Customers"
            "<h1>Customers</h1><ul><li><a href=\"/customers/7\">Ada</a></li><li><a href=\"/customers/42\">&lt;b&gt;&quot;Bob&quot; &amp; Co&lt;/b&gt;</a></li></ul>",
        found[0].Body
    )

    let bob = "&lt;b&gt;&quot;Bob&quot; &amp; Co&lt;/b&gt;"

    Assert.Equal(
        check
            bob
            $"""<h1>{bob}</h1><form method="post" action="/customers/42"><input name="name" value="{bob}"><button>Rename</button></form><p><a href="/customers/42/notes/first%%2Fvisit">First visit</a></p>""",
        found[1].Body
    )

    Assert.Equal<(string * string) list>([ "location", "/customers/7" ], found[2].Headers)
    Assert.Contains("<h1>Robert&#39;); drop table customer;--</h1>", found[3].Body)
    Assert.Equal<string list>([ "7|Robert'); drop table customer;--"; "42|<b>\"Bob\" & Co</b>" ], database.Names)

[<Fact>]
let ``a path matches all of itself or not at all`` () =
    use database = new Database()

    let status path =
        (answers compiled.Value database [ get path ]).Head

    Assert.Contains("<h1>first/visit - Ada</h1>", (status "/customers/7/notes/first%2Fvisit").Body)
    Assert.Contains("<h1>é ü - Ada</h1>", (status "/customers/7/notes/%C3%A9%20%C3%BC").Body)

    for path in
        [ "/customers"
          "/customers/"
          "/customers/7/"
          "/customers/seven"
          "/customers/8"
          "/customers/-7"
          "/customers/7/notes"
          "/customers/7/notes/"
          "/customers/7/notes/a/b"
          "/customers/7/notes/%zz"
          "/customers/7/notes/%C3"
          "//customers/7"
          ""
          "/other" ] do
        Assert.Equal((path, 404), (path, (status path).Status))
    // The method is part of the route.
    Assert.Equal(404, (answers compiled.Value database [ post "/" [] ]).Head.Status)
    Assert.Equal(404, (answers compiled.Value database [ post "/customers/8" [ "name", "x" ] ]).Head.Status)

[<Fact>]
let ``the database's errors stay on this side`` () =
    use database = new Database()
    database.Run "drop table customer" |> ignore
    let found = (answers compiled.Value database [ get "/" ]).Head
    Assert.Equal(500, found.Status)
    Assert.DoesNotContain("customer", found.Body)

    let image =
        load (
            app.Replace(
                "[ Sqlite.int id ]\n        |> Task.andThen\n            (\\rows",
                "[]\n        |> Task.andThen\n            (\\rows"
            )
        )

    Assert.Equal(500, (answers image database [ get "/customers/7" ]).Head.Status)

[<Fact>]
let ``equal runs give equal answers`` () =
    let once () =
        use database = new Database()

        answers (load app) database [ get "/"; post "/customers/7" [ "name", "Eve" ]; get "/customers/7" ],
        database.Names

    let first = once ()
    Assert.Equal(first, once ())

/// Replaces one piece of the app and gives the errors.
let private errors (before: string) (after: string) =
    Assert.Equal(2, app.Split(before).Length)

    match make (app.Replace(before, after)) with
    | Ok _ -> failwith "this should not have been made"
    | Error problems -> problems

[<Fact>]
let ``wrong links and handlers do not compile`` () =
    let says (expected: string) problems = Assert.Contains(expected, problems)
    // A link with a part missing is a function, which is no use where the text of a link belongs.
    errors "Html.form (Path.link customer id)" "Html.form (Path.link customer)"
    |> says "T001: expected String; found Int -> String"

    errors "Html.form (Path.link customer id)" "Html.form (Path.link customer name)"
    |> says "T001: expected Int; found String"

    errors "(Path.link note id \"first/visit\")" "(Path.link note \"first/visit\" id)"
    |> says "T001"

    errors "Web.get note showNote" "Web.get customer showNote" |> says "T001"
    errors "Web.get note showNote" "Web.get note showCustomer" |> says "T001"

    errors "Web.get Path.top listCustomers" "Web.get Path.top \"customers\""
    |> says "T001"
    // A function that waits for a part is ordinary Elm.
    match make (app + "\n\nlinkTo : Int -> String\nlinkTo =\n    Path.link customer\n") with
    | Ok _ -> ()
    | Error problems -> failwith problems

[<Fact>]
let ``nothing listens until everything is there`` () =
    let mutable started = false

    let server =
        { new IWebServer with
            member _.Serve(_, _) =
                started <- true
                Tasks.Task.CompletedTask }

    let error =
        Assert.Throws<MissingServices>(fun () ->
            Host.Run(compiled.Value, Services.None.With<IWebServer> server).GetAwaiter().GetResult()
            |> ignore)

    Assert.False started
    Assert.Equal<string list>([ "IDatabase"; "IDatabase" ], [ for need in error.Needs -> need.Service.Name ])
    Assert.Contains("Sqlite.change", error.Message)

[<Fact>]
let ``it answers on a real address, several at a time, and stops`` () =
    use database = new Database()
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 30.)
    let ready = Tasks.TaskCompletionSource<Uri>()

    let services =
        Services.None.With<IDatabase>(SqliteDatabase database.Path).With<IWebServer>(LocalServer(0, ready.SetResult))

    let running = Host.Run(compiled.Value, services, stop.Token)
    use handler = new HttpClientHandler(AllowAutoRedirect = false)

    use client =
        new HttpClient(handler, BaseAddress = ready.Task.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult())

    let wait (work: Tasks.Task<'a>) = work.GetAwaiter().GetResult()
    Assert.True client.BaseAddress.IsLoopback

    let pages =
        [ for _ in 1..20 -> client.GetAsync "/customers/7" ]
        |> Tasks.Task.WhenAll
        |> wait

    for page in pages do
        Assert.Equal(HttpStatusCode.OK, page.StatusCode)
        Assert.Equal("text/html; charset=utf-8", string page.Content.Headers.ContentType)
        Assert.Contains("<h1>Ada</h1>", wait (page.Content.ReadAsStringAsync()))

    let renamed =
        wait (client.PostAsync("/customers/7", new FormUrlEncodedContent([ KeyValuePair("name", "Zoë & co") ])))

    Assert.Equal((HttpStatusCode.SeeOther, "/customers/7"), (renamed.StatusCode, string renamed.Headers.Location))
    Assert.Contains("<h1>Zoë &amp; co</h1>", wait (client.GetStringAsync "/customers/7"))

    Assert.Contains(
        "<h1>first/visit - Zoë &amp; co</h1>",
        wait (client.GetStringAsync "/customers/7/notes/first%2Fvisit")
    )

    Assert.Equal(HttpStatusCode.NotFound, (wait (client.GetAsync "/nothing")).StatusCode)
    stop.Cancel()
    Assert.Equal(0, running.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult())
