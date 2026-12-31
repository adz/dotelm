namespace DotElm.Web

open System
open System.IO
open System.Net
open System.Text
open Axial
open Axial.Console
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging

type Request = { Method: string; Target: string; Headers: (string * string) list; Body: string }
type Response = { Status: int; Headers: (string * string) list; Body: string }

/// Takes requests at an address and a port, and gives each to `answer`. It stops when the scope around it ends.
type IListen =
    abstract At:
        address: string * port: int * answer: (Request -> Flow<unit, Axial.Never, Response>) -> Flow<unit, string, unit>

    /// Whether the visitors are a test's own, and come by the program's clock. Then time may move while none is there.
    abstract IsSimulated: bool

    /// Tells whoever runs the program of a fault in an answer.
    abstract Fault: what: string -> Flow<unit, 'never, unit>

/// ASP.NET Core's own server.
type Kestrel() =
    /// The most that a request may bring, and how long a stopped server waits for answers under way.
    static let most = 1_000_000L
    static let patience = TimeSpan.FromSeconds 5.

    /// Text that is not UTF-8 is refused, because Elm's text could not hold it.
    static let strict = UTF8Encoding(false, true)

    /// Work of .NET's that gives nothing back.
    static let doing (work: Threading.CancellationToken -> Threading.Tasks.Task) : Flow<unit, exn, unit> =
        Flow.attemptTask (fun stop -> task { do! work stop })

    let build (address: IPAddress) (port: int) =
        // The other builders read settings files where the program is started, and watch every folder below.
        let builder = WebApplication.CreateEmptyBuilder(WebApplicationOptions())
        builder.WebHost
            .UseKestrelCore()
            .ConfigureKestrel(fun options ->
                options.AddServerHeader <- false
                options.Limits.MaxRequestBodySize <- most
                options.Listen(address, port))
        |> ignore
        builder.Build()

    let read (context: HttpContext) : Flow<unit, int, Request> = flow {
        let request = context.Request
        use bytes = new MemoryStream()
        do!
            doing (fun stop -> request.Body.CopyToAsync(bytes, stop))
            |> Flow.mapError (function
                | :? BadHttpRequestException as problem -> problem.StatusCode
                | _ -> StatusCodes.Status400BadRequest)
        let! body =
            try
                Flow.succeed (strict.GetString(bytes.GetBuffer(), 0, int bytes.Length))
            with :? DecoderFallbackException ->
                Flow.fail StatusCodes.Status400BadRequest
        return {
            Method = request.Method
            // As it was sent, because a slash that was escaped is not one between the parts of a path.
            Target = context.Features.Get<Features.IHttpRequestFeature>().RawTarget
            Headers = [
                for KeyValue(name, values) in request.Headers do
                    name.ToLowerInvariant(), String.Join(", ", values.ToArray())
            ]
            Body = body
        }
    }

    let tell what = Flow.sync (fun () -> Console.live.WriteErrorLine what)

    let write (context: HttpContext) (response: Response) : Flow<unit, Axial.Never, unit> = flow {
        let refused =
            try
                context.Response.StatusCode <- response.Status
                for name, value in response.Headers do
                    context.Response.Headers.Append(name, value)
                None
            with :? InvalidOperationException as problem ->
                Some problem.Message
        match refused with
        | None ->
            do!
                doing (fun stop -> context.Response.WriteAsync(response.Body, stop))
                // Whoever asked may have gone by now.
                |> Flow.recover (fun _ -> Flow.succeed ())
        // A header can only hold plain letters, and half an answer would say something else.
        | Some reason ->
            context.Response.Clear()
            context.Response.StatusCode <- StatusCodes.Status500InternalServerError
            do! tell $"{context.Request.Method} {context.Request.Path}: {reason}"
    }

    interface IListen with
        member _.IsSimulated = false
        member _.Fault what = tell what
        member _.At(address, port, answer) = flow {
            let! address =
                match IPAddress.TryParse address with
                | true, address -> Flow.succeed address
                | _ -> Flow.fail $"{address} is no address to listen at. Take 127.0.0.1 or 0.0.0.0"
            let app = build address port
            let one (context: HttpContext) =
                read context
                |> Flow.bind (answer >> Flow.mapError Axial.Never.absurd)
                |> Flow.recover (fun status -> Flow.succeed { Status = status; Headers = []; Body = "" })
                |> Flow.bind (write context)
            app.Run(RequestDelegate(fun context -> one context |> Flow.startTask () :> Threading.Tasks.Task))
            let start =
                doing (fun stop -> app.StartAsync stop)
                |> Flow.mapError (fun problem ->
                    $"cannot listen at {address}:{port}: {problem.GetBaseException().Message}")
            let close () =
                doing (fun stop -> app.StopAsync stop)
                |> Flow.timeout patience (TimeoutException() :> exn)
                // It is stopped either way: an answer that took too long is cut off.
                |> Flow.recover (fun _ -> Flow.succeed ())
                |> Flow.bind (fun () -> doing (fun _ -> app.DisposeAsync().AsTask()))
                |> Flow.recover (fun _ -> Flow.succeed ())
            // First of all, because one that cannot start has to be let go of too.
            do! Flow.scopeResource (Resource.create (Flow.succeed ()) close)
            do! start
        }
