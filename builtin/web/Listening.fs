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
        let builder = WebApplication.CreateSlimBuilder()
        builder.Logging.ClearProviders() |> ignore
        builder.WebHost.ConfigureKestrel(fun options ->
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

    let write (context: HttpContext) (response: Response) : Flow<unit, Axial.Never, unit> =
        flow {
            context.Response.StatusCode <- response.Status
            for name, value in response.Headers do
                context.Response.Headers.Append(name, value)
            // Whoever asked may have gone by now.
            do! doing (fun stop -> context.Response.WriteAsync(response.Body, stop))
        }
        |> Flow.recover (fun (_: exn) -> Flow.succeed ())

    interface IListen with
        member _.Fault what = Flow.sync (fun () -> Console.live.WriteErrorLine what)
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
                |> Flow.bind (fun () -> doing (fun _ -> app.DisposeAsync().AsTask()))
                // It is stopped either way: an answer that took too long is cut off.
                |> Flow.recover (fun _ -> Flow.succeed ())
            do! Flow.scopeResource (Resource.create start close)
        }
