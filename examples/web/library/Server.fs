namespace Example.Web

open System
open System.Collections.Generic
open System.Net
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging
open Termacy.Elm
open Termacy.Elm.Core

[<assembly: ElmPackage("example/web@1.0.0")>]
do ()

type WebRequest =
    { Method: string
      Path: string
      Form: (string * string) list }

type WebResponse =
    { Status: int
      Headers: (string * string) list
      Body: string }

/// Where requests come from and answers go. A test can give a list of them.
type IWebServer =
    abstract Serve: handle: (WebRequest -> CancellationToken -> Task<WebResponse>) * stop: CancellationToken -> Task

/// A description of a web server: what it answers, and nothing about where it listens.
[<ElmType("Server.WebApp"); Sealed>]
type WebApp
    (answer:
        Fn<
            string,
            Fn<
                string,
                Fn<
                    ElmList<ElmTuple<string, string>>,
                    Termacy.Elm.Core.Task<Never, ElmTuple<int64, ElmList<ElmTuple<string, string>>, string>>
                 >
             >
         >) =
    inherit ElmValue()
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

    interface IElmProgram with
        member _.Run(services, stop) : Task<int> =
            let handle (request: WebRequest) stop =
                task {
                    let form =
                        ElmList<_>.Of(request.Form |> List.map ElmTuple<string, string> |> Array.ofList)

                    let! result = Work.Run(Apply.Call3(answer, request.Method, request.Path, form), services, stop)

                    let response =
                        (result :?> Result<Never, ElmTuple<int64, ElmList<ElmTuple<string, string>>, string>>.Ok).Item0

                    return
                        { Status = int response.Item0
                          Body = response.Item2
                          Headers = [ for header in response.Item1.ToArray() -> header.Item0, header.Item1 ] }
                }

            task {
                do! services.Get<IWebServer>().Serve(handle, stop)
                return 0
            }

[<AbstractClass; Sealed>]
type Server =
    [<Elm("Server.serve"); Needs(typeof<IWebServer>)>]
    static member Serve answer = WebApp answer

/// ASP.NET Core, on this machine only. `ready` is told the address once it listens.
type LocalServer(port: int, ready: Uri -> unit) =
    interface IWebServer with
        member _.Serve(handle, stop) : Task =
            task {
                let builder = WebApplication.CreateSlimBuilder()

                builder.Logging.ClearProviders().AddConsole().SetMinimumLevel LogLevel.Warning
                |> ignore

                builder.WebHost.ConfigureKestrel(fun options -> options.Listen(IPAddress.Loopback, port))
                |> ignore

                use app = builder.Build()

                let answer (context: HttpContext) : Task =
                    task {
                        let request = context.Request

                        let! form =
                            task {
                                if request.HasFormContentType then
                                    let! form = request.ReadFormAsync context.RequestAborted

                                    return
                                        [ for KeyValue(name, values) in form do
                                              for value in values do
                                                  name, value ]
                                else
                                    return []
                            }

                        use either =
                            CancellationTokenSource.CreateLinkedTokenSource(stop, context.RequestAborted)
                        // The escapes are still in it, because a slash inside a segment is not one between segments.
                        let path =
                            request.PathBase.ToUriComponent()
                            + (context.Features.Get<Features.IHttpRequestFeature>().RawTarget.Split('?')[0])

                        let! response =
                            handle
                                { Method = request.Method
                                  Path = path
                                  Form = form }
                                either.Token

                        context.Response.StatusCode <- response.Status

                        for name, value in response.Headers do
                            context.Response.Headers.Append(name, value)

                        do! context.Response.WriteAsync(response.Body, either.Token)
                    }

                app.Run(RequestDelegate answer)
                do! app.StartAsync stop
                ready (Uri(Seq.head app.Urls))

                try
                    do! Task.Delay(Timeout.Infinite, stop)
                with :? OperationCanceledException ->
                    ()

                do! app.StopAsync CancellationToken.None
            }

/// Requests given beforehand, answered one after another.
type ScriptedServer(requests: WebRequest list) =
    member val Responses = List<WebResponse>()

    interface IWebServer with
        member this.Serve(handle, stop) : Task =
            task {
                for request in requests do
                    let! response = handle request stop
                    this.Responses.Add response
            }
