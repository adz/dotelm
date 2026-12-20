/// Runs a compiled web app on this machine with a SQLite file.
module Example.Web.Host.Program

open System
open System.IO
open System.Threading
open Example.Web
open Termacy.Elm
open Termacy.Elm.Core

[<EntryPoint>]
let main arguments =
    match arguments with
    | [| program; database; port |] ->
        use stop = new CancellationTokenSource()

        Console.CancelKeyPress.Add(fun pressed ->
            pressed.Cancel <- true
            stop.Cancel())

        let services =
            Services.None
                .With<IClock>(SystemClock())
                .With<IDatabase>(SqliteDatabase database)
                .With<IWebServer>(LocalServer(int port, fun address -> printfn $"Listening on {address}"))

        use file = File.OpenRead program
        Host.Run(Host.Load file, services, stop.Token).GetAwaiter().GetResult()
    | _ ->
        eprintfn "Usage: Example.Web.Host PROGRAM.dll DATABASE.db PORT"
        2
