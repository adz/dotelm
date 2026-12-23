/// `dotelm run --watch`: while someone works on a program, runs its newest version. Each start is a first start:
/// nothing is left of the version before, neither its state nor its connections.
module DotElm.Cli.RunAgain

open System
open System.IO
open Axial
open DotElm.Compiler.Checking

/// Runs a program to its end, and tells how that was. Stopping it takes until everything it opened is closed.
let private program (services: unit -> DotElm.Services) (say: string -> unit) image : Flow<Host.Host, Never, unit> =
    Flow.fromTask (fun stop -> task {
        let services = services ()
        try
            try
                let! code = DotElm.Host.Run(DotElm.Host.Load(new MemoryStream(image: byte array)), services, stop)
                say $"The program ended with code {code}. It starts again when its code changes.\n"
            with
            | :? OperationCanceledException when stop.IsCancellationRequested -> ()
            | error -> say $"The program failed: {error.Message}\nIt starts again when its code changes.\n"
        finally
            services.Close()
    })

/// Two versions never run at once: the next one starts when the one before has done all it does at its end, such as
/// making its outputs safe.
let private stop (say: string -> unit) running = flow {
    let! slow =
        Flow.sleep (TimeSpan.FromSeconds 5.)
        |> Flow.map (fun () -> say "The version before is still stopping. The new one waits for it.\n")
        |> Flow.fork
    let! _ = Fiber.interrupt running
    let! _ = Fiber.interrupt slow
    return ()
}

/// Runs the newest version that has no errors, from its beginning, until it is stopped.
let watch
    services
    (read: Flow<Host.Host, Never, SourceFile list option>)
    (build: SourceFile list -> Result<byte array, string>)
    (say: string -> unit)
    : Flow<Host.Host, Never, unit> =
    flow {
        let seen = ref None
        let current = ref None
        while true do
            match! read with
            | Some sources when Some sources <> seen.Value ->
                seen.Value <- Some sources
                match build sources, current.Value with
                | Error problems, None -> say problems
                | Error problems, Some _ -> say (problems + "The version before is kept.\n")
                // Nothing is different, nor the line that anything is on, which a debugger needs.
                | Ok image, Some(before, _) when image = before -> ()
                | Ok image, before ->
                    match before with
                    | Some(_, running) ->
                        do! stop say running
                        say "The new version starts.\n"
                    | None -> ()
                    let! running = Flow.fork (program services say image)
                    current.Value <- Some(image, running)
            | _ -> do! Flow.sleep (TimeSpan.FromMilliseconds 200.)
    }
