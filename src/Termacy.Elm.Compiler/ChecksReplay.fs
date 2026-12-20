/// Unbounded compiled work belongs in a killable process, not on the resident compiler's stack.
module Termacy.Elm.Compiler.ChecksReplay

open System
open System.Diagnostics
open System.IO
open System.Runtime.Loader
open System.Text.Json
open Termacy.Elm

let internal discarded = "__termacy_assumptions_not_satisfied__"

let private inputs (values: int64 array) =
    Array.foldBack (fun n rest -> ElmList<int64>(n, rest)) values ElmList<int64>.Empty

let private fault (error: ElmFault) =
    let struct (line, column) = error.Start
    $"{error.Code}: {error.Found} at {error.Place}:{line}:{column}"

/// An implementation detail of the check host. It has no project loader and accepts only a generated replay image.
let worker image home methodName =
    try
        let context = new AssemblyLoadContext("isolated-property", true)

        use unload =
            { new IDisposable with
                member _.Dispose() = context.Unload() }

        use stream = File.OpenRead image
        let assembly = context.LoadFromStream stream

        let program =
            assembly.GetType("Image").GetConstructor(Type.EmptyTypes).Invoke([||]) :?> ElmImage

        let run =
            assembly.GetType(home).GetMethod(methodName).CreateDelegate<Func<ElmList<int64>, bool>>()

        let guard = assembly.GetType(home).GetMethod(methodName + "_eligible")

        let guard =
            if isNull guard then
                None
            else
                Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())

        let eager =
            try
                program.Start()
                None
            with :? ElmFault as error ->
                Some(fault error)

        Console.WriteLine "ready"
        let mutable line = Console.ReadLine()

        while not (isNull line) do
            let values = JsonSerializer.Deserialize<int64 array> line

            let failure =
                match eager with
                | Some error -> Some error
                | None ->
                    try
                        let values = inputs values

                        let admissible =
                            try
                                guard |> Option.forall (fun g -> g.Invoke values)
                            with :? ElmFault ->
                                false

                        if not admissible then Some discarded
                        elif run.Invoke values then None
                        else Some "returned False in compiled code"
                    with :? ElmFault as error ->
                        Some(fault error)

            Console.WriteLine(JsonSerializer.Serialize(failure |> Option.defaultValue ""))
            line <- Console.ReadLine()

        0
    with error ->
        Console.Error.WriteLine error.Message
        2

type internal Client(image: byte array, home: string, methodName: string, timeout: int) =
    let folder = Directory.CreateTempSubdirectory("termacy-replay-")
    let path = Path.Combine(folder.FullName, "Replay.dll")
    let child = new Process()
    let mutable failed = None
    let mutable started = false

    let stop () =
        if started then
            try
                if not child.HasExited then
                    child.Kill(true)
            with _ ->
                ()

            try
                child.WaitForExit()
            with _ ->
                ()

    let receive () =
        let next = child.StandardOutput.ReadLineAsync()

        if not (next.Wait timeout) then
            stop ()
            Error "compiled evaluation exceeded its per-property time limit; recursion or indirect calls need a bound"
        else
            match next.Result with
            | null -> Error "compiled evaluation stopped unexpectedly; recursion or indirect calls need a bound"
            | text -> Ok text

    do
        try
            File.WriteAllBytes(path, image)

            let host =
                match Environment.GetEnvironmentVariable "TERMACY_CHECKS_HOST" with
                | null
                | "" ->
                    Path.Combine(
                        AppContext.BaseDirectory,
                        if OperatingSystem.IsWindows() then
                            "termacy-elm.exe"
                        else
                            "termacy-elm"
                    )
                | value -> value

            let start = ProcessStartInfo()

            if OperatingSystem.IsWindows() then
                start.FileName <- host
            else
                start.FileName <- "/bin/sh"

                for arg in [ "-c"; "ulimit -c 0; exec \"$@\""; "check-replay"; host ] do
                    start.ArgumentList.Add arg

            for arg in [ "--internal-check-replay"; path; home; methodName ] do
                start.ArgumentList.Add arg

            start.RedirectStandardInput <- true
            start.RedirectStandardOutput <- true
            start.RedirectStandardError <- true
            start.UseShellExecute <- false
            start.Environment["DOTNET_GCHeapHardLimit"] <- "08000000"
            start.Environment["DOTNET_gcServer"] <- "0"
            start.Environment["COMPlus_DbgEnableMiniDump"] <- "0"
            child.StartInfo <- start
            started <- child.Start()

            if not started then
                failed <- Some "compiled replay worker did not start"
            else
                // Drain errors without retaining an attacker-controlled stack trace.
                child.ErrorDataReceived.Add(fun _ -> ())
                child.BeginErrorReadLine()

                match receive () with
                | Ok "ready" -> ()
                | Ok _ -> failed <- Some "compiled replay worker sent an invalid greeting"
                | Error reason -> failed <- Some reason
        with error ->
            failed <-
                Some(
                    "compiled replay worker unavailable; install termacy-elm or set TERMACY_CHECKS_HOST: "
                    + error.Message
                )

    member _.Attempt(values: int64 array) =
        match failed with
        | Some reason -> Error reason
        | None ->
            try
                child.StandardInput.WriteLine(JsonSerializer.Serialize values)
                child.StandardInput.Flush()

                match receive () with
                | Ok text ->
                    let failure = JsonSerializer.Deserialize<string> text
                    Ok(if String.IsNullOrEmpty failure then None else Some failure)
                | Error reason ->
                    failed <- Some reason
                    Error reason
            with error ->
                let reason = "compiled replay worker stopped: " + error.Message
                failed <- Some reason
                stop ()
                Error reason

    interface IDisposable with
        member _.Dispose() =
            stop ()
            child.Dispose()
            Directory.Delete(folder.FullName, true)
