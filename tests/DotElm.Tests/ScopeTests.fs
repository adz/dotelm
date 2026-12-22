/// What a library opens for a task is closed when the process that opened it ends, however it ends.
module DotElm.Tests.ScopeTests

open System
open System.Collections.Concurrent
open System.Threading
open System.Threading.Tasks
open DotElm
open DotElm.Core
open Xunit

type private Work = DotElm.Core.Work
type private Work<'a> = DotElm.Core.Task<string, 'a>

let private services = Services.None.With<IClock>(SimulatedClock())
let private succeed value : Work<'a> = Tasks.Succeed value
let private fail text : Work<'a> = Tasks.Fail text
let private andThen (next: 'a -> Work<'b>) (first: Work<'a>) : Work<'b> =
    Tasks.AndThen(
        { new Fn<'a, Work<'b>>() with
            member _.Call value = next value
        },
        first
    )
let private scoped (work: Work<'a>) : Work<'a> = Task<_, _>(Axial.Flow.scoped work.Flow)
let private sleep milliseconds : Work<Unit> = Tasks.Sleep milliseconds
let private spawn (work: Work<'a>) : Work<Process> = Tasks.Spawn work
let private kill id : Work<Unit> = Tasks.Kill id

type private Log() =
    let lines = ConcurrentQueue<string>()
    member _.Add line = lines.Enqueue line
    member _.Lines = List.ofSeq lines
    member this.Say line : Work<Unit> =
        Work.Now(fun _ ->
            this.Add line
            Unit())
    /// Opening and closing each take a while, as they do for a connection.
    member this.Open name : Work<string> =
        Work.Open(
            (fun _ _ -> task {
                do! Task.Yield()
                this.Add("open " + name)
                return Result<string, string>.Ok name :> Result<string, string>
            }),
            fun name -> task {
                do! Task.Delay 5
                this.Add("close " + name)
            }
        )

let private run (work: Work<'a>) =
    match (Work.Run(work, services)).GetAwaiter().GetResult() with
    | :? Result<string, 'a>.Ok as good -> Ok good.Item0
    | :? Result<string, 'a>.Err as bad -> Error bad.Item0
    | _ -> failwith "no result"

[<Fact>]
let ``everything opened is closed once, the last first, before the result is given`` () =
    let log = Log()
    let steps = log.Open "a" |> andThen (fun _ -> log.Open "b") |> andThen (fun _ -> log.Say "use")
    Assert.Equal(Ok(Unit()), run steps)
    Assert.Equal<string list>([ "open a"; "open b"; "use"; "close b"; "close a" ], log.Lines)

[<Fact>]
let ``a failure closes too, and what could not be opened is not closed`` () =
    let log = Log()
    let refused: Work<string> =
        Work.Open(
            (fun _ _ -> Task.FromResult(Result<string, string>.Err "refused" :> Result<string, string>)),
            fun _ ->
                log.Add "close nothing"
                Task.CompletedTask
        )
    Assert.Equal(Error "refused", run (log.Open "a" |> andThen (fun _ -> refused)))
    Assert.Equal<string list>([ "open a"; "close a" ], log.Lines)

[<Fact>]
let ``a scope closes its own before the next step, and leaves the rest open`` () =
    let log = Log()
    let inner ending = log.Open "inner" |> andThen (fun _ -> ending) |> scoped
    let steps ending = log.Open "outer" |> andThen (fun _ -> inner ending) |> andThen (fun _ -> log.Say "after")
    run (steps (succeed (Unit()))) |> ignore
    let closed = [ "open outer"; "open inner"; "close inner"; "after"; "close outer" ]
    Assert.Equal<string list>(closed, log.Lines)
    Assert.Equal(Error "no", run (steps (fail "no")))
    Assert.Equal<string list>(closed @ [ "open outer"; "open inner"; "close inner"; "close outer" ], log.Lines)

[<Fact>]
let ``each process closes what it opened itself`` () =
    let log = Log()
    let child = log.Open "child" |> andThen (fun _ -> log.Say "child works")
    let steps =
        log.Open "parent"
        |> andThen (fun _ -> spawn child)
        |> andThen (fun _ -> sleep 1000)
        |> andThen (fun _ -> log.Say "parent goes on")
    run steps |> ignore
    Assert.Equal<string list>(
        [ "open parent"; "open child"; "child works"; "close child"; "parent goes on"; "close parent" ],
        log.Lines
    )

[<Fact>]
let ``whoever stops a process goes on only once it has closed everything`` () =
    let log = Log()
    let child = log.Open "child" |> andThen (fun _ -> sleep 1e9) |> andThen (fun _ -> log.Say "never")
    let steps =
        spawn child
        |> andThen (fun id -> sleep 1000 |> andThen (fun _ -> kill id))
        |> andThen (fun _ -> log.Say "stopped")
    run steps |> ignore
    Assert.Equal<string list>([ "open child"; "close child"; "stopped" ], log.Lines)

[<Fact>]
let ``stopping waits for the work that still uses what is open`` () =
    let log = Log()
    let using: Work<Unit> =
        Work.Start(fun _ stop -> task {
            try
                do! Task.Delay(Timeout.Infinite, stop)
            with :? OperationCanceledException ->
                do! Task.Delay 20
                log.Add "let go"
            return Result<string, Unit>.Ok(Unit()) :> Result<string, Unit>
        })
    let child = log.Open "child" |> andThen (fun _ -> using)
    let started = TaskCompletionSource()
    let steps =
        spawn child
        |> andThen (fun id ->
            // Real time, so that the child is in the middle of its work.
            let wait: Work<Unit> =
                Work.Start(fun _ _ -> task {
                    while log.Lines.IsEmpty do
                        do! Task.Delay 1
                    do! Task.Delay 20
                    return Result<string, Unit>.Ok(Unit()) :> Result<string, Unit>
                })
            wait |> andThen (fun _ -> kill id))
        |> andThen (fun _ -> log.Say "stopped")
    started.SetResult()
    run steps |> ignore
    Assert.Equal<string list>([ "open child"; "let go"; "close child"; "stopped" ], log.Lines)

[<Fact>]
let ``what is opened just as its process is stopped is closed`` () =
    let log = Log()
    let gate = TaskCompletionSource()
    let slow: Work<string> =
        Work.Open(
            (fun _ _ -> task {
                do! gate.Task
                log.Add "open late"
                return Result<string, string>.Ok "late" :> Result<string, string>
            }),
            fun _ ->
                log.Add "close late"
                Task.CompletedTask
        )
    let release: Work<Unit> =
        Work.Now(fun _ ->
            Task.Delay(20).ContinueWith(fun (_: Task) -> gate.SetResult()) |> ignore
            Unit())
    // Real time, so that the other process has begun to open it.
    let wait: Work<Unit> =
        Work.Start(fun _ _ -> task {
            do! Task.Delay 20
            return Result<string, Unit>.Ok(Unit()) :> Result<string, Unit>
        })
    let steps =
        spawn slow
        |> andThen (fun id ->
            wait |> andThen (fun _ -> log.Say "go") |> andThen (fun _ -> release) |> andThen (fun _ -> kill id))
        |> andThen (fun _ -> log.Say "stopped")
    run steps |> ignore
    Assert.Equal<string list>([ "go"; "open late"; "close late"; "stopped" ], log.Lines)

[<Fact>]
let ``the end of the whole run closes what other processes have open`` () =
    let log = Log()
    let child = log.Open "child" |> andThen (fun _ -> sleep 1e9)
    run (spawn child |> andThen (fun _ -> sleep 1000)) |> ignore
    Assert.Equal<string list>([ "open child"; "close child" ], log.Lines)
    use stop = new CancellationTokenSource()
    let halt = Work.Now(fun _ -> stop.Cancel()) |> andThen (fun () -> sleep 1000)
    let stopped = Work.Run(log.Open "main" |> andThen (fun _ -> halt), services, stop.Token)
    Assert.ThrowsAny<OperationCanceledException>(fun () -> stopped.GetAwaiter().GetResult() |> ignore) |> ignore
    Assert.Equal<string list>([ "open child"; "close child"; "open main"; "close main" ], log.Lines)

[<Fact>]
let ``a fault closes, and trouble while closing is reported after the rest is closed`` () =
    let log = Log()
    let stubborn: Work<string> =
        Work.Open(
            (fun _ _ -> Task.FromResult(Result<string, string>.Ok "x" :> Result<string, string>)),
            fun _ -> Task.FromException(InvalidOperationException "will not close")
        )
    let steps = log.Open "a" |> andThen (fun _ -> stubborn)
    let trouble = Assert.Throws<InvalidOperationException>(fun () -> run steps |> ignore)
    Assert.Equal("will not close", trouble.Message)
    let broken = log.Open "b" |> andThen (fun _ -> raise (ArithmeticException "bug"): Work<Unit>)
    Assert.Throws<ArithmeticException>(fun () -> run broken |> ignore) |> ignore
    Assert.Equal<string list>([ "open a"; "close a"; "open b"; "close b" ], log.Lines)
    let both = stubborn |> andThen (fun _ -> raise (ArithmeticException "bug"): Work<Unit>)
    let all = Assert.Throws<AggregateException>(fun () -> run both |> ignore)
    Assert.Equal<string list>([ "bug"; "will not close" ], [ for error in all.InnerExceptions -> error.Message ])
