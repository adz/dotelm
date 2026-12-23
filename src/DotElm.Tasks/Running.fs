/// How Elm's tasks and programs run: as Axial flows. A program's logic runs alone, one message at a time, and
/// everything else beside it. With a clock that skips, one thread does it all, in an order that nothing else decides.
namespace DotElm.Core

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Runtime.CompilerServices
open System.Runtime.ExceptionServices
open System.Threading
open System.Threading.Tasks
open Axial
open DotElm
open DotElm.Core

/// Ends a process without a result, for work that nothing can follow, such as a download.
type EndsHereException() =
    inherit Exception "This process has ended."

/// Runs tasks one at a time in the order they came, whoever's thread that is on.
type internal OneByOne() =
    inherit TaskScheduler()
    let ready = ConcurrentQueue<Task>()
    let signal = new SemaphoreSlim 0
    member _.Arrival: Task = signal.WaitAsync()
    /// Runs all there is, and says whether there was any.
    member this.Drain() =
        let mutable any = false
        let mutable next = null
        while ready.TryDequeue &next do
            any <- true
            this.TryExecuteTask next |> ignore
        any
    override _.QueueTask task =
        ready.Enqueue task
        if signal.CurrentCount = 0 then signal.Release() |> ignore
    override _.TryExecuteTaskInline(_, _) = false
    override _.GetScheduledTasks() = ready

/// What a task may use of the world outside. An Axial flow reads it with `Flow.envWith`.
[<Sealed>]
type World internal (services: Services, owner: Process) =
    member _.Services = services
    member _.Get<'T when 'T: not struct>() = services.Get<'T>()
    member _.Has<'T when 'T: not struct>() = services.Has typeof<'T>
    /// The same world with one more thing in it, for work that is done with `Flow.localEnv`.
    member _.With<'T when 'T: not struct>(service: 'T) = World(services.With<'T> service, owner)
    member internal _.Process = owner

/// Elm's `Process.Id`: one line of work, with what it has open.
and [<Sealed>] Process internal (run: Run, stopsWithRun: bool) =
    inherit ElmValue()
    let stop = new CancellationTokenSource()
    // Not a linked source, which the run would hold on to for as long as it lasts.
    let link =
        if stopsWithRun then
            (run.Stop: CancellationToken)
                .UnsafeRegister((fun source -> (source :?> CancellationTokenSource).Cancel()), stop)
        else
            new CancellationTokenRegistration()
    let settled = TaskCompletionSource()
    let mutable waits = 0
    member internal _.Run = run
    member internal _.Stop: CancellationToken = stop.Token
    /// Done once everything the process opened is closed.
    member internal _.Settled = settled.Task
    member internal _.Cancel() = if not settled.Task.IsCompleted then stop.Cancel()
    /// The process is over, or nobody waits for it any more.
    member internal _.Settle() =
        link.Unregister() |> ignore
        if settled.TrySetResult() then run.Left()
    /// Waits for something that happens in this run, such as a timer. While all do, the clock may move.
    member internal _.Await(inside: Task) : Task = task {
        if Interlocked.Increment &waits = 1 then run.Waits 1
        try
            do! inside
        finally
            if Interlocked.Decrement &waits = 0 then run.Waits -1
    }
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

/// One run of a program or a task, from its start until nothing is left of it.
and [<Sealed>] Run(services: Services, outer: CancellationToken) =
    let clock = if services.Has typeof<IClock> then services.Get<IClock>() else null
    let skipping =
        match clock with
        | :? ISkippingClock as clock -> clock
        | _ -> null
    let simulated = not (isNull skipping)
    let all = CancellationTokenSource.CreateLinkedTokenSource outer
    let oneByOne = OneByOne()
    let logic =
        if simulated then
            oneByOne :> TaskScheduler
        else
            ConcurrentExclusiveSchedulerPair(TaskScheduler.Default).ExclusiveScheduler
    let beside = TaskFactory(if simulated then oneByOne :> TaskScheduler else TaskScheduler.Default)
    let alone = TaskFactory logic
    let context = ExecutionContext.Capture()
    let troubles = ConcurrentQueue<exn>()
    let finished = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)
    let sleeping = PriorityQueue<TaskCompletionSource, struct (float * int64)>()
    let mutable order = 0L
    // What is not over: processes, and work for the logic.
    let mutable alive = 0
    let mutable processes = 0
    let mutable waiting = 0

    member _.Services = services
    member internal _.Stop: CancellationToken = all.Token
    member internal _.Troubles = troubles

    member private _.Leave() = if Interlocked.Decrement &alive = 0 then finished.TrySetResult() |> ignore

    member internal this.Left() =
        Interlocked.Decrement &processes |> ignore
        this.Leave()

    member internal _.Waits change = Interlocked.Add(&waiting, change) |> ignore

    /// Ends the run: whatever still goes on is stopped, and closes what it has open.
    member internal _.Finish() = all.Cancel()

    member private this.Trouble error =
        troubles.Enqueue error
        this.Finish()

    /// Does something alone, after what was asked before. Only here a program's model changes.
    member this.Post(work: Action) =
        Interlocked.Increment &alive |> ignore
        alone.StartNew(fun () ->
            try
                try
                    if not all.IsCancellationRequested then work.Invoke()
                with error ->
                    this.Trouble error
            finally
                this.Leave())
        |> ignore

    /// Finishes after so many milliseconds of the program's clock.
    member internal _.Sleep(milliseconds: float, stop: CancellationToken) : Task =
        let due = clock.Passed + Math.Max(milliseconds, 0.)
        if not simulated then
            clock.Until(due, stop)
        else
            let wake = TaskCompletionSource()
            order <- order + 1L
            sleeping.Enqueue(wake, struct (due, order))
            task {
                use _ = stop.Register(fun () -> wake.TrySetCanceled stop |> ignore)
                do! wake.Task
            }

    member private this.End(owner: Process, exit: Exit<'A, 'X>, ended: Action<Exit<'A, 'X>>) =
        let faults =
            match exit with
            | Exit.Success _ -> []
            | Exit.Failure cause -> Cause.defects cause
        match faults |> List.filter (fun error -> not (error :? EndsHereException)) with
        | [] when faults.IsEmpty && not (isNull ended) ->
            match exit with
            | Exit.Failure cause when (Cause.failures cause).IsEmpty -> ()
            | _ -> ended.Invoke exit
        | [] -> ()
        | errors -> errors |> List.iter this.Trouble
        owner.Settle()

    /// Starts a process beside whoever asks. With a clock that skips there is one thread, and it runs up to where it
    /// first waits, as in Elm.
    member internal this.Launch
        (work: Flow<World, 'X, 'A>, fromLogic, stopsWithRun, over: Process -> Exit<'A, 'X> -> unit)
        =
        Interlocked.Increment &alive |> ignore
        Interlocked.Increment &processes |> ignore
        let owner = Process(this, stopsWithRun)
        let work = if isNull clock then work else work |> Flow.withClock (ProcessClock(owner, clock))
        let start _ =
            let running = work.StartAsValueTask(World(services, owner), owner.Stop)
            if running.IsCompleted then
                over owner running.Result
            else
                task {
                    let! exit = running
                    over owner exit
                }
                |> ignore
        if fromLogic || not simulated || not (RuntimeHelpers.TryEnsureSufficientExecutionStack()) then
            beside.StartNew(fun () -> ExecutionContext.Run(context, start, null)) |> ignore
        else
            ExecutionContext.Run(context, start, null)
        owner

    member internal this.Spawn(work: Flow<World, 'X, 'A>, fromLogic, ended: Action<Exit<'A, 'X>>) : Process =
        this.Launch(work, fromLogic, true, (fun owner exit -> this.End(owner, exit, ended)))

    /// Does work in a process of its own for at most so long, and then for as long again as `patience` says once it was
    /// told to stop. Work that still goes on is left behind: .NET cannot end it, and nothing waits for it.
    member internal this.Within(milliseconds, patience: float, work: Flow<World, 'X, 'A>, asker: Process, stop) = task {
        let mutable result = ValueNone
        let over (owner: Process) exit =
            result <- ValueSome exit
            owner.Settle()
        let child = this.Launch(work, false, false, over)
        use _ = (stop: CancellationToken).Register(fun () -> child.Cancel())
        use inTime = new CancellationTokenSource()
        let late = this.Sleep(milliseconds, inTime.Token)
        // A clock that skips does not move while something calculates.
        let stuck = if simulated then RealTime.after 10_000. inTime.Token else late
        do! asker.Await(Task.WhenAny(child.Settled, late, stuck))
        let finished = child.Settled.IsCompleted
        if not finished then
            child.Cancel()
            let! _ = Task.WhenAny(child.Settled, RealTime.after patience inTime.Token)
            child.Settle()
        inTime.Cancel()
        return if finished then result else ValueNone
    }

    /// Does all of it at once, each in a process of its own. The first that fails stops the others. It ends once all
    /// have closed what they had open.
    member internal this.Together(works: Flow<World, 'X, 'A> list, asker: Process, stop: CancellationToken) = task {
        let failed = TaskCompletionSource<Exit<'A, 'X>>(TaskCreationOptions.RunContinuationsAsynchronously)
        let over (owner: Process) exit =
            match exit with
            | Exit.Success _ -> ()
            | Exit.Failure _ -> failed.TrySetResult exit |> ignore
            owner.Settle()
        let children = works |> List.map (fun work -> this.Launch(work, false, false, over))
        let stopAll () = children |> List.iter _.Cancel()
        use _ = stop.Register stopAll
        let all = Task.WhenAll(children |> List.map _.Settled)
        let! _ = asker.Await(Task.WhenAny(all, failed.Task))
        if failed.Task.IsCompleted then stopAll ()
        do! asker.Await all
        if failed.Task.IsCompleted then
            let! exit = failed.Task
            return ValueSome exit
        else
            return ValueNone
    }

    /// Starts work beside the logic, which is told its result.
    member this.Start(work: Task<'X, 'A>, ended: Action<'A>) =
        this.Spawn(
            work.Flow,
            true,
            fun exit ->
                match exit with
                | Exit.Success value -> this.Post(fun () -> ended.Invoke value)
                | Exit.Failure _ -> ()
        )
        |> ignore

    /// The next sleeper that still wants to wake.
    member private _.NextSleeper() =
        let mutable wake = null
        let mutable found = Unchecked.defaultof<struct (float * int64)>
        while sleeping.TryDequeue(&wake, &found) && wake.Task.IsCompleted do
            wake <- null
        if isNull wake then
            ValueNone
        else
            let struct (due, _) = found
            ValueSome struct (wake, due)

    member private this.Simulate() : Task = task {
        while not finished.Task.IsCompleted do
            if not (oneByOne.Drain()) then
                if Volatile.Read &processes > Volatile.Read &waiting then
                    // Something outside takes real time.
                    do! oneByOne.Arrival
                else
                    match this.NextSleeper() with
                    | ValueSome struct (wake, due) ->
                        skipping.MoveTo due
                        wake.TrySetResult() |> ignore
                    // All wait for each other.
                    | ValueNone when not all.IsCancellationRequested -> this.Finish()
                    | ValueNone -> do! oneByOne.Arrival
    }

    /// Waits until nothing is left, and tells what went wrong.
    member this.Completion() : Task = task {
        use all = all
        if simulated then do! Task.Run(fun () -> this.Simulate()) else do! finished.Task
        match List.ofSeq troubles with
        | [] -> ()
        | [ one ] -> ExceptionDispatchInfo.Throw one
        | several -> raise (AggregateException several)
    }

/// Axial's own functions tell the program's time too.
and internal ProcessClock(owner: Process, clock: IClock) =
    interface Axial.IClock with
        member _.UtcNow() = DateTimeOffset.UnixEpoch.AddMilliseconds clock.Now
        member _.Elapsed() = TimeSpan.FromMilliseconds(clock.Passed: float)
        member _.Sleep(delay, stop) = owner.Await(owner.Run.Sleep(delay.TotalMilliseconds, stop))

/// Elm's `Task x a`: a description of work, as an Axial flow. Making one does nothing.
and [<Sealed>] Task<'X, 'A>(flow: Flow<World, 'X, 'A>) =
    inherit ElmValue()
    member _.Flow = flow
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

    /// Does the work. Whatever it started and left running is stopped, and everything is closed before this ends.
    member _.Start
        (services: Services, stop: CancellationToken)
        : System.Threading.Tasks.Task<Microsoft.FSharp.Core.Result<'A, 'X>> =
        task {
            let run = Run(services, stop)
            let mutable result = ValueNone
            let ended (exit: Exit<'A, 'X>) =
                result <-
                    match exit with
                    | Exit.Success value -> ValueSome(Ok value)
                    | Exit.Failure cause -> ValueSome(Error (Cause.failures cause).Head)
                run.Finish()
            run.Spawn(flow, true, ended) |> ignore
            do! run.Completion()
            match result with
            | ValueSome result -> return result
            | ValueNone ->
                stop.ThrowIfCancellationRequested()
                return
                    raise (
                        InvalidOperationException "The work can never end: it waits for something that will not happen."
                    )
        }

    interface IElmProgram with
        /// A failure is written to the error output, and gives the exit code 1.
        member this.Run(services, stop) = task {
            match! this.Start(services, stop) with
            | Ok _ -> return 0
            | Error problem ->
                do! Console.Error.WriteLineAsync(Display.Of problem)
                return 1
        }

/// The flows that Elm's own functions and C# libraries are made from.
[<AbstractClass; Sealed>]
type Flows =
    static member Then(next: Fn<'A, Task<'X, 'B>>, first: Task<'X, 'A>) : Task<'X, 'B> =
        Task<_, _>(first.Flow |> Flow.bind (fun value -> (next.Call value).Flow))
    static member Else(next: Fn<'X, Task<'Y, 'A>>, first: Task<'X, 'A>) : Task<'Y, 'A> =
        Task<_, _>(first.Flow |> Flow.recover (fun problem -> (next.Call problem).Flow))
    /// A stopped process goes no further than its next step. Axial leaves it to each step to look.
    static member private Going() : Flow<World, 'X, unit> = Flow.ensureNotCanceled
    static member Succeed(value: 'A) : Task<'X, 'A> = Task<_, _>(Flows.Going() |> Flow.map (fun () -> value))
    static member Fail(problem: 'X) : Task<'X, 'A> =
        Task<_, _>(Flows.Going() |> Flow.bind (fun () -> Flow.fail problem))
    static member Now(work: Func<World, 'A>) : Task<'X, 'A> =
        Task<_, _>(Flows.Going() |> Flow.bind (fun () -> Flow.envWith work.Invoke))

    static member private Outside
        (work: Func<World, CancellationToken, System.Threading.Tasks.Task<Microsoft.FSharp.Core.Result<'A, 'X>>>)
        =
        Flow.env |> Flow.bind (fun world -> Flow.fromTaskResult (fun stop -> work.Invoke(world, stop)))
    static member private Checked(work: Flow<World, 'X, 'A>) : Task<'X, 'A> =
        Task<_, _>(work |> Flow.bind (fun value -> Flows.Going() |> Flow.map (fun () -> value)))

    /// Work of .NET's own kind. It has to stop when its token says so, and is waited for until it does.
    static member Start
        (work: Func<World, CancellationToken, System.Threading.Tasks.Task<Microsoft.FSharp.Core.Result<'A, 'X>>>)
        : Task<'X, 'A> =
        Flows.Checked(Flows.Outside work)

    /// Closes what was opened when the scope around it ends, or its process.
    static member Open
        (
            open': Func<World, CancellationToken, System.Threading.Tasks.Task<Microsoft.FSharp.Core.Result<'A, 'X>>>,
            close: Func<'A, System.Threading.Tasks.Task>
        ) : Task<'X, 'A> =
        let release value = Flow.fromTask (fun _ -> task { do! close.Invoke value })
        // Whether to go on is asked only once closing is arranged.
        Flows.Checked(Flow.scopeResource (Resource.create (Flows.Outside open') release))

    static member Spawn(work: Task<'X, 'A>) : Task<'Y, Process> =
        Task<_, _>(Flow.envWith (fun (world: World) -> world.Process.Run.Spawn(work.Flow, false, null)))

    static member SpawnIgnored(work: Task<'X, 'A>) : Task<'Y, Unit> =
        Task<_, _>(
            Flow.envWith (fun (world: World) ->
                world.Process.Run.Spawn(work.Flow, false, null) |> ignore
                Unit())
        )

    /// Goes on once the process has closed everything.
    static member Kill(other: Process) : Task<'X, Unit> =
        Task<_, _>(
            Flow.env
            |> Flow.bind (fun (world: World) ->
                Flow.fromTask (fun stop -> task {
                    other.Cancel()
                    do! world.Process.Await(other.Settled.WaitAsync stop)
                    return Unit()
                }))
        )
    static member Sleep(milliseconds: float) : Task<'X, Unit> =
        Task<_, _>(
            Flow.env
            |> Flow.bind (fun (world: World) ->
                Flow.fromTask (fun stop -> task {
                    do! world.Process.Await(world.Process.Run.Sleep(milliseconds, stop))
                    return Unit()
                }))
        )

    /// Work in a process of its own that still sees what its asker does, also what `World.With` added.
    static member private Seeing(asker: World, work: Task<'X, 'A>) : Flow<World, 'X, 'A> =
        work.Flow |> Flow.localEnv (fun (own: World) -> World(asker.Services, own.Process))

    /// Does work for at most so long. After that the answer is nothing: the work is told to stop, gets `patience`
    /// milliseconds for that, and is left behind.
    static member Within(milliseconds: float, patience: float, work: Task<'X, 'A>) : Flow<World, 'X, 'A voption> =
        Flow.env
        |> Flow.bind (fun (world: World) ->
            Flow.fromTask (fun stop ->
                world.Process.Run.Within(milliseconds, patience, Flows.Seeing(world, work), world.Process, stop)))
        |> Flow.bind (function
            | ValueSome(Exit.Success value) -> Flow.succeed (ValueSome value)
            | ValueSome(Exit.Failure cause) -> Flow.ofExit (Exit.Failure cause)
            | ValueNone -> Flow.succeed ValueNone)

    /// Waits for something that another part of this program does. While all wait, a clock that skips may move.
    static member Waiting(work: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        Flow.env
        |> Flow.bind (fun (world: World) ->
            Flow.fromTask (fun stop -> task {
                let work = work.StartAsValueTask(world, stop).AsTask()
                do! world.Process.Await work
                return! work
            }))
        |> Flow.bind Flow.ofExit

    /// Tells a process to stop, and does not wait for it.
    static member Stop(other: Process) : unit = other.Cancel()

    /// Does all of it at once. The first that fails stops the others, and is the failure of the whole.
    static member Together(works: Task<'X, Unit> list) : Task<'X, Unit> =
        Task<_, _>(
            Flow.env
            |> Flow.bind (fun (world: World) ->
                let works = works |> List.map (fun work -> Flows.Seeing(world, work))
                Flow.fromTask (fun stop -> world.Process.Run.Together(works, world.Process, stop)))
            |> Flow.bind (function
                | ValueSome exit -> Flow.ofExit exit
                | ValueNone -> Flow.succeed (Unit()))
        )

    /// A long calculation, on a thread of its own.
    static member Calculate(work: Func<'A>) : Task<'X, 'A> =
        Task<_, _>(Flow.delay (fun () -> Flow.succeed (work.Invoke())) |> Flow.runOn RunOn.DedicatedThread)

    /// Work that is done to its end although the process is or was stopped, such as leaving things as they should be.
    static member Unstoppable(work: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        Flow.delay (fun () ->
            let result = ref (Exit.Failure Cause.Interrupt)
            let keep exit = result.Value <- exit
            let all = work |> Flow.exit |> Flow.map keep
            // Axial runs what is to be done at an exit without the cancellation.
            Flow.succeed () |> Flow.onExit (fun _ -> all) |> Flow.bind (fun () -> Flow.ofExit result.Value))

    /// Starts some work each time a period has gone by, for ever.
    static member Every(period: float, work: Task<'N, Unit>) : Task<'X, 'A> =
        let rec again () =
            (Flows.Sleep period: Task<'X, Unit>).Flow
            |> Flow.bind (fun _ -> (Flows.Spawn work: Task<'X, Process>).Flow)
            |> Flow.bind (fun _ -> again ())
        Task<_, _>(Flow.delay again)
