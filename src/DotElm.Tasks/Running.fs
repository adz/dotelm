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

/// Decides, with a clock that skips, which of the things that are ready goes first. The same seed decides the same.
/// Without one they go in the order they came.
[<Sealed>]
type Seed(number: int64) =
    static let mutable isUsed = false
    // SplitMix64, and not .NET's `Random`: a seed must mean the same on every computer and with every .NET.
    let mutable state = uint64 number
    let next () =
        state <- state + 0x9E3779B97F4A7C15UL
        let one = (state ^^^ (state >>> 30)) * 0xBF58476D1CE4E5B9UL
        let two = (one ^^^ (one >>> 27)) * 0x94D049BB133111EBUL
        two ^^^ (two >>> 31)
    do Volatile.Write(&isUsed, true)
    /// Whether this process has had a seed at all. Asking each run at each step costs a program without one a third of
    /// its speed.
    static member internal IsUsed = isUsed
    member _.Number = number
    /// A number below the limit.
    member _.Pick(limit: int) = int (next () % uint64 limit)
    member internal _.Any() = int64 (next () >>> 1)

/// The power of a simulated computer, which can go off before any change that a simulated service makes.
[<Sealed>]
type Power(seed: Seed) =
    let mutable steps = 0
    let mutable cutAt = Int32.MaxValue
    let restarts = List<Action>()
    let story = List<string>()
    let whenOff = List<TaskCompletionSource>()
    let mutable isTold = false
    let tell () =
        if not isTold then story.Add "the power goes off"
        isTold <- true
    /// Decides what happens when things go wrong.
    member _.Seed = seed
    /// How many changes were begun.
    member _.Steps = steps
    member _.IsOff = steps >= cutAt
    /// The power goes off as soon as so many changes were made since the beginning.
    member _.CutAt
        with set step = cutAt <- step
    /// What happened, for whoever has to understand a failure.
    member _.Story = story
    /// Completes when the power goes off.
    member _.Off(stop: CancellationToken) : System.Threading.Tasks.Task =
        // Without the option that goes on by way of the thread pool, which a run on one thread cannot see.
        let off = TaskCompletionSource()
        stop.Register(fun () -> off.TrySetCanceled stop |> ignore) |> ignore
        whenOff.Add off
        off.Task
    /// Nothing goes on when the power is off.
    member _.Check() = if steps >= cutAt then raise (IO.IOException "The computer is off.")
    /// A service says this before each change that it makes. It fails when the power is off.
    member this.Step(what: string) =
        this.Check()
        story.Add what
        steps <- steps + 1
        if this.IsOff then
            tell ()
            for off in whenOff.ToArray() do
                off.TrySetResult() |> ignore
            whenOff.Clear()
    /// What a service does when the computer starts again.
    member _.WhenRestarted work = restarts.Add work
    member _.Restart() =
        for work in restarts do
            work.Invoke()
        cutAt <- Int32.MaxValue
        tell ()
        isTold <- false
        story.Add "the computer starts again"

/// Runs what is ready one at a time, whoever's thread that is on: in the order it came, or in the one of a seed.
type internal Turns(seed: Seed voption) =
    let inOrder = ConcurrentQueue<Action>()
    let ready = List<Action>()
    // What was ready when work of the simulation began on another thread. It waits until that is back.
    let held = Stack<Action array>()
    let signal = new SemaphoreSlim 0
    let picked (seed: Seed) =
        lock ready (fun () ->
            if ready.Count = 0 then
                null
            else
                // Where there is no choice the seed isn't used. Outside work comes back in one turn or in several,
                // which depends on how long it takes.
                let at = if ready.Count = 1 then 0 else seed.Pick ready.Count
                let work = ready[at]
                ready[at] <- ready[ready.Count - 1]
                ready.RemoveAt(ready.Count - 1)
                work)
    let next () =
        match seed with
        | ValueSome seed -> picked seed
        | ValueNone ->
            match inOrder.TryDequeue() with
            | true, work -> work
            | _ -> null
    member _.Arrival: Task = signal.WaitAsync()
    member _.IsHolding = lock ready (fun () -> held.Count > 0)
    member _.Hold() =
        lock ready (fun () ->
            held.Push(ready.ToArray())
            ready.Clear())
    member _.LetGo() = lock ready (fun () -> ready.AddRange(held.Pop()))
    member _.Add work =
        if seed.IsSome then lock ready (fun () -> ready.Add work) else inOrder.Enqueue work
        if signal.CurrentCount = 0 then signal.Release() |> ignore
    /// Runs all there is, and says whether there was any.
    member _.Drain() =
        let mutable any = false
        let mutable work = next ()
        while not (isNull work) do
            any <- true
            work.Invoke()
            work <- next ()
        any

/// Hands tasks to the turns. With `inLine` they stay in the order they came, though others may go between them.
type internal OneByOne(turns: Turns, inLine: bool) =
    inherit TaskScheduler()
    let line = ConcurrentQueue<Task>()
    member private this.Do task = this.TryExecuteTask task |> ignore
    member private this.DoFirst() =
        match line.TryDequeue() with
        | true, first -> this.Do first
        | _ -> ()
    override this.QueueTask task =
        if inLine then
            line.Enqueue task
            turns.Add(fun () -> this.DoFirst())
        else
            turns.Add(fun () -> this.Do task)
    override _.TryExecuteTaskInline(_, _) = false
    override _.GetScheduledTasks() = Seq.empty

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
    let mutable isWaiting = false
    /// What was left behind may wait for long. The clock must not take it for a process that still counts.
    let count change =
        lock settled (fun () ->
            waits <- waits + change
            let now = waits > 0 && not settled.Task.IsCompleted
            if now <> isWaiting then
                isWaiting <- now
                run.Waits(if now then 1 else -1))
    member internal _.Run = run
    member internal _.Stop: CancellationToken = stop.Token
    /// Done once everything the process opened is closed.
    member internal _.Settled = settled.Task
    member internal _.Cancel() = if not settled.Task.IsCompleted then stop.Cancel()
    /// The process is over, or nobody waits for it any more.
    member internal _.Settle() =
        link.Unregister() |> ignore
        if settled.TrySetResult() then
            count 0
            run.Left()
    /// Waits for something that happens in this run, such as a timer. While all do, the clock may move.
    member internal _.Await(inside: Task) : Task = task {
        count 1
        try
            do! inside
        finally
            count -1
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
    let decided = if simulated && services.Has typeof<Seed> then ValueSome(services.Get<Seed>()) else ValueNone
    let turns = Turns decided
    let logic =
        if simulated then
            OneByOne(turns, true) :> TaskScheduler
        else
            ConcurrentExclusiveSchedulerPair(TaskScheduler.Default).ExclusiveScheduler
    let beside = TaskFactory(if simulated then OneByOne(turns, false) :> TaskScheduler else TaskScheduler.Default)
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
    /// Whether a seed decides the order. Then others may go first at every step.
    member internal _.IsOrdered = decided.IsSome
    member internal _.Turns = turns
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
            order <-
                match decided with
                | ValueSome decided -> decided.Any()
                | ValueNone -> order + 1L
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
        if fromLogic || not simulated || decided.IsSome || not (RuntimeHelpers.TryEnsureSufficientExecutionStack()) then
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
            // The work may have to wait for something to close what it has open, also when time is simulated.
            let patient = if simulated then this.Sleep(patience, inTime.Token) else RealTime.after patience inTime.Token
            do! asker.Await(Task.WhenAny(child.Settled, patient, stuck))
            child.Settle()
        inTime.Cancel()
        return if finished then result else ValueNone
    }

    /// Does all of it at once, each in a process of its own. The first that fails stops the others. It ends once all
    /// have closed what they had open.
    member internal this.Together(works: Flow<World, 'X, 'A> list, asker: Process, stop: CancellationToken) = task {
        // With that option `WhenAny` goes on by way of .NET's thread pool, which a run on one thread cannot see.
        let later = if simulated then TaskCreationOptions.None else TaskCreationOptions.RunContinuationsAsynchronously
        let failed = TaskCompletionSource<Exit<'A, 'X>> later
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

    /// Starts processes that are over before whoever asks has closed what was opened earlier. The second part waits for
    /// those that still go on, for so many milliseconds. Then it stops them, and waits as long again.
    member internal this.Group(patience: float, asker: Process) =
        // By number, so that a seed stops them in the same order each time.
        let members = ConcurrentDictionary<int64, Process>()
        let mutable started = 0L
        let start (work: Flow<World, 'X, 'A>) =
            let number = Interlocked.Increment &started
            let over (owner: Process) exit =
                this.End(owner, exit, null)
                members.TryRemove number |> ignore
            let owner = this.Launch(work, false, true, over)
            members[number] <- owner
            // It may have been over before it was written down.
            if owner.Settled.IsCompleted then members.TryRemove number |> ignore
        let settled () : Task = task {
            use inTime = new CancellationTokenSource()
            let late = if simulated then this.Sleep(patience, inTime.Token) else RealTime.after patience inTime.Token
            do! asker.Await(Task.WhenAny(Task.WhenAll(members.Values |> Seq.map _.Settled), late))
            inTime.Cancel()
        }
        let finish () : Task = task {
            if not members.IsEmpty then do! settled ()
            if not members.IsEmpty then
                for KeyValue(_, owner) in members |> Seq.sortBy _.Key do
                    owner.Cancel()
                do! settled ()
        }
        start, finish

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
            if not (turns.Drain()) then
                if Volatile.Read &processes > Volatile.Read &waiting then
                    // Something outside takes real time. Its end comes at another moment in each run.
                    if decided.IsSome && not turns.IsHolding && not all.IsCancellationRequested then
                        this.Trouble(
                            InvalidOperationException
                                "With a seed, nothing may wait for the real world, as a file, a network or another \
                                 thread. Give the program a simulated service for it."
                        )
                    do! turns.Arrival
                else
                    match this.NextSleeper() with
                    | ValueSome struct (wake, due) ->
                        skipping.MoveTo due
                        wake.TrySetResult() |> ignore
                    // All wait for each other.
                    | ValueNone when not all.IsCancellationRequested -> this.Finish()
                    | ValueNone -> do! turns.Arrival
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
    /// With a seed, whatever else is ready may go first.
    static member private Turn(world: World, next: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        if world.Process.Run.IsOrdered then
            Flow.fromTask (fun _ -> task { do! System.Threading.Tasks.Task.Yield() }) |> Flow.bind (fun () -> next)
        else
            next
    static member Now(work: Func<World, 'A>) : Task<'X, 'A> =
        let doing = Flow.envWith work.Invoke
        Task<_, _>(
            Flows.Going()
            |> Flow.bind (fun () ->
                if Seed.IsUsed then Flow.env |> Flow.bind (fun world -> Flows.Turn(world, doing)) else doing)
        )

    static member private Outside
        (work: Func<World, CancellationToken, System.Threading.Tasks.Task<Microsoft.FSharp.Core.Result<'A, 'X>>>)
        =
        Flow.env
        |> Flow.bind (fun world -> Flows.Turn(world, Flow.fromTaskResult (fun stop -> work.Invoke(world, stop))))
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

    /// Does the work when its turn comes. Until then it waits for another part of this program, as in `Waiting`.
    static member InTurn(turn: FlowSemaphore, work: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        Flow.env
        |> Flow.bind (fun (world: World) ->
            let begun = TaskCompletionSource()
            let begins () = Flow.sync (fun () -> begun.TrySetResult() |> ignore)
            world.Process.Await begun.Task |> ignore
            begins () |> Flow.bind (fun () -> work) |> Semaphore.withPermit turn |> Flow.onExit (fun _ -> begins ()))

    /// Tells a process to stop, and does not wait for it.
    static member Stop(other: Process) : unit = other.Cancel()

    /// A way to start processes that belong to the scope around it. When that ends it waits for them, stops those that
    /// take longer than `patience` milliseconds, and only then closes what was opened before.
    static member Group(patience: float) : Flow<World, 'X, Task<'N, Unit> -> unit> =
        Flow.env
        |> Flow.bind (fun (world: World) ->
            let start, finish = world.Process.Run.Group(patience, world.Process)
            let release () = Flow.fromTask (fun _ -> task { do! finish () })
            Flow.scopeResource (Resource.create (Flow.succeed ()) release)
            |> Flow.map (fun () -> fun (work: Task<'N, Unit>) -> start work.Flow))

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

    /// Work that is done to its end although the process is or was stopped, such as leaving things as they should be.
    static member Unstoppable(work: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        Flow.delay (fun () ->
            let result = ref (Exit.Failure Cause.Interrupt)
            let keep exit = result.Value <- exit
            let all = work |> Flow.exit |> Flow.map keep
            // Axial runs what is to be done at an exit without the cancellation.
            Flow.succeed () |> Flow.onExit (fun _ -> all) |> Flow.bind (fun () -> Flow.ofExit result.Value))

    /// Work on another thread that a simulated run may wait for, such as a disk of the test's own. With a seed all
    /// else stands still until it is back, so that it is one step however long it takes.
    static member Simulated(work: Flow<World, 'X, 'A>) : Flow<World, 'X, 'A> =
        Flow.env
        |> Flow.bind (fun (world: World) ->
            if world.Process.Run.IsOrdered then
                let turns = world.Process.Run.Turns
                turns.Hold()
                // The turn makes everything around this wait, also when the work is over at once. .NET would go
                // straight on then, and otherwise take a turn for each thing that waited.
                Flows.Turn(world, work)
                |> Flow.exit
                |> Flow.map (fun exit ->
                    turns.LetGo()
                    exit)
                |> Flow.bind Flow.ofExit
            else
                work)

    /// Work that a .NET library describes, with what it needs taken from this run. Elm gets its failure and its answer
    /// in a form of its own.
    static member From
        (
            environment: Func<World, 'Env>,
            work: Func<Flow<'Env, 'Problem, 'Given>>,
            problem: Func<'Problem, 'X>,
            answer: Func<'Given, 'A>
        ) : Task<'X, 'A> =
        Task<_, _>(
            Flow.delay work.Invoke
            |> Flow.localEnv environment.Invoke
            |> Flow.mapError problem.Invoke
            |> Flow.map answer.Invoke
            |> Flows.Simulated
        )

    /// A long calculation, on a thread of its own. With a seed it is one step, however long it takes.
    static member Calculate(work: Func<'A>) : Task<'X, 'A> =
        Task<_, _>(
            Flow.delay (fun () -> Flow.succeed (work.Invoke())) |> Flow.runOn RunOn.DedicatedThread |> Flows.Simulated
        )

    /// Starts some work each time a period has gone by, for ever.
    static member Every(period: float, work: Task<'N, Unit>) : Task<'X, 'A> =
        let rec again () =
            (Flows.Sleep period: Task<'X, Unit>).Flow
            |> Flow.bind (fun _ -> (Flows.Spawn work: Task<'X, Process>).Flow)
            |> Flow.bind (fun _ -> again ())
        Task<_, _>(Flow.delay again)
