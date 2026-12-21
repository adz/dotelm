using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;
using System.Runtime.ExceptionServices;
using System.Threading;
using System.Threading.Tasks;

namespace DotElm.Core;

/// <summary>Where programs get the time from.</summary>
public interface IClock
{
    /// <summary>Milliseconds since the start of 1970, in UTC.</summary>
    double Now { get; }

    /// <summary>Finishes when <see cref="Now"/> has reached a time.</summary>
    Task Until(double time, CancellationToken stop);

    /// <summary>Whether waiting takes no real time. Then work that does take some goes first, so that runs repeat.</summary>
    bool Skips { get; }
    TimeZoneInfo Zone => TimeZoneInfo.Utc;
}

public sealed class SystemClock : IClock
{
    public TimeZoneInfo Zone => TimeZoneInfo.Local;
    public double Now => (DateTime.UtcNow - DateTime.UnixEpoch).TotalMilliseconds;
    public bool Skips => false;

    public async Task Until(double time, CancellationToken stop)
    {
        // One delay has an upper limit of some weeks.
        while (time - Now is var left and > 0)
            await Task.Delay(TimeSpan.FromMilliseconds(Math.Ceiling(Math.Min(left, 86_400_000))), stop);
    }
}

/// <summary>A clock that only moves when a program waits, and then at once.</summary>
public sealed class SimulatedClock(double start = 0) : IClock
{
    public double Now { get; private set; } = start;
    public bool Skips => true;

    public Task Until(double time, CancellationToken stop)
    {
        stop.ThrowIfCancellationRequested();
        Now = Math.Max(Now, time);
        return Task.CompletedTask;
    }
}

/// <summary>One step of some work. Each gives the next, so that a long chain needs no stack.</summary>
public abstract class Step : ElmValue
{
    /// <summary>The next step, or null when the process has to wait or has ended.</summary>
    internal abstract Step Run(Process process);

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>What follows when a task ends, one way or the other.</summary>
abstract class Frame<X, A>
{
    public abstract Step Good(A value);
    public abstract Step Bad(X error);
}

/// <summary>Elm's <c>Task x a</c>: a description of work. Making one does nothing.</summary>
[ElmType("Platform.Task")]
public abstract class Task<X, A> : Step, IElmProgram
{
    /// <summary>Does the work. A failure is written to the error output, and gives the exit code 1.</summary>
    async Task<int> IElmProgram.Run(Services services, CancellationToken stop)
    {
        if (await Work.Run(this, services, stop) is not Result<X, A>.Err failed)
            return 0;
        await Console.Error.WriteLineAsync(Display.Of(failed.Item0));
        return 1;
    }
}

sealed class Succeed<X, A>(A value) : Task<X, A>
{
    internal override Step Run(Process process) => process.Pop<X, A>().Good(value);
}

sealed class Fail<X, A>(X error) : Task<X, A>
{
    internal override Step Run(Process process) => process.Pop<X, A>().Bad(error);
}

sealed class AndThen<X, A, B>(Fn<A, Task<X, B>> next, Task<X, A> first) : Task<X, B>
{
    internal override Step Run(Process process)
    {
        process.Push(new After(next));
        return first;
    }

    sealed class After(Fn<A, Task<X, B>> next) : Frame<X, A>
    {
        public override Step Good(A value) => next.Call(value);

        public override Step Bad(X error) => new Fail<X, B>(error);
    }
}

sealed class OnError<X, Y, A>(Fn<X, Task<Y, A>> next, Task<X, A> first) : Task<Y, A>
{
    internal override Step Run(Process process)
    {
        process.Push(new After(next));
        return first;
    }

    sealed class After(Fn<X, Task<Y, A>> next) : Frame<X, A>
    {
        public override Step Good(A value) => new Succeed<Y, A>(value);

        public override Step Bad(X error) => next.Call(error);
    }
}

sealed class Immediate<X, A>(Func<Scheduler, A> work) : Task<X, A>
{
    internal override Step Run(Process process) => process.Pop<X, A>().Good(work(process.Scheduler));
}

sealed class Outside<X, A>(Func<Services, CancellationToken, Task<Result<X, A>>> work) : Task<X, A>
{
    internal override Step Run(Process process)
    {
        var running = work(process.Scheduler.Services, process.Stop);
        return process.After(running, () => Ended(process, running));
    }

    static Step Ended(Process process, Task<Result<X, A>> done) =>
        done.GetAwaiter().GetResult() switch
        {
            Result<X, A>.Ok good => process.Pop<X, A>().Good(good.Item0),
            Result<X, A>.Err bad => process.Pop<X, A>().Bad(bad.Item0),
            _ => throw new InvalidOperationException("A library's work ended without a result."),
        };
}

/// <summary>Opens something, and has the scope close it. Opened too late for a stopped process, it is closed all the same.</summary>
sealed class Opening<X, A>(Func<Services, CancellationToken, Task<Result<X, A>>> open, Func<A, Task> close)
    : Task<X, A>
{
    internal override Step Run(Process process)
    {
        process.Hold();
        return new Outside<X, A>(
            async (services, stop) =>
            {
                var result = await open(services, stop);
                if (result is Result<X, A>.Ok opened)
                    process.CloseLater(() => close(opened.Item0));
                return result;
            }
        );
    }
}

/// <summary>Closes what some work opened as soon as that work ends.</summary>
sealed class Scoped<X, A>(Task<X, A> work) : Task<X, A>
{
    internal override Step Run(Process process)
    {
        process.Push(new After(process, process.Opened));
        return work;
    }

    sealed class After(Process process, int before) : Frame<X, A>
    {
        public override Step Good(A value) => process.Close(before, () => new Succeed<X, A>(value));

        public override Step Bad(X error) => process.Close(before, () => new Fail<X, A>(error));
    }
}

/// <summary>Stops a process, and goes on once it has closed what it had open.</summary>
sealed class Killing<X>(Process other) : Task<X, Unit>
{
    internal override Step Run(Process process)
    {
        other.Kill();
        return other == process ? null : process.After(other.Finished, () => process.Pop<X, Unit>().Good(default));
    }
}

sealed class Sleep<X>(double milliseconds) : Task<X, Unit>
{
    internal override Step Run(Process process)
    {
        process.Scheduler.Wake(process, milliseconds, () => process.Pop<X, Unit>().Good(default));
        return null;
    }
}

/// <summary>Elm's <c>Process.Id</c>, and the work it stands for.</summary>
[ElmType("Platform.ProcessId")]
public sealed class Process : ElmValue
{
    readonly Stack<object> frames = new();
    readonly CancellationTokenSource stop;
    readonly Stack<Func<Task>> open = new();
    bool waiting;
    bool holds;
    Task running = Task.CompletedTask;

    internal Process(Scheduler scheduler)
    {
        Scheduler = scheduler;
        stop = CancellationTokenSource.CreateLinkedTokenSource(scheduler.Stop);
    }

    internal Scheduler Scheduler { get; }
    internal CancellationToken Stop => stop.Token;
    internal bool Killed { get; private set; }

    internal void Push(object frame) => frames.Push(frame);

    internal Frame<X, A> Pop<X, A>() => (Frame<X, A>)frames.Pop();

    /// <summary>How many things are open.</summary>
    internal int Opened => open.Count;

    /// <summary>Done once a stopped process has closed everything.</summary>
    internal Task Finished { get; private set; } = Task.CompletedTask;

    /// <summary>From now on this process may have something open, so the run may not end without closing it.</summary>
    internal void Hold()
    {
        holds = true;
        Scheduler.Holding.Add(this);
    }

    internal void CloseLater(Func<Task> close) => open.Push(close);

    /// <summary>Goes on when a task has ended, which may be now.</summary>
    internal Step After(Task task, Func<Step> next)
    {
        if (task.IsCompleted)
            return next();
        running = task;
        Wait();
        task.ContinueWith(
            _ => Scheduler.Post(() => Continue(next)),
            CancellationToken.None,
            TaskContinuationOptions.ExecuteSynchronously,
            TaskScheduler.Default
        );
        return null;
    }

    /// <summary>Closes the last things opened until so many are left, and then goes on.</summary>
    internal Step Close(int left, Func<Step> next) => open.Count <= left ? next() : After(CloseDownTo(left), next);

    /// <summary>Closes everything, and then says that the process has ended.</summary>
    internal Step End(Action ended = null) =>
        Close(
            0,
            () =>
            {
                Scheduler.Holding.Remove(this);
                ended?.Invoke();
                return null;
            }
        );

    /// <summary>One thing that will not close does not keep the others open.</summary>
    async Task CloseDownTo(int left)
    {
        while (open.Count > left)
            try
            {
                await open.Pop()();
            }
            catch (Exception trouble)
            {
                Scheduler.Troubles.Enqueue(trouble);
            }
    }

    /// <summary>Whatever still runs may be using what is open.</summary>
    async Task Finish()
    {
        await running.ConfigureAwait(ConfigureAwaitOptions.SuppressThrowing);
        await CloseDownTo(0);
    }

    internal void Wait()
    {
        waiting = true;
        Scheduler.Outside++;
    }

    internal void Go(Step step)
    {
        while (step is not null && !Killed)
            step = step.Run(this);
    }

    internal void Continue(Func<Step> step)
    {
        if (Killed)
            return;
        if (waiting)
            Scheduler.Outside--;
        waiting = false;
        Go(step());
    }

    internal void Kill()
    {
        if (Killed)
            return;
        Killed = true;
        if (waiting)
            Scheduler.Outside--;
        waiting = false;
        stop.Cancel();
        if (!holds)
            return;
        Finished = Finish();
        if (Finished.IsCompleted)
            return;
        // The run cannot end before this has.
        Scheduler.Outside++;
        Finished.ContinueWith(
            _ => Scheduler.Post(() => Scheduler.Outside--),
            CancellationToken.None,
            TaskContinuationOptions.ExecuteSynchronously,
            TaskScheduler.Default
        );
    }

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>
/// Runs processes one at a time, each until it waits or ends. Everything that comes from outside joins one queue, so what a
/// program does depends only on what it is told and in which order.
/// </summary>
sealed class Scheduler(Services services, CancellationToken stop)
{
    readonly Queue<Action> ready = new();
    readonly ConcurrentQueue<Action> arrived = new();
    readonly SemaphoreSlim signal = new(0);
    readonly PriorityQueue<(Process Process, Func<Step> Next), (double Time, long Order)> sleeping = new();
    long order;

    public Services Services => services;
    public CancellationToken Stop => stop;

    /// <summary>The processes that may have something open.</summary>
    public HashSet<Process> Holding { get; } = [];

    /// <summary>What went wrong while something was closed.</summary>
    public ConcurrentQueue<Exception> Troubles { get; } = new();

    /// <summary>How much work outside Elm is being waited for.</summary>
    public int Outside { get; set; }

    /// <summary>Adds work from another thread.</summary>
    public void Post(Action work)
    {
        arrived.Enqueue(work);
        signal.Release();
    }

    public void Wake(Process process, double milliseconds, Func<Step> next) =>
        sleeping.Enqueue(
            (process, next),
            (services.Get<IClock>().Now + (milliseconds > 0 ? milliseconds : 0), order++)
        );

    public Process Spawn<X, A>(Task<X, A> work, Action<Result<X, A>> ended)
    {
        var process = new Process(this);
        process.Push(new Last<X, A>(process, ended));
        ready.Enqueue(() => process.Go(work));
        return process;
    }

    sealed class Last<X, A>(Process process, Action<Result<X, A>> ended) : Frame<X, A>
    {
        public override Step Good(A value) => End(new Result<X, A>.Ok(value));

        public override Step Bad(X error) => End(new Result<X, A>.Err(error));

        Step End(Result<X, A> result) => process.End(() => ended?.Invoke(result));
    }

    /// <summary>
    /// Runs until nothing can happen any more, or <paramref name="isOver"/> says that it is enough. Whatever is still open
    /// then is closed, also after a fault or when the run is stopped.
    /// </summary>
    public async Task Run(Func<bool> isOver)
    {
        ExceptionDispatchInfo fault = null;
        try
        {
            await Go(isOver);
        }
        catch (Exception error)
        {
            fault = ExceptionDispatchInfo.Capture(error);
        }
        foreach (var process in Holding)
            process.Kill();
        foreach (var process in Holding)
            await process.Finished;
        if (Troubles.IsEmpty)
            fault?.Throw();
        else if (fault is null && Troubles.Count == 1)
            ExceptionDispatchInfo.Throw(Troubles.First());
        else
            throw new AggregateException(fault is null ? Troubles : Troubles.Prepend(fault.SourceException));
    }

    async Task Go(Func<bool> isOver)
    {
        while (!isOver() && Troubles.IsEmpty)
        {
            stop.ThrowIfCancellationRequested();
            if (ready.TryDequeue(out var work) || arrived.TryDequeue(out work))
            {
                work();
                continue;
            }
            while (sleeping.TryPeek(out var first, out _) && first.Process.Killed)
                sleeping.Dequeue();
            if (!sleeping.TryPeek(out var next, out var due))
            {
                if (Outside == 0)
                    return;
                await signal.WaitAsync(stop);
                continue;
            }
            var clock = services.Get<IClock>();
            if (clock.Now < due.Time)
            {
                if (Outside == 0)
                    await clock.Until(due.Time, stop);
                else if (clock.Skips)
                    await signal.WaitAsync(stop);
                else
                {
                    using var either = CancellationTokenSource.CreateLinkedTokenSource(stop);
                    var arrival = signal.WaitAsync(either.Token);
                    var time = clock.Until(due.Time, either.Token);
                    await Task.WhenAny(arrival, time);
                    either.Cancel();
                    stop.ThrowIfCancellationRequested();
                }
                continue;
            }
            sleeping.Dequeue();
            next.Process.Go(next.Next());
        }
    }
}

/// <summary>How libraries describe work, and how hosts do it.</summary>
public static class Work
{
    /// <summary>Work that is done at once and cannot fail, such as reading a clock.</summary>
    public static Task<X, A> Now<X, A>(Func<Services, A> work) =>
        new Immediate<X, A>(scheduler => work(scheduler.Services));

    /// <summary>Work that takes time. It must stop when its token says so.</summary>
    public static Task<X, A> Start<X, A>(Func<Services, CancellationToken, Task<Result<X, A>>> work) =>
        new Outside<X, A>(work);

    /// <summary>
    /// Opens something that has to be closed, such as a connection. It is closed when the process that opened it ends, or
    /// the work in <see cref="Scoped"/> around it: once, after what was opened later, and whether that ended well, failed or
    /// was stopped. Whoever stopped it goes on afterwards.
    /// </summary>
    public static Task<X, A> Open<X, A>(
        Func<Services, CancellationToken, Task<Result<X, A>>> open,
        Func<A, Task> close
    ) => new Opening<X, A>(open, close);

    /// <summary>Closes what the work opens as soon as it ends, and not only with the whole process.</summary>
    public static Task<X, A> Scoped<X, A>(Task<X, A> work) => new Scoped<X, A>(work);

    /// <summary>Does the work and gives its result. Whatever it started and left running is stopped.</summary>
    public static async Task<Result<X, A>> Run<X, A>(
        Task<X, A> work,
        Services services,
        CancellationToken stop = default
    )
    {
        using var all = CancellationTokenSource.CreateLinkedTokenSource(stop);
        var scheduler = new Scheduler(services, all.Token);
        Result<X, A> result = null;
        scheduler.Spawn(work, found => result = found);
        try
        {
            await scheduler.Run(() => result is not null);
        }
        finally
        {
            all.Cancel();
        }
        return result
            ?? throw new InvalidOperationException(
                "The work can never end: it waits for something that will not happen."
            );
    }
}

public static class Tasks
{
    [Elm("Elm.Kernel.Scheduler.succeed")]
    public static Task<X, A> Succeed<A, X>(A value) => new Succeed<X, A>(value);

    [Elm("Elm.Kernel.Scheduler.fail")]
    public static Task<X, A> Fail<X, A>(X error) => new Fail<X, A>(error);

    [Elm("Elm.Kernel.Scheduler.andThen")]
    public static Task<X, B> AndThen<A, X, B>(Fn<A, Task<X, B>> next, Task<X, A> first) =>
        new AndThen<X, A, B>(next, first);

    [Elm("Elm.Kernel.Scheduler.onError")]
    public static Task<Y, A> OnError<X, Y, A>(Fn<X, Task<Y, A>> next, Task<X, A> first) =>
        new OnError<X, Y, A>(next, first);

    [Elm("Elm.Kernel.Scheduler.spawn")]
    public static Task<Y, Process> Spawn<X, A, Y>(Task<X, A> work) =>
        new Immediate<Y, Process>(scheduler => scheduler.Spawn(work, null));

    [Elm("Elm.Kernel.Scheduler.spawn#ignored")]
    public static Task<Y, Unit> Start<X, A, Y>(Task<X, A> work) =>
        new Immediate<Y, Unit>(scheduler =>
        {
            scheduler.Spawn(work, null);
            return default;
        });

    [Elm("Elm.Kernel.Scheduler.kill")]
    public static Task<X, Unit> Kill<X>(Process process) => new Killing<X>(process);

    [Elm("Elm.Kernel.Process.sleep"), Needs(typeof(IClock))]
    public static Task<X, Unit> Sleep<X>(double milliseconds) => new Sleep<X>(milliseconds);
}
