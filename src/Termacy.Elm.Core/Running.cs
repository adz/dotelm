using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;

namespace Termacy.Elm.Core;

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
        if (running.IsCompleted)
            return Ended(process, running);
        process.Wait();
        running.ContinueWith(
            done => process.Scheduler.Post(() => process.Continue(() => Ended(process, done))),
            CancellationToken.None,
            TaskContinuationOptions.ExecuteSynchronously,
            TaskScheduler.Default
        );
        return null;
    }

    static Step Ended(Process process, Task<Result<X, A>> done) =>
        done.GetAwaiter().GetResult() switch
        {
            Result<X, A>.Ok good => process.Pop<X, A>().Good(good.Item0),
            Result<X, A>.Err bad => process.Pop<X, A>().Bad(bad.Item0),
            _ => throw new InvalidOperationException("A library's work ended without a result."),
        };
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
    bool waiting;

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
        process.Push(new Last<X, A>(ended));
        ready.Enqueue(() => process.Go(work));
        return process;
    }

    sealed class Last<X, A>(Action<Result<X, A>> ended) : Frame<X, A>
    {
        public override Step Good(A value)
        {
            ended?.Invoke(new Result<X, A>.Ok(value));
            return null;
        }

        public override Step Bad(X error)
        {
            ended?.Invoke(new Result<X, A>.Err(error));
            return null;
        }
    }

    /// <summary>Runs until nothing can happen any more, or <paramref name="isOver"/> says that it is enough.</summary>
    public async Task Run(Func<bool> isOver)
    {
        while (!isOver())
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
    public static Task<X, Unit> Kill<X>(Process process) =>
        new Immediate<X, Unit>(_ =>
        {
            process.Kill();
            return default;
        });

    [Elm("Elm.Kernel.Process.sleep"), Needs(typeof(IClock))]
    public static Task<X, Unit> Sleep<X>(double milliseconds) => new Sleep<X>(milliseconds);
}
