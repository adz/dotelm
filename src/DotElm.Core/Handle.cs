using System;
using System.Runtime.CompilerServices;
using System.Threading;
using System.Threading.Tasks;

namespace DotElm.Core;

/// <summary>Whether a .NET object can take several calls at once. Most cannot.</summary>
public enum Sharing
{
    OneAtATime,
    Together,
}

/// <summary>
/// A .NET object that has to be closed, as Elm holds it. Elm's types cannot say that it was closed or that another
/// process uses it, so this does: a call after closing fails, and calls take turns unless the object is shared.
/// </summary>
public abstract class Handle : ElmValue
{
    static long made;
    static readonly ConditionalWeakTable<object, Handle> known = [];

    readonly object target;
    readonly SemaphoreSlim turn;
    readonly CancellationTokenSource closing = new();
    readonly TaskCompletionSource unused = new(TaskCreationOptions.RunContinuationsAsynchronously);
    readonly Lazy<Task> ended;
    int calls;
    int openings;
    bool closed;

    private protected Handle(object target, Sharing sharing)
    {
        this.target = target;
        turn = sharing == Sharing.OneAtATime ? new SemaphoreSlim(1) : null;
        ended = new Lazy<Task>(End);
    }

    /// <summary>Calls enter several handles in this order, so that no two wait for each other.</summary>
    internal long Number { get; } = Interlocked.Increment(ref made);

    /// <summary>Says that the object is being closed, so that a call can stop early.</summary>
    internal CancellationToken Closing => closing.Token;

    /// <summary>The one handle of an object, however often .NET gives it. After closing it gets another.</summary>
    internal static Handle<A> Of<A>(A target, Sharing sharing, bool opens)
        where A : class
    {
        lock (known)
        {
            if (!known.TryGetValue(target, out var found) || found.closed || found is not Handle<A>)
            {
                found = new Handle<A>(target, sharing);
                known.AddOrUpdate(target, found);
            }
            if (opens)
                found.openings++;
            return (Handle<A>)found;
        }
    }

    internal async Task Enter(CancellationToken stop)
    {
        lock (known)
        {
            ObjectDisposedException.ThrowIf(closed, target);
            calls++;
        }
        if (turn is null)
            return;
        try
        {
            await turn.WaitAsync(stop);
        }
        catch
        {
            Left();
            throw;
        }
    }

    internal void Leave()
    {
        turn?.Release();
        Left();
    }

    void Left()
    {
        lock (known)
            if (--calls == 0 && closed)
                unused.TrySetResult();
    }

    /// <summary>Ends one opening. An object that was opened twice closes with the last.</summary>
    internal Task CloseOne()
    {
        lock (known)
            if (--openings > 0)
                return Task.CompletedTask;
        return Close();
    }

    /// <summary>Lets no more calls in, asks those running to stop, waits, and closes the object once.</summary>
    internal Task Close()
    {
        lock (known)
        {
            if (!closed && calls == 0)
                unused.TrySetResult();
            closed = true;
        }
        return ended.Value;
    }

    async Task End()
    {
        closing.Cancel();
        await unused.Task;
        if (target is IAsyncDisposable later)
            await later.DisposeAsync();
        else if (target is IDisposable now)
            await Task.Factory.StartNew(
                now.Dispose,
                CancellationToken.None,
                TaskCreationOptions.LongRunning,
                TaskScheduler.Default
            );
    }

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <inheritdoc/>
public sealed class Handle<A> : Handle
    where A : class
{
    internal Handle(A value, Sharing sharing)
        : base(value, sharing) => Value = value;

    /// <summary>Only for a call that was given this handle to use.</summary>
    public A Value { get; }
}
