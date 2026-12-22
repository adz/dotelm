using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace DotElm.Core;

/// <summary>What a .NET method threw, as a generated binding gives it to Elm.</summary>
/// <remarks>Each generated library names it with <c>ElmTypeIs</c>.</remarks>
public sealed class Failure(string name, long code, string message) : ElmValue
{
    /// <summary>The exception's full type name, such as <c>System.IO.FileNotFoundException</c>.</summary>
    public string Name => name;

    /// <summary>The exception's <c>HResult</c>.</summary>
    public long Code => code;

    public string Message => message;

    public static Failure Of(Exception error) =>
        new(error.GetType().FullName ?? error.GetType().Name, error.HResult, error.Message);

    public override bool Same(ElmValue other, Equality work) =>
        other is Failure that && that.Name == Name && that.Code == Code && that.Message == Message;

    public override void Show(Display to) => to.Text($"<{Name}: {Message}>");

    public override string ToString() => $"{Name}: {Message}";
}

/// <summary>A null where the .NET library promised none.</summary>
public sealed class UnexpectedNullException(string what)
    : Exception($"{what} was null, although it is marked never null.");

/// <summary>
/// What code written by <c>dotelm bind</c> calls. Every exception becomes a <see cref="Failure"/>, because what a .NET
/// method can throw is not in its metadata. Stopping is not a failure: it stays a stop.
/// </summary>
public static class Bound
{
    /// <summary>A method listed as pure: it changes nothing, so it is called where Elm evaluates it.</summary>
    public static Result<Failure, A> Pure<A>(Func<A> call)
    {
        try
        {
            return new Result<Failure, A>.Ok(call());
        }
        catch (Exception error)
        {
            return new Result<Failure, A>.Err(Failure.Of(error));
        }
    }

    /// <summary>
    /// An async method. Its token says when its process is stopped, or a handle it uses is closed.
    /// </summary>
    public static Task<Failure, A> Start<A>(Func<CancellationToken, Task<A>> call, params Handle[] uses) =>
        Work.Start<Failure, A>((_, stop) => Attempt(call, uses, stop));

    /// <summary>A method that is not async. It may block, so it gets a thread of its own, not a shared one.</summary>
    public static Task<Failure, A> Blocking<A>(Func<CancellationToken, A> call, params Handle[] uses) =>
        Start(OwnThread(call), uses);

    public static Func<CancellationToken, Task<A>> OwnThread<A>(Func<CancellationToken, A> call) =>
        stop => Task.Factory.StartNew(() => call(stop), stop, TaskCreationOptions.LongRunning, TaskScheduler.Default);

    /// <summary>A method that gives something to close. That happens when its scope or its process ends.</summary>
    public static Task<Failure, Handle<A>> Open<A>(
        Func<CancellationToken, Task<A>> call,
        Sharing sharing,
        params Handle[] uses
    )
        where A : class =>
        Work.Open<Failure, Handle<A>>(
            (_, stop) => Attempt(async inner => Handle.Of(await call(inner), sharing, true), uses, stop),
            handle => handle.CloseOne()
        );

    /// <summary>The same for a method that may give nothing.</summary>
    public static Task<Failure, Maybe<Handle<A>>> OpenMaybe<A>(
        Func<CancellationToken, Task<A>> call,
        Sharing sharing,
        params Handle[] uses
    )
        where A : class =>
        Work.Open<Failure, Maybe<Handle<A>>>(
            (_, stop) =>
                Attempt(
                    async inner => MaybeOf(await call(inner), value => Handle.Of(value, sharing, true)),
                    uses,
                    stop
                ),
            handle => OrNull(handle)?.CloseOne() ?? Task.CompletedTask
        );

    /// <summary>Something to close that its library keeps and closes itself.</summary>
    public static Handle<A> Borrow<A>(A value, Sharing sharing)
        where A : class => Handle.Of(value, sharing, false);

    /// <summary>Closes a handle before its scope ends. Closing it again does nothing.</summary>
    public static Task<Failure, Unit> Close(Handle handle) =>
        Work.Start<Failure, Unit>((_, stop) => Attempt(_ => Done(handle.Close()), [], stop));

    static async Task<Result<Failure, A>> Attempt<A>(
        Func<CancellationToken, Task<A>> call,
        Handle[] uses,
        CancellationToken stop
    )
    {
        var handles = uses.Where(handle => handle is not null).Distinct().OrderBy(handle => handle.Number).ToArray();
        using var either = CancellationTokenSource.CreateLinkedTokenSource([
            stop,
            .. handles.Select(one => one.Closing),
        ]);
        var entered = 0;
        try
        {
            for (; entered < handles.Length; entered++)
                await handles[entered].Enter(either.Token);
            return new Result<Failure, A>.Ok(await call(either.Token));
        }
        catch (OperationCanceledException) when (!stop.IsCancellationRequested && either.IsCancellationRequested)
        {
            return new Result<Failure, A>.Err(
                Failure.Of(new ObjectDisposedException(null, "It was closed meanwhile."))
            );
        }
        catch (Exception error) when (!(error is OperationCanceledException && stop.IsCancellationRequested))
        {
            return new Result<Failure, A>.Err(Failure.Of(error));
        }
        finally
        {
            while (entered > 0)
                handles[--entered].Leave();
        }
    }

    /// <summary>A value the library marks as never null, checked all the same.</summary>
    public static A NotNull<A>(A value, string what)
        where A : class => value ?? throw new UnexpectedNullException(what);

    public static Maybe<A> MaybeOf<A>(A value)
        where A : class => value is null ? Maybe<A>.Nothing.Value : new Maybe<A>.Just(value);

    public static Maybe<A> MaybeOf<A>(A? value)
        where A : struct => value is { } some ? new Maybe<A>.Just(some) : Maybe<A>.Nothing.Value;

    public static Maybe<B> MaybeOf<A, B>(A value, Func<A, B> convert)
        where A : class => value is null ? Maybe<B>.Nothing.Value : new Maybe<B>.Just(convert(value));

    public static Maybe<B> MaybeOf<A, B>(A? value, Func<A, B> convert)
        where A : struct => value is { } some ? new Maybe<B>.Just(convert(some)) : Maybe<B>.Nothing.Value;

    /// <summary>An enum's value by its name, or by several with commas between. Another name is a failure.</summary>
    public static A Named<A>(string name)
        where A : struct, Enum =>
        Enum.TryParse<A>(name, out var found) && !(name.Length > 0 && (char.IsDigit(name[0]) || name[0] is '-' or '+'))
            ? found
            : throw new ArgumentException($"{typeof(A).Name} has no value named {name}.");

    public static string NameOf<A>(A value)
        where A : struct, Enum => value.ToString();

    public static ElmTuple<A, B> PairOf<K, V, A, B>(KeyValuePair<K, V> entry, Func<K, A> key, Func<V, B> value) =>
        new(key(entry.Key), value(entry.Value));

    public static KeyValuePair<K, V> EntryOf<K, V, A, B>(ElmTuple<A, B> pair, Func<A, K> key, Func<B, V> value) =>
        new(key(pair.Item0), value(pair.Item1));

    /// <summary>The last value of a key counts, as in Elm's <c>Dict.fromList</c>.</summary>
    public static Dictionary<K, V> DictionaryOf<K, V, A, B>(
        ElmList<ElmTuple<A, B>> pairs,
        Func<A, K> key,
        Func<B, V> value
    )
    {
        var found = new Dictionary<K, V>();
        for (var at = pairs; !at.IsEmpty; at = at.Tail)
            found[key(at.Head.Item0)] = value(at.Head.Item1);
        return found;
    }

    public static ElmList<B> ListOf<A, B>(IEnumerable<A> items, Func<A, B> convert)
    {
        var list = new ElmList<B>.Builder();
        foreach (var item in items)
            list.Add(convert(item));
        return list.Finish();
    }

    public static B[] ArrayOf<A, B>(ElmList<A> items, Func<A, B> convert)
    {
        var array = new List<B>();
        for (var at = items; !at.IsEmpty; at = at.Tail)
            array.Add(convert(at.Head));
        return array.ToArray();
    }

    public static A OrNull<A>(Maybe<A> value)
        where A : class => value is Maybe<A>.Just just ? just.Item0 : null;

    public static A? OrNone<A>(Maybe<A> value)
        where A : struct => value is Maybe<A>.Just just ? just.Item0 : null;

    public static Unit Done(Action call)
    {
        call();
        return default;
    }

    public static async Task<Unit> Done(Task call)
    {
        await call;
        return default;
    }
}
