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

    /// <summary>An async method. It is given the token that says when its process is stopped.</summary>
    public static Task<Failure, A> Start<A>(Func<CancellationToken, Task<A>> call) =>
        Work.Start<Failure, A>(
            async (_, stop) =>
            {
                try
                {
                    return new Result<Failure, A>.Ok(await call(stop));
                }
                catch (Exception error) when (!(error is OperationCanceledException && stop.IsCancellationRequested))
                {
                    return new Result<Failure, A>.Err(Failure.Of(error));
                }
            }
        );

    /// <summary>A method that is not async. It may block, so it gets a thread of its own, not a shared one.</summary>
    public static Task<Failure, A> Blocking<A>(Func<CancellationToken, A> call) =>
        Start(stop =>
            Task.Factory.StartNew(() => call(stop), stop, TaskCreationOptions.LongRunning, TaskScheduler.Default)
        );

    /// <summary>A value the library marks as never null, checked all the same.</summary>
    public static A NotNull<A>(A value, string what)
        where A : class => value ?? throw new UnexpectedNullException(what);

    public static Maybe<A> MaybeOf<A>(A value)
        where A : class => value is null ? Maybe<A>.Nothing.Value : new Maybe<A>.Just(value);

    public static Maybe<A> MaybeOf<A>(A? value)
        where A : struct => value is { } some ? new Maybe<A>.Just(some) : Maybe<A>.Nothing.Value;

    public static Maybe<B> MaybeOf<A, B>(A value, Func<A, B> convert)
        where A : class => value is null ? Maybe<B>.Nothing.Value : new Maybe<B>.Just(convert(value));

    public static ElmList<B> ListOf<A, B>(A[] items, Func<A, B> convert) =>
        ElmList<B>.Of(Array.ConvertAll(items, item => convert(item)));

    public static ElmList<B> ListOf<A, B>(IEnumerable<A> items, Func<A, B> convert) => ListOf(items.ToArray(), convert);

    public static B[] ArrayOf<A, B>(ElmList<A> items, Func<A, B> convert) =>
        Array.ConvertAll(items.ToArray(), item => convert(item));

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
