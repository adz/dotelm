using System;
using System.Threading;
using System.Threading.Tasks;
using DotElm;

[assembly: ElmTypeIs("Platform.Task", typeof(DotElm.Core.Task<,>))]
[assembly: ElmTypeIs("Platform.ProcessId", typeof(DotElm.Core.Process))]

namespace DotElm.Core;

/// <summary>
/// Makes tasks from .NET's own, for libraries in C#. One in F# can write <c>Task(flow { ... })</c> with an Axial flow.
/// </summary>
public static class Work
{
    /// <summary>Work that is done at once and cannot fail, such as reading a clock.</summary>
    public static Task<X, A> Now<X, A>(Func<World, A> work) => Flows.Now<A, X>(work);

    /// <summary>Work that takes time. It must stop when its token says so.</summary>
    public static Task<X, A> Start<X, A>(Func<World, CancellationToken, Task<Result<X, A>>> work) =>
        Flows.Start(Outcome(work));

    static Func<World, CancellationToken, Task<Microsoft.FSharp.Core.FSharpResult<A, X>>> Outcome<X, A>(
        Func<World, CancellationToken, Task<Result<X, A>>> work
    ) =>
        async (world, stop) =>
            await work(world, stop) switch
            {
                Result<X, A>.Ok good => Microsoft.FSharp.Core.FSharpResult<A, X>.NewOk(good.Item0),
                Result<X, A>.Err bad => Microsoft.FSharp.Core.FSharpResult<A, X>.NewError(bad.Item0),
                _ => throw new InvalidOperationException("A library's work ended without a result."),
            };

    /// <summary>
    /// Opens something that has to be closed. That happens when the process that opened it ends, or the scope around
    /// it, whether it ended well or not. The last thing opened is closed first.
    /// </summary>
    public static Task<X, A> Open<X, A>(Func<World, CancellationToken, Task<Result<X, A>>> open, Func<A, Task> close) =>
        Flows.Open(Outcome(open), close);

    /// <summary>Does the work and gives its result. Whatever it started and left running is stopped.</summary>
    public static async Task<Result<X, A>> Run<X, A>(
        Task<X, A> work,
        Services services,
        CancellationToken stop = default
    )
    {
        var result = await work.Start(services, stop);
        return result.IsOk ? new Result<X, A>.Ok(result.ResultValue) : new Result<X, A>.Err(result.ErrorValue);
    }
}

public static class Tasks
{
    [Elm("Elm.Kernel.Scheduler.succeed")]
    public static Task<X, A> Succeed<A, X>(A value) => Flows.Succeed<A, X>(value);

    [Elm("Elm.Kernel.Scheduler.fail")]
    public static Task<X, A> Fail<X, A>(X error) => Flows.Fail<X, A>(error);

    [Elm("Elm.Kernel.Scheduler.andThen")]
    public static Task<X, B> AndThen<A, X, B>(Fn<A, Task<X, B>> next, Task<X, A> first) => Flows.Then(next, first);

    [Elm("Elm.Kernel.Scheduler.onError")]
    public static Task<Y, A> OnError<X, Y, A>(Fn<X, Task<Y, A>> next, Task<X, A> first) => Flows.Else(next, first);

    [Elm("Elm.Kernel.Scheduler.spawn")]
    public static Task<Y, Process> Spawn<X, A, Y>(Task<X, A> work) => Flows.Spawn<X, A, Y>(work);

    [Elm("Elm.Kernel.Scheduler.spawn#ignored")]
    public static Task<Y, Unit> Start<X, A, Y>(Task<X, A> work) => Flows.SpawnIgnored<X, A, Y>(work);

    [Elm("Elm.Kernel.Scheduler.kill")]
    public static Task<X, Unit> Kill<X>(Process process) => Flows.Kill<X>(process);

    [Elm("Elm.Kernel.Process.sleep"), Needs(typeof(IClock))]
    public static Task<X, Unit> Sleep<X>(double milliseconds) => Flows.Sleep<X>(milliseconds);
}
