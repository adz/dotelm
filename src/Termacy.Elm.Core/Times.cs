using System;

namespace Termacy.Elm.Core;

/// <summary>What elm/time leaves to the world outside.</summary>
public static class Times
{
    [Elm("Elm.Kernel.Time.now"), Needs(typeof(IClock))]
    public static Task<X, P> Now<P, X>(Fn<long, P> fromMilliseconds) =>
        Work.Now<X, P>(services => fromMilliseconds.Call((long)Math.Floor(services.Get<IClock>().Now)));

    [Elm("Elm.Kernel.Time.here"), Needs(typeof(IClock))]
    public static Task<X, Z> Here<E, Z, X>(Fn<long, Fn<ElmList<E>, Z>> zone, Unit _) =>
        Work.Now<X, Z>(services =>
            Apply.Call2(
                zone,
                (long)services.Get<IClock>().Zone.GetUtcOffset(At(services)).TotalMinutes,
                ElmList<E>.Empty
            )
        );

    [Elm("Elm.Kernel.Time.getZoneName"), Needs(typeof(IClock))]
    public static Task<X, N> ZoneName<N, X>(Fn<string, N> name, Unit _) =>
        Work.Now<X, N>(services => name.Call(services.Get<IClock>().Zone.Id));

    /// <summary>Does something again and again, a period after it was last due, until its process is killed.</summary>
    [Elm("Elm.Kernel.Time.setInterval"), Needs(typeof(IClock))]
    public static Task<X, Never> Every<X>(double period, Task<Never, Unit> work) => new Repeat<X>(period, work);

    static DateTimeOffset At(Services services) =>
        DateTimeOffset.FromUnixTimeMilliseconds((long)services.Get<IClock>().Now);
}

sealed class Repeat<X>(double period, Task<Never, Unit> work) : Task<X, Never>
{
    internal override Step Run(Process process)
    {
        process.Scheduler.Wake(process, Math.Max(period, 1), () =>
        {
            process.Scheduler.Spawn(work, null);
            return this;
        });
        return null;
    }
}
