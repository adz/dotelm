using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;
using DotElm;

// A message on its way through an effect manager, which handles the messages of every program alike.
[assembly: ElmTypeIs("Platform.Any", typeof(object))]

namespace DotElm.Core;

/// <summary>Effects that will become messages of one type: several, some with their messages changed, or one for a manager.</summary>
public abstract class Effect<M> : ElmValue
{
    internal abstract void Gather(Fn<M, object> message, App app);

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>Elm's <c>Cmd msg</c>.</summary>
[ElmType("Platform.Cmd.Cmd")]
public sealed class Cmd<M>(Effect<M> effect) : ElmValue
{
    internal Effect<M> Effect => effect;

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>Elm's <c>Sub msg</c>.</summary>
[ElmType("Platform.Sub.Sub")]
public sealed class Sub<M>(Effect<M> effect) : ElmValue
{
    internal Effect<M> Effect => effect;

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

sealed class Several<M>(Effect<M>[] effects) : Effect<M>
{
    internal override void Gather(Fn<M, object> message, App app)
    {
        foreach (var effect in effects)
            effect.Gather(message, app);
    }
}

sealed class Mapped<A, M>(Fn<A, M> change, Effect<A> effect) : Effect<M>
{
    internal override void Gather(Fn<M, object> message, App app) => effect.Gather(new Both(change, message), app);

    sealed class Both(Fn<A, M> first, Fn<M, object> second) : Fn<A, object>
    {
        public override object Call(A a) => second.Call(first.Call(a));
    }
}

/// <summary>An effect as its own module declares it. Only its manager knows the type, and has a function that changes its messages.</summary>
sealed class Single<M, Local, Shared, State, Self>(
    Manager<State, Self> manager,
    bool isCommand,
    Fn<Fn<M, object>, Fn<Local, Shared>> map,
    Local effect
) : Effect<M>
{
    internal override void Gather(Fn<M, object> message, App app) =>
        app.Add(manager, isCommand, Apply.Call2(map, message, effect));
}

/// <summary>The functions of an effect module, at messages of any type.</summary>
abstract class Manager<State, Self>(
    string name,
    Task<Never, State> init,
    Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf
)
{
    public string Name => name;
    public Task<Never, State> Init => init;

    public Task<Never, State> OnSelf(Router<object, Self> router, Self message, State state) =>
        Apply.Call3(onSelf, router, message, state);

    public abstract Task<Never, State> OnEffects(
        Router<object, Self> router,
        List<object> commands,
        List<object> subscriptions,
        State state
    );

    protected static ElmList<A> Commands<A>(List<object> items) => ElmList<A>.Of(items.Cast<A>().ToArray());

    protected static ElmList<A> Subscriptions<A>(List<object> items)
    {
        // Elm prepends each subscription as it walks the bag.
        var subscriptions = ElmList<A>.Empty;
        foreach (var item in items)
            subscriptions = new ElmList<A>((A)item, subscriptions);
        return subscriptions;
    }
}

sealed class OneKind<Shared, State, Self>(
    string name,
    bool isCommand,
    Task<Never, State> init,
    Fn<Router<object, Self>, Fn<ElmList<Shared>, Fn<State, Task<Never, State>>>> onEffects,
    Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf
) : Manager<State, Self>(name, init, onSelf)
{
    public override Task<Never, State> OnEffects(
        Router<object, Self> router,
        List<object> commands,
        List<object> subscriptions,
        State state
    ) => Apply.Call3(
        onEffects,
        router,
        isCommand ? Commands<Shared>(commands) : Subscriptions<Shared>(subscriptions),
        state
    );
}

sealed class BothKinds<Command, Subscription, State, Self>(
    string name,
    Task<Never, State> init,
    Fn<Router<object, Self>, Fn<ElmList<Command>, Fn<ElmList<Subscription>, Fn<State, Task<Never, State>>>>> onEffects,
    Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf
) : Manager<State, Self>(name, init, onSelf)
{
    public override Task<Never, State> OnEffects(
        Router<object, Self> router,
        List<object> commands,
        List<object> subscriptions,
        State state
    ) => Apply.Call4(
        onEffects,
        router,
        Commands<Command>(commands),
        Subscriptions<Subscription>(subscriptions),
        state
    );
}

/// <summary>Elm's <c>Platform.Router</c>: how a manager sends messages to the program and to itself.</summary>
[ElmType("Platform.Router")]
public sealed class Router<M, Self> : ElmValue
{
    internal Router(Action<object> toApp, Action<CancellationToken, Self> toSelf, Func<Task> upToNow)
    {
        ToApp = toApp;
        ToSelfUnless = toSelf;
        UpToNow = upToNow;
    }

    internal Action<object> ToApp { get; }

    /// <summary>What the manager is not told when, by the time it could be, the sender was stopped.</summary>
    internal Action<CancellationToken, Self> ToSelfUnless { get; }

    /// <summary>Finishes when the manager has handled everything it was sent before this was asked.</summary>
    internal Func<Task> UpToNow { get; }

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>A manager in a running program. It does one thing at a time, in the order they were asked.</summary>
abstract class Running
{
    public readonly List<object> Commands = [];
    public readonly List<object> Subscriptions = [];
    public abstract void Dispatch();
}

sealed class Running<State, Self> : Running
{
    readonly Manager<State, Self> manager;
    readonly Run run;
    readonly Router<object, Self> router;
    readonly Queue<Func<State, Task<Never, State>>> waiting = new();
    bool busy = true,
        subscribed;
    State state;

    public Running(Manager<State, Self> manager, App app)
    {
        (this.manager, run) = (manager, app.Run);
        router = new(
            message => run.Post(() => app.Deliver(message)),
            (stopped, message) =>
                run.Post(() =>
                    Ask(state =>
                        stopped.IsCancellationRequested
                            ? Tasks.Succeed<State, Never>(state)
                            : manager.OnSelf(router, message, state)
                    )
                ),
            () =>
            {
                var handled = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
                run.Post(() =>
                    Ask(state =>
                    {
                        handled.SetResult();
                        return Tasks.Succeed<State, Never>(state);
                    })
                );
                return handled.Task;
            }
        );
        run.Start(manager.Init, Ended);
    }

    public override void Dispatch()
    {
        // With nothing to do, and nothing to stop, there is no need to ask.
        if (Commands.Count == 0 && Subscriptions.Count == 0 && !subscribed)
            return;
        subscribed = Subscriptions.Count > 0;
        var (commands, subscriptions) = (Commands.ToList(), Subscriptions.ToList());
        Commands.Clear();
        Subscriptions.Clear();
        Ask(state => manager.OnEffects(router, commands, subscriptions, state));
    }

    void Ask(Func<State, Task<Never, State>> work)
    {
        waiting.Enqueue(work);
        if (!busy)
            Next();
    }

    void Ended(State next)
    {
        state = next;
        busy = false;
        Next();
    }

    void Next()
    {
        if (!waiting.TryDequeue(out var work))
            return;
        busy = true;
        run.Start(work(state), Ended);
    }
}

/// <summary>A running program, without the types of its model and messages.</summary>
abstract class App(Run run)
{
    /// <summary>In the order of their names, so that it does not matter which is used first.</summary>
    readonly SortedDictionary<string, Running> managers = new(StringComparer.Ordinal);
    public Run Run => run;

    public void Add<State, Self>(Manager<State, Self> manager, bool isCommand, object effect)
    {
        if (!managers.TryGetValue(manager.Name, out var running))
            managers[manager.Name] = running = new Running<State, Self>(manager, this);
        (isCommand ? running.Commands : running.Subscriptions).Add(effect);
    }

    protected void Dispatch()
    {
        foreach (var running in managers.Values)
            running.Dispatch();
    }

    public abstract void Deliver(object message);
}

sealed class App<M, G>(Run run, Fn<G, Fn<M, ElmTuple<M, Cmd<G>>>> update, Fn<M, Sub<G>> subscriptions) : App(run)
{
    M model;

    sealed class Boxed : Fn<G, object>
    {
        public override object Call(G message) => message;
    }

    static readonly Boxed boxed = new();

    public void Take(ElmTuple<M, Cmd<G>> next)
    {
        model = next.Item0;
        next.Item1.Effect.Gather(boxed, this);
        subscriptions.Call(model).Effect.Gather(boxed, this);
        Dispatch();
    }

    public override void Deliver(object message) => Take(Apply.Call2(update, (G)message, model));
}

/// <summary>Elm's <c>Program flags model msg</c>: the three functions it was made from, which only this class calls.</summary>
[ElmType("Platform.Program")]
public sealed class Program<F, M, G>(
    Fn<F, ElmTuple<M, Cmd<G>>> init,
    Fn<M, Sub<G>> subscriptions,
    Fn<G, Fn<M, ElmTuple<M, Cmd<G>>>> update
) : ElmValue, IElmProgram
{
    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");

    /// <summary>Runs until nothing more can happen: no work, no timers and nothing subscribed to.</summary>
    public async Task Run(F flags, Services services, CancellationToken stop = default)
    {
        var run = new Run(services, stop);
        run.Post(() => new App<M, G>(run, update, subscriptions).Take(init.Call(flags)));
        await run.Completion();
        stop.ThrowIfCancellationRequested();
    }

    async Task<int> IElmProgram.Run(Services services, CancellationToken stop)
    {
        if (typeof(F) != typeof(Unit))
            throw new InvalidOperationException("This program takes flags. Run it with Program.Run and give them.");
        await Run(default, services, stop);
        return 0;
    }
}

public static class Platform
{
    [Elm("Elm.Kernel.Platform.worker")]
    public static Program<F, M, G> Worker<F, M, G>(
        Fn<F, ElmTuple<M, Cmd<G>>> init,
        Fn<M, Sub<G>> subscriptions,
        Fn<G, Fn<M, ElmTuple<M, Cmd<G>>>> update
    ) => new(init, subscriptions, update);

    [Elm("Elm.Kernel.Platform.sendToApp")]
    public static Task<X, Unit> SendToApp<M, A, X>(Router<M, A> router, M message) =>
        Work.Now<X, Unit>(_ =>
        {
            router.ToApp(message);
            return default;
        });

    [Elm("Elm.Kernel.Platform.sendToSelf")]
    public static Task<X, Unit> SendToSelf<A, M, X>(Router<A, M> router, M message) =>
        Work.Now<X, Unit>(_ =>
        {
            router.ToSelfUnless(default, message);
            return default;
        });

    [Elm("Elm.Kernel.Platform.batch#command")]
    public static Cmd<M> Batch<M>(ElmList<Cmd<M>> all) =>
        new(new Several<M>(all.ToArray().Select(item => item.Effect).ToArray()));

    [Elm("Elm.Kernel.Platform.batch#subscription")]
    public static Sub<M> Batch<M>(ElmList<Sub<M>> all) =>
        new(new Several<M>(all.ToArray().Select(item => item.Effect).ToArray()));

    [Elm("Elm.Kernel.Platform.map#command")]
    public static Cmd<M> Map<A, M>(Fn<A, M> change, Cmd<A> command) => new(new Mapped<A, M>(change, command.Effect));

    [Elm("Elm.Kernel.Platform.map#subscription")]
    public static Sub<M> Map<A, M>(Fn<A, M> change, Sub<A> subscription) =>
        new(new Mapped<A, M>(change, subscription.Effect));

    [Elm("manager:command of command")]
    public static Cmd<M> Command<State, Self, Shared, M, Local>(
        string name,
        Task<Never, State> init,
        Fn<Router<object, Self>, Fn<ElmList<Shared>, Fn<State, Task<Never, State>>>> onEffects,
        Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf,
        Fn<Fn<M, object>, Fn<Local, Shared>> map,
        Local effect
    ) =>
        new(
            new Single<M, Local, Shared, State, Self>(
                new OneKind<Shared, State, Self>(name, true, init, onEffects, onSelf),
                true,
                map,
                effect
            )
        );

    [Elm("manager:subscription of subscription")]
    public static Sub<M> Subscription<State, Self, Shared, M, Local>(
        string name,
        Task<Never, State> init,
        Fn<Router<object, Self>, Fn<ElmList<Shared>, Fn<State, Task<Never, State>>>> onEffects,
        Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf,
        Fn<Fn<M, object>, Fn<Local, Shared>> map,
        Local effect
    ) =>
        new(
            new Single<M, Local, Shared, State, Self>(
                new OneKind<Shared, State, Self>(name, false, init, onEffects, onSelf),
                false,
                map,
                effect
            )
        );

    [Elm("manager:command of command+subscription")]
    public static Cmd<M> CommandOfBoth<State, Self, Shared, Other, M, Local>(
        string name,
        Task<Never, State> init,
        Fn<Router<object, Self>, Fn<ElmList<Shared>, Fn<ElmList<Other>, Fn<State, Task<Never, State>>>>> onEffects,
        Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf,
        Fn<Fn<M, object>, Fn<Local, Shared>> map,
        Local effect
    ) =>
        new(
            new Single<M, Local, Shared, State, Self>(
                new BothKinds<Shared, Other, State, Self>(name, init, onEffects, onSelf),
                true,
                map,
                effect
            )
        );

    [Elm("manager:subscription of command+subscription")]
    public static Sub<M> SubscriptionOfBoth<State, Self, Other, Shared, M, Local>(
        string name,
        Task<Never, State> init,
        Fn<Router<object, Self>, Fn<ElmList<Other>, Fn<ElmList<Shared>, Fn<State, Task<Never, State>>>>> onEffects,
        Fn<Router<object, Self>, Fn<Self, Fn<State, Task<Never, State>>>> onSelf,
        Fn<Fn<M, object>, Fn<Local, Shared>> map,
        Local effect
    ) =>
        new(
            new Single<M, Local, Shared, State, Self>(
                new BothKinds<Other, Shared, State, Self>(name, init, onEffects, onSelf),
                false,
                map,
                effect
            )
        );
}
