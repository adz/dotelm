namespace DotElm;

/// <summary>A function value. One that takes several arguments together is an <c>Fn2</c> to <c>Fn5</c>.</summary>
public abstract class Fn<A, R>
{
    public abstract R Call(A a);

    /// <summary>The same for a caller that keeps nothing of what it gives, so that a program with marks may change it.
    /// Nobody else has the result either, or it is marked.</summary>
    public virtual R Give(A a) => Marks.Shared(Call(a));
}

public abstract class Fn2<A, B, R> : Fn<A, Fn<B, R>>
{
    public abstract R Call(A a, B b);

    /// <inheritdoc cref="Fn{A, R}.Give"/>
    public virtual R Give(A a, B b) => Marks.Shared(Call(a, b));

    public sealed override Fn<B, R> Call(A a) => new Rest(this, a);

    sealed class Rest(Fn2<A, B, R> function, A a) : Fn<B, R>
    {
        public override R Call(B b) => function.Call(a, b);

        public override R Give(B b) => function.Give(Marks.Shared(a), b);
    }
}

public abstract class Fn3<A, B, C, R> : Fn<A, Fn<B, Fn<C, R>>>
{
    public abstract R Call(A a, B b, C c);

    /// <inheritdoc cref="Fn{A, R}.Give"/>
    public virtual R Give(A a, B b, C c) => Marks.Shared(Call(a, b, c));

    public sealed override Fn<B, Fn<C, R>> Call(A a) => new Rest(this, a);

    sealed class Rest(Fn3<A, B, C, R> function, A a) : Fn2<B, C, R>
    {
        public override R Call(B b, C c) => function.Call(a, b, c);

        public override R Give(B b, C c) => function.Give(Marks.Shared(a), b, c);
    }
}

public abstract class Fn4<A, B, C, D, R> : Fn<A, Fn<B, Fn<C, Fn<D, R>>>>
{
    public abstract R Call(A a, B b, C c, D d);

    /// <inheritdoc cref="Fn{A, R}.Give"/>
    public virtual R Give(A a, B b, C c, D d) => Marks.Shared(Call(a, b, c, d));

    public sealed override Fn<B, Fn<C, Fn<D, R>>> Call(A a) => new Rest(this, a);

    sealed class Rest(Fn4<A, B, C, D, R> function, A a) : Fn3<B, C, D, R>
    {
        public override R Call(B b, C c, D d) => function.Call(a, b, c, d);

        public override R Give(B b, C c, D d) => function.Give(Marks.Shared(a), b, c, d);
    }
}

public abstract class Fn5<A, B, C, D, E, R> : Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, R>>>>>
{
    public abstract R Call(A a, B b, C c, D d, E e);

    /// <inheritdoc cref="Fn{A, R}.Give"/>
    public virtual R Give(A a, B b, C c, D d, E e) => Marks.Shared(Call(a, b, c, d, e));

    public sealed override Fn<B, Fn<C, Fn<D, Fn<E, R>>>> Call(A a) => new Rest(this, a);

    sealed class Rest(Fn5<A, B, C, D, E, R> function, A a) : Fn4<B, C, D, E, R>
    {
        public override R Call(B b, C c, D d, E e) => function.Call(a, b, c, d, e);

        public override R Give(B b, C c, D d, E e) => function.Give(Marks.Shared(a), b, c, d, e);
    }
}

/// <summary>Calls a function value with several arguments, all at once when it takes them so.</summary>
public static class Apply
{
    public static R Call2<A, B, R>(Fn<A, Fn<B, R>> function, A a, B b) =>
        function is Fn2<A, B, R> all ? all.Call(a, b) : function.Call(a).Call(b);

    public static R Call3<A, B, C, R>(Fn<A, Fn<B, Fn<C, R>>> function, A a, B b, C c) =>
        function is Fn3<A, B, C, R> all ? all.Call(a, b, c)
        : function is Fn2<A, B, Fn<C, R>> some2 ? some2.Call(a, b).Call(c)
        : Call2(function.Call(a), b, c);

    public static R Call4<A, B, C, D, R>(Fn<A, Fn<B, Fn<C, Fn<D, R>>>> function, A a, B b, C c, D d) =>
        function is Fn4<A, B, C, D, R> all ? all.Call(a, b, c, d)
        : function is Fn3<A, B, C, Fn<D, R>> some3 ? some3.Call(a, b, c).Call(d)
        : function is Fn2<A, B, Fn<C, Fn<D, R>>> some2 ? Call2(some2.Call(a, b), c, d)
        : Call3(function.Call(a), b, c, d);

    public static R Call5<A, B, C, D, E, R>(Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, R>>>>> function, A a, B b, C c, D d, E e) =>
        function is Fn5<A, B, C, D, E, R> all ? all.Call(a, b, c, d, e)
        : function is Fn4<A, B, C, D, Fn<E, R>> some4 ? some4.Call(a, b, c, d).Call(e)
        : function is Fn3<A, B, C, Fn<D, Fn<E, R>>> some3 ? Call2(some3.Call(a, b, c), d, e)
        : function is Fn2<A, B, Fn<C, Fn<D, Fn<E, R>>>> some2 ? Call3(some2.Call(a, b), c, d, e)
        : Call4(function.Call(a), b, c, d, e);

    // The same for a caller that keeps nothing of what it gives, as `Fn.Give`.

    public static R Give2<A, B, R>(Fn<A, Fn<B, R>> function, A a, B b) =>
        function is Fn2<A, B, R> all ? all.Give(a, b) : function.Give(a).Give(b);

    public static R Give3<A, B, C, R>(Fn<A, Fn<B, Fn<C, R>>> function, A a, B b, C c) =>
        function is Fn3<A, B, C, R> all ? all.Give(a, b, c)
        : function is Fn2<A, B, Fn<C, R>> some2 ? some2.Give(a, b).Give(c)
        : Give2(function.Give(a), b, c);

    public static R Give4<A, B, C, D, R>(Fn<A, Fn<B, Fn<C, Fn<D, R>>>> function, A a, B b, C c, D d) =>
        function is Fn4<A, B, C, D, R> all ? all.Give(a, b, c, d)
        : function is Fn3<A, B, C, Fn<D, R>> some3 ? some3.Give(a, b, c).Give(d)
        : function is Fn2<A, B, Fn<C, Fn<D, R>>> some2 ? Give2(some2.Give(a, b), c, d)
        : Give3(function.Give(a), b, c, d);

    public static R Give5<A, B, C, D, E, R>(Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, R>>>>> function, A a, B b, C c, D d, E e) =>
        function is Fn5<A, B, C, D, E, R> all ? all.Give(a, b, c, d, e)
        : function is Fn4<A, B, C, D, Fn<E, R>> some4 ? some4.Give(a, b, c, d).Give(e)
        : function is Fn3<A, B, C, Fn<D, Fn<E, R>>> some3 ? Give2(some3.Give(a, b, c), d, e)
        : function is Fn2<A, B, Fn<C, Fn<D, Fn<E, R>>>> some2 ? Give3(some2.Give(a, b), c, d, e)
        : Give4(function.Give(a), b, c, d, e);
}
