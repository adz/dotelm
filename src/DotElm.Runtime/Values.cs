using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Diagnostics.CodeAnalysis;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Runtime.ExceptionServices;
using System.Runtime.Loader;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace DotElm;

/// <summary>Elm's <c>()</c>.</summary>
public readonly struct Unit { }

/// <summary>A value with parts.</summary>
public abstract class ElmValue
{
    /// <summary>Compares the parts with those of another value of the same type, with <see cref="Equality.Add"/>.</summary>
    public abstract bool Same(ElmValue other, Equality work);
    public abstract void Show(Display to);

    /// <summary>Whether another value of the same type surely differs, without a look at its parts. False says nothing.
    /// </summary>
    public virtual bool DiffersAtOnce(ElmValue other) => false;

    /// <summary>The order of two lists or tuples of the same type.</summary>
    public virtual int Order(ElmValue other) => throw new InvalidOperationException("This type has no order.");
}

/// <summary>A value that a finished program may write into. A list is none, as it has so many items.</summary>
public abstract class ElmPart : ElmValue
{
    /// <summary>Whether somebody else may have this value too. A program with marks writes into a value without one
    /// when it has the last name of it. It is never cleared, so two threads may both set it.</summary>
    public bool Shared;

    /// <summary>Marks the parts of a record, before a copy of it that has them too.</summary>
    public virtual void ShareParts() { }
}

/// <summary>A value of a custom type. Each case is a nested class, with its arguments in <c>Item0</c> onwards.</summary>
public abstract class ElmUnion(int tag) : ElmPart, IWordy
{
    public readonly int Tag = tag;

    /// <summary>Whether it is written with arguments after its name.</summary>
    public virtual bool IsWordy => true;

    public override bool DiffersAtOnce(ElmValue other) => other is ElmUnion that && Tag != that.Tag;
}

/// <summary>What <c>(++)</c> joins, besides strings.</summary>
public interface IAppendable
{
    object AppendTo(object other);
}

/// <summary>An immutable list. The empty one is <see cref="Empty"/>.</summary>
public sealed class ElmList<A> : ElmValue, IAppendable
{
    public static readonly ElmList<A> Empty = new(default, null);
    public readonly A Head;

    /// <summary>Null only in the empty list.</summary>
    public ElmList<A> Tail => tail;
    ElmList<A> tail;

    public ElmList(A head, ElmList<A> tail)
    {
        Head = head;
        this.tail = tail;
    }

    public bool IsEmpty => tail is null;

    /// <summary>Builds a list from its first item to its last.</summary>
    public struct Builder
    {
        ElmList<A> first,
            last;

        public void Add(A item)
        {
            var next = new ElmList<A>(item, Empty);
            if (last is null)
                first = next;
            else
                last.tail = next;
            last = next;
        }

        /// <summary>Nothing may be added after this.</summary>
        public ElmList<A> Finish(ElmList<A> rest = null)
        {
            if (last is null)
                return rest ?? Empty;
            if (rest is not null)
                last.tail = rest;
            return first;
        }
    }

    public static ElmList<A> Of(params A[] items)
    {
        var list = Empty;
        for (var index = items.Length - 1; index >= 0; index--)
            list = new ElmList<A>(items[index], list);
        return list;
    }

    public A[] ToArray()
    {
        var count = 0;
        for (var at = this; !at.IsEmpty; at = at.Tail)
            count++;
        var items = new A[count];
        var index = 0;
        for (var at = this; !at.IsEmpty; at = at.Tail)
            items[index++] = at.Head;
        return items;
    }

    object IAppendable.AppendTo(object other) => Append((ElmList<A>)other);

    public ElmList<A> Append(ElmList<A> other)
    {
        if (other.IsEmpty)
            return this;
        var made = new Builder();
        for (var at = this; !at.IsEmpty; at = at.Tail)
            made.Add(at.Head);
        return made.Finish(other);
    }

    public override bool DiffersAtOnce(ElmValue other) => other is ElmList<A> that && IsEmpty != that.IsEmpty;

    public override bool Same(ElmValue other, Equality work)
    {
        var that = (ElmList<A>)other;
        return IsEmpty || that.IsEmpty
            ? IsEmpty == that.IsEmpty
            : work.Add(Head, that.Head) && work.Add(Tail, that.Tail);
    }

    public override int Order(ElmValue other)
    {
        var (left, right) = (this, (ElmList<A>)other);
        for (; !left.IsEmpty && !right.IsEmpty; (left, right) = (left.Tail, right.Tail))
        {
            var order = Comparison.Order(left.Head, right.Head);
            if (order != 0)
                return order;
        }
        return (left.IsEmpty ? 0 : 1) - (right.IsEmpty ? 0 : 1);
    }

    public override void Show(Display to)
    {
        to.Text("[");
        for (var at = this; !at.IsEmpty; at = at.Tail)
        {
            if (at != this)
                to.Text(",");
            to.Part(at.Head);
        }
        to.Text("]");
    }
}

public sealed class ElmTuple<A, B>(A item0, B item1) : ElmPart
{
    public readonly A Item0 = item0;
    public readonly B Item1 = item1;

    public override bool Same(ElmValue other, Equality work) =>
        other is ElmTuple<A, B> that && work.Add(Item0, that.Item0) && work.Add(Item1, that.Item1);

    public override int Order(ElmValue other)
    {
        var that = (ElmTuple<A, B>)other;
        var order = Comparison.Order(Item0, that.Item0);
        return order != 0 ? order : Comparison.Order(Item1, that.Item1);
    }

    public override void Show(Display to)
    {
        to.Text("(");
        to.Part(Item0);
        to.Text(",");
        to.Part(Item1);
        to.Text(")");
    }
}

public sealed class ElmTuple<A, B, C>(A item0, B item1, C item2) : ElmPart
{
    public readonly A Item0 = item0;
    public readonly B Item1 = item1;
    public readonly C Item2 = item2;

    public override bool Same(ElmValue other, Equality work) =>
        other is ElmTuple<A, B, C> that
        && work.Add(Item0, that.Item0)
        && work.Add(Item1, that.Item1)
        && work.Add(Item2, that.Item2);

    public override int Order(ElmValue other)
    {
        var that = (ElmTuple<A, B, C>)other;
        var order = Comparison.Order(Item0, that.Item0);
        if (order == 0)
            order = Comparison.Order(Item1, that.Item1);
        return order != 0 ? order : Comparison.Order(Item2, that.Item2);
    }

    public override void Show(Display to)
    {
        to.Text("(");
        to.Part(Item0);
        to.Text(",");
        to.Part(Item1);
        to.Text(",");
        to.Part(Item2);
        to.Text(")");
    }
}

/// <summary>A number in code that works for both <c>Int</c> and <c>Float</c>.</summary>
public static class Number
{
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static A Literal<A>(long whole, double real) =>
        typeof(A) == typeof(long) ? (A)(object)whole
        : typeof(A) == typeof(double) ? (A)(object)real
        : throw new InvalidOperationException("A number is an Int or a Float.");

    /// <summary>One too large for an <c>Int</c>.</summary>
    public static A Large<A>(string text, double real, string place, long range) =>
        typeof(A) == typeof(double) ? (A)(object)real : throw Faults.Overflow(text, place, range);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Is<A>(A number, long whole, double real) =>
        typeof(A) == typeof(long) ? (long)(object)number == whole : (double)(object)number == real;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static A Negate<A>(A number, string place, long range)
    {
        if (typeof(A) == typeof(long))
        {
            var whole = (long)(object)number;
            if (whole == long.MinValue)
                throw Faults.Overflow("-(-9223372036854775808)", place, range);
            return (A)(object)-whole;
        }
        return (A)(object)-(double)(object)number;
    }
}

/// <summary>Marks the .NET method that implements a function without an Elm body, by the name of its signature.</summary>
/// <remarks>
/// Its type parameters are the signature's type variables, in any order, and a record argument arrives as its fields in the
/// order of their names. It may end with <c>string place, long range</c>, which say
/// where the call is.
/// </remarks>
[AttributeUsage(AttributeTargets.Method, AllowMultiple = true)]
public sealed class ElmAttribute(string signature) : Attribute
{
    public string Signature => signature;
}

/// <summary>Marks the .NET class that represents an Elm type, such as <c>Maybe.Maybe</c>.</summary>
/// <remarks>For a custom type with visible cases it must have the shape that generated ones have.</remarks>
[AttributeUsage(AttributeTargets.Class | AttributeTargets.Struct, AllowMultiple = true)]
public sealed class ElmTypeAttribute(string name) : Attribute
{
    public string Name => name;
}

/// <summary>Says that a type is represented by a .NET class which cannot carry an <c>ElmType</c> of its own.</summary>
[AttributeUsage(AttributeTargets.Assembly, AllowMultiple = true)]
public sealed class ElmTypeIsAttribute(string name, Type type) : Attribute
{
    public string Name => name;
    public Type Type => type;
}

/// <summary>
/// Names the method to call instead when the last argument is an <c>Int</c> written in the code. It is in the same
/// class, with the same signature and answers, and is quicker because .NET works out part of it while compiling.
/// </summary>
[AttributeUsage(AttributeTargets.Method)]
public sealed class WithLiteralAttribute(string method) : Attribute
{
    public string Method => method;
}

/// <summary>A service that a program must be given if it uses this function, such as a clock or a database.</summary>
[AttributeUsage(AttributeTargets.Method, AllowMultiple = true)]
public sealed class NeedsAttribute(Type service) : Attribute
{
    public Type Service => service;
}

/// <summary>What this function does to the world around it, in a word such as <c>files</c>.</summary>
/// <remarks>
/// <c>dotelm effects</c> lists it. It only informs: <see cref="NeedsAttribute"/> says what a host must give.
/// </remarks>
[AttributeUsage(AttributeTargets.Method, AllowMultiple = true)]
public sealed class EffectAttribute(string name) : Attribute
{
    public string Name => name;
}

/// <summary>The Elm package, with its version, that an assembly's <c>Elm</c> attributes are about.</summary>
[AttributeUsage(AttributeTargets.Assembly)]
public sealed class ElmPackageAttribute(string name) : Attribute
{
    public string Name => name;
}

/// <summary>
/// Marks a public static method from <c>Services</c> to <c>Services</c> that adds what a library needs, so that
/// <c>dotelm run</c> can start programs that use it.
/// </summary>
[AttributeUsage(AttributeTargets.Method)]
public sealed class AddsServicesAttribute : Attribute;

/// <summary>
/// Marks a public static method from <c>Services</c> to <c>Services</c> that adds a simulated version of what a library
/// needs, for tests that <c>Simulate</c> runs. The services already have a <c>Seed</c> and a <c>Power</c>.
/// </summary>
[AttributeUsage(AttributeTargets.Method)]
public sealed class AddsSimulatedServicesAttribute : Attribute;

/// <summary>A compiled program.</summary>
public abstract class ElmImage
{
    /// <summary>Works out the values of all modules, if that has not been done. Nothing else of the program may be used before.</summary>
    public abstract void Start();

    /// <summary>The work of <see cref="Start"/>, which is the one to call.</summary>
    public abstract void Fill();

    /// <summary>What the parts of .NET that the program can reach need, whether or not a run gets that far.</summary>
    public abstract Need[] Needs { get; }

    /// <summary>The value the program was made for. It may be used after <see cref="Start"/>.</summary>
    public abstract object Main { get; }
}

/// <summary>A service, the Elm function that needs it, and one place that uses the function.</summary>
public sealed record Need(Type Service, string Function, string Place, long Range);

/// <summary>A value that can be run: what a program's <c>main</c> must be.</summary>
public interface IElmProgram
{
    /// <summary>Runs to the end and gives the exit code. Nothing has happened before this is called.</summary>
    Task<int> Run(Services services, CancellationToken stop);
}

/// <summary>What a program may use of the world around it, each by the type it is asked for. It never changes.</summary>
public sealed class Services
{
    public static readonly Services None = new([]);
    readonly Dictionary<Type, object> found;

    Services(Dictionary<Type, object> found) => this.found = found;

    public Services With<T>(T service)
        where T : class => new(new(found) { [typeof(T)] = service });

    public bool Has(Type service) => found.ContainsKey(service);

    /// <summary>Closes what the services hold open, such as connections, once nothing uses them any more.</summary>
    public void Close()
    {
        foreach (var service in found.Values)
            (service as IDisposable)?.Dispose();
    }

    public T Get<T>()
        where T : class =>
        found.TryGetValue(typeof(T), out var service) ? (T)service : throw new MissingServiceException(typeof(T));
}

/// <summary>Work asked for a service that the program did not get.</summary>
public sealed class MissingServiceException(Type service)
    : InvalidOperationException($"{service} was not given, and no [Needs] attribute says that it is needed.")
{
    public Type Service => service;
}

public static class Host
{
    static readonly object starting = new();

    // Without the version and the rest: a program that is compiled ahead of time tells less of that.
    static readonly HashSet<string> imageAssemblies = new();

    /// <summary>Why a program could not start. Its first value that failed looks half done after that, so trying again
    /// would
    /// blame something else.</summary>
    static readonly ConditionalWeakTable<Assembly, ExceptionDispatchInfo> failures = new();

    internal static bool IsImageAssembly(string name)
    {
        // Incremental module images are called directly, without their own Start.
        lock (starting)
            return imageAssemblies.Contains(name.Split(',')[0])
                || name.StartsWith("Elm.Module.", StringComparison.Ordinal);
    }

    /// <summary>Starts a program once, whoever asks and from whichever thread. Compiled code calls this.</summary>
    public static void Start(ElmImage image, ref int state)
    {
        lock (starting)
        {
            if (state != 0)
                return;
            var program = image.GetType().Assembly;
            if (failures.TryGetValue(program, out var failure))
                failure.Throw();
            imageAssemblies.Add(program.GetName().Name);
            try
            {
                image.Fill();
            }
            catch (Exception problem)
            {
                failures.AddOrUpdate(program, ExceptionDispatchInfo.Capture(problem));
                throw;
            }
            Volatile.Write(ref state, 1);
        }
    }

    /// <summary>Loads a compiled program beside whatever else runs in this process. It goes when nothing uses it any more.</summary>
    [RequiresUnreferencedCode(
        "Dynamic images require types that trimming cannot discover. Link the generated Image directly instead."
    )]
    [RequiresDynamicCode("Native AOT cannot load IL assemblies. Link the generated Image directly instead.")]
    public static ElmImage Load(Stream image) =>
        (ElmImage)
            Activator.CreateInstance(new AssemblyLoadContext("Elm", true).LoadFromStream(image).GetType("Image", true));

    /// <summary>Runs a program, or fails before any of it has run if it could ask for a service that is not there.</summary>
    public static async Task<int> Run(ElmImage image, Services services, CancellationToken stop = default)
    {
        var missing = image.Needs.Where(need => !services.Has(need.Service)).ToArray();
        if (missing.Length > 0)
            throw Faults.Missing(missing);
        image.Start();
        return image.Main is IElmProgram program
            ? await program.Run(services, stop)
            : throw new InvalidOperationException("This program's main is not something that runs.");
    }

    /// <summary>The exit code of a program that cannot go on. Native programs have the same.</summary>
    const int CannotGoOn = 3;

    /// <summary>What a process does that is there for one program: runs it until it ends or is told to stop, and gives
    /// the exit code. One that cannot go on says why and where.</summary>
    public static int RunToEnd(ElmImage image, Services services)
    {
        using var stop = new StopSignals();
        try
        {
            return Run(image, services, stop.Token).GetAwaiter().GetResult();
        }
        catch (OperationCanceledException) when (stop.Token.IsCancellationRequested)
        {
            return stop.Code;
        }
        // A debugger wants the exception itself.
        catch (Exception problem) when (!Debugger.IsAttached)
        {
            // Only its own trace can explain a fault in .NET code.
            Console.Error.WriteLine(problem is ElmFault ? problem.Message : problem);
            return CannotGoOn;
        }
    }
}
