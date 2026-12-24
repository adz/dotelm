using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;
using System.Text;

namespace DotElm;

/// <summary>Elm's <c>(==)</c>. It goes 100 levels down by recursion and keeps anything deeper for later, as Elm's own does.</summary>
public sealed class Equality
{
    readonly string place;
    readonly long range;
    int depth;
    Stack<(object, object)> later;

    Equality(string place, long range)
    {
        this.place = place;
        this.range = range;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Equal<A>(A left, A right, string place, long range)
    {
        if (typeof(A) == typeof(long))
            return (long)(object)left == (long)(object)right;
        if (typeof(A) == typeof(double))
            return (double)(object)left == (double)(object)right;
        if (typeof(A) == typeof(bool))
            return (bool)(object)left == (bool)(object)right;
        if (typeof(A) == typeof(Rune))
            return (Rune)(object)left == (Rune)(object)right;
        if (typeof(A) == typeof(Unit))
            return true;
        if (typeof(A) == typeof(string))
            return string.Equals((string)(object)left, (string)(object)right);
        return Deep(left, right, place, range);
    }

    static bool Deep(object left, object right, string place, long range)
    {
        if (ReferenceEquals(left, right))
            return true;
        if (left is string text)
            return text.Equals(right as string);
        if (left is ElmValue value && right is ElmValue other && value.DiffersAtOnce(other))
            return false;
        var work = new Equality(place, range);
        if (!work.Parts(left, right))
            return false;
        while (work.later is { Count: > 0 })
        {
            var (a, b) = work.later.Pop();
            if (!work.Parts(a, b))
                return false;
        }
        return true;
    }

    bool Parts(object left, object right) =>
        left is ElmValue a && right is ElmValue b
            ? a.Same(b, this)
            : throw (
                IsFunction(left)
                    ? Faults.ComparedFunctions(place, range)
                    : Faults.NotAValue(left?.GetType().Name ?? "null", place, range)
            );

    /// <summary>Compares one part of two values. False means that they differ.</summary>
    public bool Add<A>(A left, A right)
    {
        if (typeof(A).IsValueType)
            return Equal(left, right, place, range);
        if (ReferenceEquals(left, right))
            return true;
        if (left is string text)
            return text.Equals(right as string);
        if (depth >= 100)
        {
            (later ??= new()).Push((left, right));
            return true;
        }
        depth++;
        var same = Parts(left, right);
        depth--;
        return same;
    }

    internal static bool IsFunction(object value)
    {
        for (var type = value?.GetType(); type is not null; type = type.BaseType)
            if (type.IsGenericType && type.GetGenericTypeDefinition() == typeof(Fn<,>))
                return true;
        return false;
    }
}

/// <summary>The order of numbers, characters, strings, and lists and tuples of them.</summary>
public static class Comparison
{
    /// <summary>Below 0, 0 or above 0. A number that is not a number comes after everything, as in Elm's own comparison.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static int Order<A>(A left, A right)
    {
        if (typeof(A) == typeof(long))
        {
            var (a, b) = ((long)(object)left, (long)(object)right);
            return a < b ? -1
                : a == b ? 0
                : 1;
        }
        if (typeof(A) == typeof(double))
        {
            var (a, b) = ((double)(object)left, (double)(object)right);
            return a < b ? -1
                : a == b ? 0
                : 1;
        }
        if (typeof(A) == typeof(Rune))
            return Units(((Rune)(object)left).Value) - Units(((Rune)(object)right).Value);
        if (typeof(A) == typeof(string))
            return string.CompareOrdinal((string)(object)left, (string)(object)right);
        return Parts(left, right);
    }

    static int Parts(object left, object right) =>
        left is string text ? string.CompareOrdinal(text, (string)right) : ((ElmValue)left).Order((ElmValue)right);

    /// <summary>Characters go in the order of their UTF-16 code units, which puts the pairs below U+E000.</summary>
    static int Units(int code) =>
        code < 0xD800 ? code
        : code < 0x10000 ? code + 0x200000
        : code;
}
