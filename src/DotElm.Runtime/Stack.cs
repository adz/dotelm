using System;
using System.Runtime.CompilerServices;
using System.Runtime.ExceptionServices;
using System.Threading;

namespace DotElm;

/// <summary>
/// Carries a deep recursion on when a thread's stack is nearly used up: the call that found too little left runs on a fresh
/// thread while this one waits for it.
/// </summary>
public static class Stack
{
    /// <summary>
    /// How much stack each further thread has, and how many of them one calculation may use. Together they hold about
    /// 100,000 calls or more, ten times what Elm has in a browser. Much more would let one runaway calculation hold up everything else
    /// in the process, because .NET looks at every call in progress each time it collects garbage.
    /// </summary>
    const int Size = 8 * 1024 * 1024,
        Most = 2;

    [ThreadStatic]
    static int depth;

    /// <summary>Whether this is one of the further threads, where a list of the calls in progress would be very long.</summary>
    internal static bool IsDeep => depth > 0;

    /// <summary>How far below the place where .NET was asked its answer still holds. .NET says yes only while there are
    /// at least 64 KB left, or 128 KB in a 64-bit process, so most of that is still there for whoever got a
    /// yes.</summary>
    const int Known = 16 * 1024;

    /// <summary>The lowest address at which there is room for certain, with its bits turned over, so that it is above
    /// every address on a thread that has not asked yet.</summary>
    [ThreadStatic]
    static nuint turned;

    /// <summary>Whether this thread has enough stack left for another call. Every function that calls itself asks this
    /// each time, and only one that is deeper than all before it on its thread has to ask .NET.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static unsafe bool HasRoom()
    {
        byte here;
        return (nuint)(&here) >= ~turned || Ask((nuint)(&here));
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    static bool Ask(nuint here)
    {
        if (!RuntimeHelpers.TryEnsureSufficientExecutionStack())
            return false;
        turned = ~(here - Known);
        return true;
    }

    static R Run<R>(Func<R> work, string place, long range)
    {
        var next = depth + 1;
        if (next > Most)
            throw Faults.TooDeep(place, range);
        R result = default;
        ExceptionDispatchInfo error = null;
        var thread = new Thread(
            () =>
            {
                depth = next;
                try
                {
                    result = work();
                }
                catch (Exception found)
                {
                    error = ExceptionDispatchInfo.Capture(found);
                }
            },
            Size
        );
        thread.Start();
        thread.Join();
        error?.Throw();
        return result;
    }

    public static R Continue<R>(Func<R> function, string place, long range) => Run(function, place, range);

    public static R Continue<TA, R>(Func<TA, R> function, TA a, string place, long range) =>
        Run(() => function(a), place, range);

    public static R Continue<TA, TB, R>(Func<TA, TB, R> function, TA a, TB b, string place, long range) =>
        Run(() => function(a, b), place, range);

    public static R Continue<TA, TB, TC, R>(Func<TA, TB, TC, R> function, TA a, TB b, TC c, string place, long range) =>
        Run(() => function(a, b, c), place, range);

    public static R Continue<TA, TB, TC, TD, R>(
        Func<TA, TB, TC, TD, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        string place,
        long range
    ) => Run(() => function(a, b, c, d), place, range);

    public static R Continue<TA, TB, TC, TD, TE, R>(
        Func<TA, TB, TC, TD, TE, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, R>(
        Func<TA, TB, TC, TD, TE, TF, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        TL l,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k, l), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        TL l,
        TM m,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k, l, m), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        TL l,
        TM m,
        TN n,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k, l, m, n), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, TO, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, TO, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        TL l,
        TM m,
        TN n,
        TO o,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o), place, range);

    public static R Continue<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, TO, TP, R>(
        Func<TA, TB, TC, TD, TE, TF, TG, TH, TI, TJ, TK, TL, TM, TN, TO, TP, R> function,
        TA a,
        TB b,
        TC c,
        TD d,
        TE e,
        TF f,
        TG g,
        TH h,
        TI i,
        TJ j,
        TK k,
        TL l,
        TM m,
        TN n,
        TO o,
        TP p,
        string place,
        long range
    ) => Run(() => function(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p), place, range);
}
