using System;

namespace Reference;

// Same persistent representations and algorithms, written directly as ordinary C#.
public static class Programs
{
    private sealed class Chain<T>(long tag, T head, Chain<T> tail)
    {
        public readonly long Tag = tag;
        public readonly T Head = head;
        public readonly Chain<T> Tail = tail;
    }

    private static Chain<T> Nil<T>() => new(0, default, null);

    private static Chain<T> Reverse<T>(Chain<T> xs, Chain<T> acc)
    {
        while (xs.Tag != 0)
        {
            acc = new(1, xs.Head, acc);
            xs = xs.Tail;
        }
        return acc;
    }

    private static Chain<U> Map<T, U>(Func<T, U> f, Chain<T> xs)
    {
        var acc = Nil<U>();
        while (xs.Tag != 0)
        {
            acc = new(1, f(xs.Head), acc);
            xs = xs.Tail;
        }
        return Reverse(acc, Nil<U>());
    }

    private static Chain<T> Filter<T>(Func<T, bool> f, Chain<T> xs)
    {
        var acc = Nil<T>();
        while (xs.Tag != 0)
        {
            if (f(xs.Head))
                acc = new(1, xs.Head, acc);
            xs = xs.Tail;
        }
        return Reverse(acc, Nil<T>());
    }

    private static U Fold<T, U>(Func<T, U, U> f, U acc, Chain<T> xs)
    {
        while (xs.Tag != 0)
        {
            acc = f(xs.Head, acc);
            xs = xs.Tail;
        }
        return acc;
    }

    public static long RunList()
    {
        checked
        {
            var xs = Nil<long>();
            for (long n = 1000000; n != 0; n--)
                xs = new(1, n - 1, xs);
            long delta = 7,
                limit = 500000;
            return Fold<long, long>(
                (item, sum) => checked(item + sum),
                0,
                Filter<long>(item => item >= limit, Map<long, long>(item => checked(item + delta), xs))
            );
        }
    }

    private sealed record Model(
        long F0 = 0,
        long F1 = 0,
        long F2 = 0,
        long F3 = 0,
        long F4 = 0,
        long F5 = 0,
        long F6 = 0,
        long F7 = 0,
        long F8 = 0,
        long F9 = 0,
        long F10 = 0,
        long F11 = 0
    );

    private sealed record Message(long Tag, long Amount);

    private static Model Update(Message message, Model m) =>
        message.Tag switch
        {
            0 => m with { F0 = checked(m.F0 + message.Amount) },
            1 => m with { F1 = checked(m.F1 + message.Amount) },
            2 => m with { F2 = checked(m.F2 + message.Amount) },
            3 => m with { F3 = checked(m.F3 + message.Amount) },
            4 => m with { F4 = checked(m.F4 + message.Amount) },
            5 => m with { F5 = checked(m.F5 + message.Amount) },
            6 => m with { F6 = checked(m.F6 + message.Amount) },
            7 => m with { F7 = checked(m.F7 + message.Amount) },
            8 => m with { F8 = checked(m.F8 + message.Amount) },
            9 => m with { F9 = checked(m.F9 + message.Amount) },
            10 => m with { F10 = checked(m.F10 + message.Amount) },
            11 => m with { F11 = checked(m.F11 + message.Amount) },
            12 => m with { F0 = checked(m.F0 + message.Amount) },
            13 => m with { F1 = checked(m.F1 + message.Amount) },
            14 => m with { F2 = checked(m.F2 + message.Amount) },
            _ => m,
        };

    public static long RunUpdate()
    {
        var m = new Model();
        for (long n = 0; n != 1000000; n = checked(n + 1))
            m = Update(new(n % 15, 1), m);
        return checked(m.F0 + m.F1 + m.F2 + m.F3 + m.F4 + m.F5 + m.F6 + m.F7 + m.F8 + m.F9 + m.F10 + m.F11);
    }

    public static long RunArithmetic()
    {
        long sum = 0;
        for (long n = 1000000; n != 0; n = checked(n - 1))
            sum = checked(sum + checked(n * 17) % 1009);
        return sum;
    }
}
