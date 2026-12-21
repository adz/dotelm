using System;
using System.Runtime.CompilerServices;
using System.Text;

[assembly: DotElm.ElmPackage("elm/core@1.0.5")]

namespace DotElm.Core;

/// <summary>The numbers of <c>Basics</c>. An <c>Int</c> that would not fit is a fault, never a different number.</summary>
public static class Numbers
{
    const MethodImplOptions Inline = MethodImplOptions.AggressiveInlining;

    [Elm("Elm.Kernel.Basics.add"), WithLiteral(nameof(AddLiteral)), MethodImpl(Inline)]
    public static N Add<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return (N)(object)((double)(object)a + (double)(object)b);
        var (x, y) = ((long)(object)a, (long)(object)b);
        var sum = unchecked(x + y);
        if (((x ^ sum) & (y ^ sum)) < 0)
            Overflow(x, "+", y, place, range);
        return (N)(object)sum;
    }

    [Elm("Elm.Kernel.Basics.sub"), WithLiteral(nameof(SubtractLiteral)), MethodImpl(Inline)]
    public static N Subtract<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return (N)(object)((double)(object)a - (double)(object)b);
        var (x, y) = ((long)(object)a, (long)(object)b);
        var difference = unchecked(x - y);
        if (((x ^ y) & (x ^ difference)) < 0)
            Overflow(x, "-", y, place, range);
        return (N)(object)difference;
    }

    [Elm("Elm.Kernel.Basics.mul"), WithLiteral(nameof(MultiplyLiteral)), MethodImpl(Inline)]
    public static N Multiply<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return (N)(object)((double)(object)a * (double)(object)b);
        var (x, y) = ((long)(object)a, (long)(object)b);
        var high = Math.BigMul(x, y, out var low);
        if (high != low >> 63)
            Overflow(x, "*", y, place, range);
        return (N)(object)low;
    }

    // With a known second operand, .NET keeps one comparison of each of these. With an unknown one they would be slower
    // than those above, because the sign that they branch on is hard to predict.

    [MethodImpl(Inline)]
    public static N AddLiteral<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return Add(a, b, place, range);
        var (x, y) = ((long)(object)a, (long)(object)b);
        var sum = unchecked(x + y);
        if (y >= 0 ? sum < x : sum > x)
            Overflow(x, "+", y, place, range);
        return (N)(object)sum;
    }

    [MethodImpl(Inline)]
    public static N SubtractLiteral<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return Subtract(a, b, place, range);
        var (x, y) = ((long)(object)a, (long)(object)b);
        var difference = unchecked(x - y);
        if (y >= 0 ? difference > x : difference < x)
            Overflow(x, "-", y, place, range);
        return (N)(object)difference;
    }

    [MethodImpl(Inline)]
    public static N MultiplyLiteral<N>(N a, N b, string place, long range)
    {
        if (typeof(N) != typeof(long))
            return Multiply(a, b, place, range);
        var (x, y) = ((long)(object)a, (long)(object)b);
        if (y <= 0)
            return Multiply(a, b, place, range);
        if (x > long.MaxValue / y || x < long.MinValue / y)
            Overflow(x, "*", y, place, range);
        return (N)(object)unchecked(x * y);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    static void Overflow(long a, string work, long b, string place, long range) =>
        throw Faults.Overflow($"{a} {work} {b}", place, range);

    [Elm("Elm.Kernel.Basics.fdiv")]
    public static double Divide(double a, double b) => a / b;

    [Elm("Elm.Kernel.Basics.idiv")]
    public static long DivideWhole(long a, long b, string place, long range) =>
        b == 0 ? 0
        : b != -1 ? a / b
        : a != long.MinValue ? -a
        : throw Faults.Overflow($"{a} // {b}", place, range);

    [Elm("Elm.Kernel.Basics.remainderBy")]
    public static long RemainderBy(long by, long number, string place, long range) =>
        by == 0 ? throw Faults.DividedByZero($"remainderBy 0 {number}", place, range)
        : by == -1 ? 0
        : number % by;

    /// <summary>The answer has the sign of the divisor.</summary>
    [Elm("Elm.Kernel.Basics.modBy")]
    public static long ModBy(long by, long number, string place, long range)
    {
        if (by == 0)
            throw Faults.DividedByZero($"modBy 0 {number}", place, range);
        if (by == -1)
            return 0;
        var left = number % by;
        return left != 0 && (left ^ by) < 0 ? left + by : left;
    }

    [Elm("Elm.Kernel.Basics.pow")]
    public static N Power<N>(N number, N power, string place, long range)
    {
        if (typeof(N) != typeof(long))
        {
            var (real, by) = ((double)(object)number, (double)(object)power);
            // ECMAScript has no answer for these, where .NET says 1.
            return (N)(object)(Math.Abs(real) == 1 && !double.IsFinite(by) ? double.NaN : Math.Pow(real, by));
        }
        var (x, n) = ((long)(object)number, (long)(object)power);
        if (n < 0)
            throw Faults.NegativeExponent(x, n, place, range);
        var (made, square, rest) = (1L, x, n);
        try
        {
            while (true)
            {
                if ((rest & 1) != 0)
                    made = checked(made * square);
                rest >>= 1;
                if (rest == 0)
                    return (N)(object)made;
                square = checked(square * square);
            }
        }
        catch (OverflowException)
        {
            throw Faults.Overflow($"{x} ^ {n}", place, range);
        }
    }

    [Elm("Elm.Kernel.Basics.toFloat")]
    public static double ToFloat(long number) => number;

    static long Whole(double rounded, string name, double number, string place, long range) =>
        rounded >= -9223372036854775808.0 && rounded < 9223372036854775808.0
            ? (long)rounded
            : throw Faults.NotAnInt(
                $"{name} {(number < 0 ? $"({Display.Real(number)})" : Display.Real(number))}",
                place,
                range
            );

    /// <summary>Halves go up, so -2.5 becomes -2.</summary>
    [Elm("Elm.Kernel.Basics.round")]
    public static long Round(double number, string place, long range)
    {
        var below = Math.Floor(number);
        return Whole(number - below >= 0.5 ? below + 1 : below, "round", number, place, range);
    }

    [Elm("Elm.Kernel.Basics.floor")]
    public static long Floor(double number, string place, long range) =>
        Whole(Math.Floor(number), "floor", number, place, range);

    [Elm("Elm.Kernel.Basics.ceiling")]
    public static long Ceiling(double number, string place, long range) =>
        Whole(Math.Ceiling(number), "ceiling", number, place, range);

    [Elm("Elm.Kernel.Basics.truncate")]
    public static long Truncate(double number, string place, long range) =>
        Whole(Math.Truncate(number), "truncate", number, place, range);

    [Elm("Elm.Kernel.Basics.sqrt")]
    public static double Sqrt(double number) => Math.Sqrt(number);

    [Elm("Elm.Kernel.Basics.log")]
    public static double Log(double number) => Math.Log(number);

    [Elm("Elm.Kernel.Basics.e")]
    public static double E() => Math.E;

    [Elm("Elm.Kernel.Basics.pi")]
    public static double Pi() => Math.PI;

    [Elm("Elm.Kernel.Basics.cos")]
    public static double Cos(double number) => Math.Cos(number);

    [Elm("Elm.Kernel.Basics.sin")]
    public static double Sin(double number) => Math.Sin(number);

    [Elm("Elm.Kernel.Basics.tan")]
    public static double Tan(double number) => Math.Tan(number);

    [Elm("Elm.Kernel.Basics.acos")]
    public static double Acos(double number) => Math.Acos(number);

    [Elm("Elm.Kernel.Basics.asin")]
    public static double Asin(double number) => Math.Asin(number);

    [Elm("Elm.Kernel.Basics.atan")]
    public static double Atan(double number) => Math.Atan(number);

    [Elm("Elm.Kernel.Basics.atan2")]
    public static double Atan2(double y, double x) => Math.Atan2(y, x);

    [Elm("Elm.Kernel.Basics.isNaN")]
    public static bool IsNaN(double number) => double.IsNaN(number);

    [Elm("Elm.Kernel.Basics.isInfinite")]
    public static bool IsInfinite(double number) => double.IsInfinity(number);

    [Elm("Elm.Kernel.Basics.not")]
    public static bool Not(bool value) => !value;

    [Elm("Elm.Kernel.Basics.and")]
    public static bool And(bool a, bool b) => a && b;

    [Elm("Elm.Kernel.Basics.or")]
    public static bool Or(bool a, bool b) => a || b;

    [Elm("Elm.Kernel.Basics.xor")]
    public static bool Xor(bool a, bool b) => a != b;

    // As in Elm, these look at the low 32 bits.
    [Elm("Elm.Kernel.Bitwise.and")]
    public static long BitAnd(long a, long b) => (int)a & (int)b;

    [Elm("Elm.Kernel.Bitwise.or")]
    public static long BitOr(long a, long b) => (int)a | (int)b;

    [Elm("Elm.Kernel.Bitwise.xor")]
    public static long BitXor(long a, long b) => (int)a ^ (int)b;

    [Elm("Elm.Kernel.Bitwise.complement")]
    public static long Complement(long a) => ~(int)a;

    [Elm("Elm.Kernel.Bitwise.shiftLeftBy")]
    public static long ShiftLeft(long by, long number) => (int)number << (int)by;

    [Elm("Elm.Kernel.Bitwise.shiftRightBy")]
    public static long ShiftRight(long by, long number) => (int)number >> (int)by;

    [Elm("Elm.Kernel.Bitwise.shiftRightZfBy")]
    public static long ShiftRightZero(long by, long number) => (uint)number >> (int)by;
}

/// <summary>Elm's <c>Order</c>.</summary>
[ElmType("Basics.Order")]
public abstract class Order(int tag) : ElmUnion(tag)
{
    public override bool IsWordy => false;

    public override bool Same(ElmValue other, Equality work) => Tag == ((Order)other).Tag;

    public sealed class LT() : Order(0)
    {
        public static readonly LT Value = new();

        public override void Show(Display to) => to.Text("LT");
    }

    public sealed class EQ() : Order(1)
    {
        public static readonly EQ Value = new();

        public override void Show(Display to) => to.Text("EQ");
    }

    public sealed class GT() : Order(2)
    {
        public static readonly GT Value = new();

        public override void Show(Display to) => to.Text("GT");
    }
}

/// <summary>Elm's <c>Maybe</c>.</summary>
[ElmType("Maybe.Maybe")]
public abstract class Maybe<A>(int tag) : ElmUnion(tag)
{
    public sealed class Just(A item0) : Maybe<A>(0)
    {
        public readonly A Item0 = item0;

        public override bool Same(ElmValue other, Equality work) => other is Just that && work.Add(Item0, that.Item0);

        public override void Show(Display to)
        {
            to.Text("Just");
            to.Argument(Item0);
        }
    }

    public sealed class Nothing() : Maybe<A>(1)
    {
        public static readonly Nothing Value = new();
        public override bool IsWordy => false;

        public override bool Same(ElmValue other, Equality work) => other is Nothing;

        public override void Show(Display to) => to.Text("Nothing");
    }
}

public static class Comparisons
{
    const MethodImplOptions Inline = MethodImplOptions.AggressiveInlining;

    [Elm("Elm.Kernel.Utils.equal"), MethodImpl(Inline)]
    public static bool Equal<A>(A a, A b, string place, long range) => Equality.Equal(a, b, place, range);

    [Elm("Elm.Kernel.Utils.notEqual"), MethodImpl(Inline)]
    public static bool NotEqual<A>(A a, A b, string place, long range) => !Equality.Equal(a, b, place, range);

    [Elm("Elm.Kernel.Utils.lt"), MethodImpl(Inline)]
    public static bool Less<A>(A a, A b) =>
        typeof(A) == typeof(long) ? (long)(object)a < (long)(object)b : Comparison.Order(a, b) < 0;

    [Elm("Elm.Kernel.Utils.gt"), MethodImpl(Inline)]
    public static bool More<A>(A a, A b) =>
        typeof(A) == typeof(long) ? (long)(object)a > (long)(object)b : Comparison.Order(a, b) > 0;

    [Elm("Elm.Kernel.Utils.le"), MethodImpl(Inline)]
    public static bool NotMore<A>(A a, A b) =>
        typeof(A) == typeof(long) ? (long)(object)a <= (long)(object)b : Comparison.Order(a, b) <= 0;

    [Elm("Elm.Kernel.Utils.ge"), MethodImpl(Inline)]
    public static bool NotLess<A>(A a, A b) =>
        typeof(A) == typeof(long) ? (long)(object)a >= (long)(object)b : Comparison.Order(a, b) >= 0;

    [Elm("Elm.Kernel.Utils.compare")]
    public static Order Compare<A>(A a, A b)
    {
        var order = Comparison.Order(a, b);
        return order < 0 ? Order.LT.Value
            : order == 0 ? Order.EQ.Value
            : Order.GT.Value;
    }

    [Elm("Elm.Kernel.Utils.append")]
    public static A Append<A>(A a, A b) =>
        typeof(A) == typeof(string) || a is string
            ? (A)(object)string.Concat((string)(object)a, (string)(object)b)
            : (A)((IAppendable)(object)a).AppendTo(b);
}

public static class Debugging
{
    /// <summary>Where <c>Debug.log</c> writes.</summary>
    public static Action<string> Log { get; set; } = Console.Error.WriteLine;

    [Elm("Elm.Kernel.Debug.toString")]
    public static string Show<A>(A value) => Display.Of(value);

    [Elm("Elm.Kernel.Debug.log")]
    public static A Write<A>(string name, A value)
    {
        Log($"{name}: {Display.Of(value)}");
        return value;
    }

    [Elm("Elm.Kernel.Debug.todo")]
    public static A Todo<A>(string message, string place, long range) => throw Faults.Todo(message, place, range);
}

/// <summary>Elm's <c>Result</c>.</summary>
[ElmType("Result.Result")]
public abstract class Result<X, A>(int tag) : ElmUnion(tag)
{
    public sealed class Ok(A item0) : Result<X, A>(0)
    {
        public readonly A Item0 = item0;

        public override bool Same(ElmValue other, Equality work) => other is Ok that && work.Add(Item0, that.Item0);

        public override void Show(Display to)
        {
            to.Text("Ok");
            to.Argument(Item0);
        }
    }

    public sealed class Err(X item0) : Result<X, A>(1)
    {
        public readonly X Item0 = item0;

        public override bool Same(ElmValue other, Equality work) => other is Err that && work.Add(Item0, that.Item0);

        public override void Show(Display to)
        {
            to.Text("Err");
            to.Argument(Item0);
        }
    }
}

/// <summary>Elm's <c>Never</c>, which has no values.</summary>
[ElmType("Basics.Never")]
public abstract class Never(int tag) : ElmUnion(tag)
{
    public sealed class JustOneMore(Never item0) : Never(0)
    {
        public readonly Never Item0 = item0;

        public override bool Same(ElmValue other, Equality work) => true;

        public override void Show(Display to) => to.Text("<internals>");
    }
}
