using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

namespace DotElm;

/// <summary>What stops a pure program: something its types cannot rule out.</summary>
public sealed class ElmFault(string code, string place, long range, string expected, string found, string fix)
    : Exception
{
    readonly bool deep = Stack.IsDeep;

    /// <summary>
    /// How a call on the stack is named: its class, the assembly of that and the method, or nothing when it is not
    /// known. A program that is compiled ahead of time has no methods to ask. Its start sets the way that .NET has for
    /// that since version 9.
    /// </summary>
    public static Func<StackFrame, (string Home, string Assembly, string Method)> NameOf { get; set; } = NameOfMethod;

    [UnconditionalSuppressMessage("Trimming", "IL2026", Justification = "A method that is not there gives no name.")]
    static (string, string, string) NameOfMethod(StackFrame frame) =>
        frame.GetMethod() is { DeclaringType: { } home } method
            ? (home.FullName, home.Assembly.FullName, method.Name)
            : default;

    public string Code => code;

    /// <summary>The source file and the definition, such as <c>src/Main.elm Main.total</c>.</summary>
    public string Place => place;
    public (int Line, int Column) Start => ((int)(range >> 44), (int)(range >> 32) & 0xfff);
    public (int Line, int Column) End => ((int)(range >> 12) & 0xfffff, (int)range & 0xfff);
    public string Expected => expected;
    public string Found => found;
    public string Fix => fix;
    public override string StackTrace
    {
        get
        {
            // Optimised .NET code can inline every Elm frame. Keep the fault's precise origin without disabling inlining.
            var at = place.LastIndexOf(' ');
            var file = at < 0 ? place : place[..at];
            return $"Elm source: {file}:line {Start.Line} ({(at < 0 ? place : place[(at + 1)..])}){Environment.NewLine}{base.StackTrace}";
        }
    }
    public override string Message
    {
        get
        {
            var at = place.IndexOf(' ');
            return $"{(at < 0 ? place : place[..at])}:{Start.Line}:{Start.Column}: {code}: expected {expected}; found {found}. {fix}"
                + (at < 0 ? "" : $" (in {string.Join(", from ", Calls)})");
        }
    }

    /// <summary>The Elm definitions that were being worked out, innermost first and at most six. .NET may have merged small ones.
    /// After very deep recursion there is only the innermost.</summary>
    public IReadOnlyList<string> Calls
    {
        get
        {
            var calls = new List<string> { place[(place.IndexOf(' ') + 1)..] };
            if (deep)
                return calls;
            foreach (var frame in new StackTrace(this, false).GetFrames())
            {
                var (home, assembly, method) = NameOf(frame);
                if (calls.Count == 6)
                    break;
                if (
                    home is null
                    || !Host.IsImageAssembly(assembly)
                    || home == "Image"
                    // The class of a function value, which only calls the function.
                    || home.StartsWith('^')
                )
                    continue;
                var name = home.IndexOf('/') is var mark and >= 0
                    ? home[..mark] + "." + home[(mark + 1)..].Split('.', '`', '\'')[0]
                    : home + "." + method.Split('.')[0];
                if (calls[^1] != name)
                    calls.Add(name);
            }
            return calls;
        }
    }
}

/// <summary>A program could ask for services that it was not given. Nothing of it has run.</summary>
public sealed class MissingServices(IReadOnlyList<Need> needs) : Exception
{
    public IReadOnlyList<Need> Needs => needs;
    public override string Message =>
        string.Join(
            "\n",
            needs.Select(need =>
            {
                var at = need.Place.IndexOf(' ');
                return $"{(at < 0 ? need.Place : need.Place[..at])}:{(int)(need.Range >> 44)}:{(int)(need.Range >> 32) & 0xfff}: B001: expected a service of type {need.Service} for {need.Function}; found none. Add one with services.With<{need.Service.Name}>(...).";
            })
        );
}

/// <summary>
/// A place is the file and the definition; a range packs its start and end as line, column, line, column in 20, 12, 20 and 12 bits.
/// </summary>
public static class Faults
{
    public static Exception Overflow(string work, string place, long range) =>
        new ElmFault(
            "F001",
            place,
            range,
            "an Int between -9223372036854775808 and 9223372036854775807",
            work,
            "Use smaller numbers, or a Float."
        );

    public static Exception DividedByZero(string work, string place, long range) =>
        new ElmFault("F002", place, range, "a divisor other than 0", work, "Check for 0 first.");

    public static Exception NegativeExponent(long number, long power, string place, long range) =>
        new ElmFault(
            "F003",
            place,
            range,
            "an Int to a power of 0 or more",
            $"{number} ^ {power}",
            "Use Floats: toFloat n ^ -1."
        );

    public static Exception NotAnInt(string work, string place, long range) =>
        new ElmFault(
            "F004",
            place,
            range,
            "a Float that fits in an Int",
            work,
            "Check the number first, with isNaN or isInfinite for example."
        );

    public static Exception ComparedFunctions(string place, long range) =>
        new ElmFault(
            "F005",
            place,
            range,
            "values that (==) can compare",
            "two functions",
            "Compare something that the functions were made from."
        );

    public static Exception Todo(string message, string place, long range) =>
        new ElmFault("F006", place, range, "finished code", $"Debug.todo: {message}", "Write this part.");

    public static Exception TooDeep(string place, long range) =>
        new ElmFault(
            "F007",
            place,
            range,
            "calls that end",
            "calls nested beyond the limit",
            "Check that the recursion stops, or make the recursive call the last thing the function does."
        );

    public static Exception NeedsItself(string place, long range) =>
        new ElmFault(
            "F008",
            place,
            range,
            "a value that can be worked out",
            "one that needs itself first",
            "Put the recursive use inside a function."
        );

    public static Exception Missing(IReadOnlyList<Need> needs) => new MissingServices(needs);

    public static Exception NotAValue(string what, string place, long range) =>
        new ElmFault(
            "F009",
            place,
            range,
            "a value from Elm or a library that describes its types",
            what,
            "Correct the library's .NET code."
        );
}
