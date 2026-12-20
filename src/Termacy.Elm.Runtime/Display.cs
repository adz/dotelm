using System;
using System.Collections.Generic;
using System.Globalization;
using System.Text;

namespace Termacy.Elm;

/// <summary>Writes values as Elm's <c>Debug.toString</c> does, however deep they are.</summary>
public sealed class Display
{
    /// <summary>Longer text ends with an ellipsis.</summary>
    const int Most = 4_000_000;
    readonly StringBuilder text = new();
    readonly Stack<object> waiting = new();
    readonly List<object> parts = new();

    Display() { }

    public static string Of<A>(A value)
    {
        var display = new Display();
        display.Part(value);
        display.Arrange();
        while (display.waiting.TryPop(out var next))
        {
            if (display.text.Length > Most)
                return display.text.Append('…').ToString();
            if (next is Literal literal)
                display.text.Append(literal.Text);
            else if (next is ElmValue inner)
            {
                inner.Show(display);
                display.Arrange();
            }
            else
                display.text.Append(Equality.IsFunction(next) ? "<function>" : "<internals>");
        }
        return display.text.ToString();
    }

    sealed record Literal(string Text);

    void Arrange()
    {
        for (var index = parts.Count - 1; index >= 0; index--)
            waiting.Push(parts[index]);
        parts.Clear();
    }

    public void Text(string written) => parts.Add(new Literal(written));

    public void Part<A>(A value)
    {
        switch (value)
        {
            case long number:
                Text(number.ToString(CultureInfo.InvariantCulture));
                break;
            case double number:
                Text(Real(number));
                break;
            case bool truth:
                Text(truth ? "True" : "False");
                break;
            case string written:
                Text(Quoted(written, '"'));
                break;
            case Rune rune:
                Text(Quoted(rune.ToString(), '\''));
                break;
            case Unit:
                Text("()");
                break;
            default:
                parts.Add(value);
                break;
        }
    }

    /// <summary>A part that follows a name, in brackets when it would not read as one thing.</summary>
    public void Argument<A>(A value)
    {
        Text(" ");
        // A space character counts too: that is how Elm writes it.
        var bracketed = value is IWordy { IsWordy: true } || (value is Rune rune && rune.Value == ' ');
        if (bracketed)
            Text("(");
        Part(value);
        if (bracketed)
            Text(")");
    }

    /// <summary>A collection, shown by what is in it.</summary>
    public void Contents<A>(string module, A list)
    {
        Text(module);
        Text(".fromList ");
        Part(list);
    }

    public void Field<A>(bool first, string name, A value)
    {
        Text(first ? "{ " : ", ");
        Text(name);
        Text(" = ");
        Part(value);
    }

    static string Quoted(string written, char quote)
    {
        var made = new StringBuilder().Append(quote);
        foreach (var unit in written)
            made.Append(
                unit switch
                {
                    '\\' => "\\\\",
                    '\n' => "\\n",
                    '\t' => "\\t",
                    '\r' => "\\r",
                    '\v' => "\\v",
                    '\0' => "\\0",
                    _ when unit == quote => "\\" + quote,
                    _ => unit.ToString(),
                }
            );
        return made.Append(quote).ToString();
    }

    /// <summary>The shortest digits that give the number back, written as ECMAScript writes them.</summary>
    public static string Real(double number)
    {
        if (double.IsNaN(number))
            return "NaN";
        if (double.IsInfinity(number))
            return number > 0 ? "Infinity" : "-Infinity";
        if (number == 0)
            return "0";
        var sign = number < 0 ? "-" : "";
        // .NET finds the same digits, and puts the point and the exponent elsewhere.
        var shortest = Math.Abs(number).ToString("R", CultureInfo.InvariantCulture);
        var mark = shortest.IndexOf('E');
        var mantissa = mark < 0 ? shortest : shortest[..mark];
        var whole = mantissa.IndexOf('.') is var dot and >= 0 ? dot : mantissa.Length;
        var all = mantissa.Replace(".", "");
        var digits = all.TrimStart('0');
        // The number is 0.digits times ten to this power.
        var point =
            whole
            - (all.Length - digits.Length)
            + (mark < 0 ? 0 : int.Parse(shortest[(mark + 1)..], CultureInfo.InvariantCulture));
        digits = digits.TrimEnd('0');
        if (point > 0 && point <= 21)
            return sign
                + (
                    digits.Length <= point
                        ? digits + new string('0', point - digits.Length)
                        : digits[..point] + "." + digits[point..]
                );
        if (point > -6 && point <= 0)
            return sign + "0." + new string('0', -point) + digits;
        var power = point - 1;
        return sign
            + digits[..1]
            + (digits.Length > 1 ? "." + digits[1..] : "")
            + (power < 0 ? "e-" : "e+")
            + Math.Abs(power).ToString(CultureInfo.InvariantCulture);
    }
}

/// <summary>A value written as a name followed by other things.</summary>
public interface IWordy
{
    bool IsWordy { get; }
}
