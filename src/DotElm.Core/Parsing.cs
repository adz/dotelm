using System;
using System.Text;

namespace DotElm.Core;

/// <summary>
/// What elm/parser leaves to the world outside. Places count in UTF-16 units, and a column is a character. An answer of
/// three numbers is a place, or -1 for nothing found, with its row and column.
/// </summary>
public static class Parsing
{
    static ElmTuple<long, long, long> After(ReadOnlySpan<char> passed, long place, long row, long column)
    {
        foreach (var unit in passed)
            if (unit == '\n')
            {
                row++;
                column = 1;
            }
            else if (!char.IsLowSurrogate(unit))
                column++;
        return new(place, row, column);
    }

    [Elm("Elm.Kernel.Parser.isSubString")]
    public static ElmTuple<long, long, long> IsNext(string part, long place, long row, long column, string text) =>
        text.AsSpan((int)place).StartsWith(part, StringComparison.Ordinal)
            ? After(part, place + part.Length, row, column)
            : new(-1, row, column);

    /// <summary>The next place, -1 for a character that is not wanted or the end, and -2 for a new line.</summary>
    [Elm("Elm.Kernel.Parser.isSubChar")]
    public static long IsNext(Fn<Rune, bool> isGood, long place, string text)
    {
        if (place >= text.Length)
            return -1;
        var next = Strings.At(text, (int)place, out var length);
        return !isGood.Call(next) ? -1
            : next.Value == '\n' ? -2
            : place + length;
    }

    [Elm("Elm.Kernel.Parser.isAsciiCode")]
    public static bool IsCode(long code, long place, string text) => place < text.Length && text[(int)place] == code;

    /// <summary>Where the text comes next. Without it, the row and column are those of the end.</summary>
    [Elm("Elm.Kernel.Parser.findSubString")]
    public static ElmTuple<long, long, long> Find(string part, long place, long row, long column, string text)
    {
        var rest = text.AsSpan((int)place);
        var passed = rest.IndexOf(part, StringComparison.Ordinal);
        return passed < 0 ? After(rest, -1, row, column) : After(rest[..passed], place + passed, row, column);
    }

    [Elm("Elm.Kernel.Parser.chompBase10")]
    public static long PassDigits(long place, string text)
    {
        while (place < text.Length && char.IsAsciiDigit(text[(int)place]))
            place++;
        return place;
    }

    /// <summary>What a hexadecimal digit stands for, or 16 for another character.</summary>
    static int Digit(char unit) =>
        char.IsAsciiDigit(unit) ? unit - '0'
        : char.IsAsciiHexDigit(unit) ? char.ToLowerInvariant(unit) - 'a' + 10
        : 16;

    /// <summary>
    /// The place after a whole number, and the number. One that is too large was not read, which the parser reports as
    /// it does for no digits. When a point or an exponent follows, the parser only uses the place.
    /// </summary>
    [Elm("Elm.Kernel.Parser.consumeBase")]
    public static ElmTuple<long, long> Read(long numberBase, long start, string text)
    {
        var number = 0L;
        var fits = true;
        var place = start;
        for (; place < text.Length; place++)
        {
            var digit = Digit(text[(int)place]);
            if (digit >= numberBase)
                break;
            fits = fits && number <= (long.MaxValue - digit) / numberBase;
            number = fits ? number * numberBase + digit : 0;
        }
        var isPart = numberBase == 10 && place < text.Length && text[(int)place] is '.' or 'e' or 'E';
        return fits || isPart ? new(place, number) : new(start, 0);
    }

    [Elm("Elm.Kernel.Parser.consumeBase16")]
    public static ElmTuple<long, long> ReadHexadecimal(long start, string text) => Read(16, start, text);
}
