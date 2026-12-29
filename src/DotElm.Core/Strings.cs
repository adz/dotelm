using System;
using System.Globalization;
using System.Linq;
using System.Text;

namespace DotElm.Core;

/// <summary>
/// Strings count in UTF-16 units and are walked in whole characters. Half of a pair on its own is walked as U+FFFD.
/// No answer depends on the machine's language.
/// </summary>
public static class Strings
{
    internal static Rune At(string text, int index, out int length)
    {
        if (char.IsHighSurrogate(text[index]) && index + 1 < text.Length && char.IsLowSurrogate(text[index + 1]))
        {
            length = 2;
            return new Rune(text[index], text[index + 1]);
        }
        length = 1;
        return char.IsSurrogate(text[index]) ? Rune.ReplacementChar : new Rune(text[index]);
    }

    static Rune Before(string text, int end, out int length)
    {
        if (end > 1 && char.IsLowSurrogate(text[end - 1]) && char.IsHighSurrogate(text[end - 2]))
        {
            length = 2;
            return new Rune(text[end - 2], text[end - 1]);
        }
        length = 1;
        return char.IsSurrogate(text[end - 1]) ? Rune.ReplacementChar : new Rune(text[end - 1]);
    }

    internal static (int, int) Between(long from, long to, int length) =>
        (
            (int)Math.Clamp(from < 0 ? from + length : from, 0, length),
            (int)Math.Clamp(to < 0 ? to + length : to, 0, length)
        );

    /// <summary>What ECMAScript's <c>\s</c> matches.</summary>
    static bool IsSpace(char unit) =>
        unit
            is >= '\t'
                and <= '\r'
                or ' '
                or '\u00a0'
                or '\u1680'
                or >= '\u2000'
                and <= '\u200a'
                or '\u2028'
                or '\u2029'
                or '\u202f'
                or '\u205f'
                or '\u3000'
                or '\ufeff';

    [Elm("Elm.Kernel.String.length")]
    public static long Length(string text) => text.Length;

    [Elm("Elm.Kernel.String.append")]
    public static string Append(string a, string b) => string.Concat(a, b);

    [Elm("Elm.Kernel.String.cons")]
    public static string Cons(Rune first, string rest) => string.Concat(first.ToString(), rest);

    [Elm("Elm.Kernel.String.uncons")]
    public static Maybe<ElmTuple<Rune, string>> Uncons(string text)
    {
        if (text.Length == 0)
            return Maybe<ElmTuple<Rune, string>>.Nothing.Value;
        var first = At(text, 0, out var length);
        return new Maybe<ElmTuple<Rune, string>>.Just(new(first, text[length..]));
    }

    [Elm("Elm.Kernel.String.fromList")]
    public static string FromList(ElmList<Rune> runes)
    {
        var made = new StringBuilder();
        for (; !runes.IsEmpty; runes = runes.Tail)
            made.Append(runes.Head.ToString());
        return made.ToString();
    }

    static readonly Maybe<Rune>.Just[] Plain =
    [
        .. Enumerable.Range(0, 128).Select(code => new Maybe<Rune>.Just(new Rune(code))),
    ];

    /// <summary><c>List.head (String.toList (String.dropLeft place text))</c> without the rest of the text.</summary>
    [Elm("Elm.Kernel.String.at")]
    public static Maybe<Rune> CharacterAt(long place, string text)
    {
        var index = Math.Max(place, 0);
        if (index >= text.Length)
            return Maybe<Rune>.Nothing.Value;
        var unit = text[(int)index];
        return unit < 128 ? Plain[unit] : new Maybe<Rune>.Just(At(text, (int)index, out _));
    }

    /// <summary><c>List.length (String.toList text)</c> without the list.</summary>
    [Elm("Elm.Kernel.String.characters")]
    public static long Characters(string text)
    {
        // Only a character of two places makes this other than the length, and hardly any text has one.
        var first = text.AsSpan().IndexOfAnyInRange('\uD800', '\uDFFF');
        if (first < 0)
            return text.Length;
        long count = first;
        for (var index = first; index < text.Length; count++)
        {
            At(text, index, out var length);
            index += length;
        }
        return count;
    }

    [Elm("Elm.Kernel.String.map")]
    public static string Map(Fn<Rune, Rune> function, string text)
    {
        var made = new StringBuilder(text.Length);
        for (var index = 0; index < text.Length; )
        {
            made.Append(function.Call(At(text, index, out var length)).ToString());
            index += length;
        }
        return made.ToString();
    }

    [Elm("Elm.Kernel.String.filter")]
    public static string Filter(Fn<Rune, bool> isGood, string text)
    {
        var made = new StringBuilder(text.Length);
        for (var index = 0; index < text.Length; )
        {
            if (isGood.Call(At(text, index, out var length)))
                made.Append(text, index, length);
            index += length;
        }
        return made.ToString();
    }

    [Elm("Elm.Kernel.String.reverse")]
    public static string Reverse(string text)
    {
        var made = new StringBuilder(text.Length);
        for (var end = text.Length; end > 0; )
        {
            Before(text, end, out var length);
            end -= length;
            made.Append(text, end, length);
        }
        return made.ToString();
    }

    [Elm("Elm.Kernel.String.foldl")]
    public static B FoldLeft<B>(Fn<Rune, Fn<B, B>> function, B state, string text)
    {
        for (var index = 0; index < text.Length; )
        {
            state = Apply.Call2(function, At(text, index, out var length), state);
            index += length;
        }
        return state;
    }

    [Elm("Elm.Kernel.String.foldr")]
    public static B FoldRight<B>(Fn<Rune, Fn<B, B>> function, B state, string text)
    {
        for (var end = text.Length; end > 0; )
        {
            state = Apply.Call2(function, Before(text, end, out var length), state);
            end -= length;
        }
        return state;
    }

    // Elm looks from the end in both of these.
    [Elm("Elm.Kernel.String.any")]
    public static bool Any(Fn<Rune, bool> isGood, string text)
    {
        for (var end = text.Length; end > 0; )
        {
            if (isGood.Call(Before(text, end, out var length)))
                return true;
            end -= length;
        }
        return false;
    }

    [Elm("Elm.Kernel.String.all")]
    public static bool All(Fn<Rune, bool> isGood, string text)
    {
        for (var end = text.Length; end > 0; )
        {
            if (!isGood.Call(Before(text, end, out var length)))
                return false;
            end -= length;
        }
        return true;
    }

    [Elm("Elm.Kernel.String.split")]
    public static JsArray<string> Split(string separator, string text)
    {
        if (separator.Length > 0)
            return new(text.Split(separator, StringSplitOptions.None));
        var units = new string[text.Length];
        for (var index = 0; index < units.Length; index++)
            units[index] = text[index].ToString();
        return new(units);
    }

    [Elm("Elm.Kernel.String.join")]
    public static string Join(string separator, JsArray<string> parts)
    {
        var all = parts.Segment;
        return string.Join(separator, all.Array, all.Offset, all.Count);
    }

    [Elm("Elm.Kernel.String.slice")]
    public static string Slice(long from, long to, string text)
    {
        var (start, end) = Between(from, to, text.Length);
        return start >= end ? "" : text[start..end];
    }

    static int TextStart(string text)
    {
        var start = 0;
        while (start < text.Length && IsSpace(text[start]))
            start++;
        return start;
    }

    static int TextEnd(string text)
    {
        var end = text.Length;
        while (end > 0 && IsSpace(text[end - 1]))
            end--;
        return end;
    }

    [Elm("Elm.Kernel.String.trim")]
    public static string Trim(string text) =>
        TextStart(text) is var start && start == text.Length ? "" : text[start..TextEnd(text)];

    [Elm("Elm.Kernel.String.trimLeft")]
    public static string TrimLeft(string text) => text[TextStart(text)..];

    [Elm("Elm.Kernel.String.trimRight")]
    public static string TrimRight(string text) => text[..TextEnd(text)];

    /// <summary>Text without words gives one empty word.</summary>
    [Elm("Elm.Kernel.String.words")]
    public static ElmList<string> Words(string text)
    {
        text = Trim(text);
        var made = new ElmList<string>.Builder();
        var start = 0;
        for (var index = 0; index < text.Length; index++)
        {
            if (!IsSpace(text[index]))
                continue;
            made.Add(text[start..index]);
            while (IsSpace(text[index + 1]))
                index++;
            start = index + 1;
        }
        made.Add(text[start..]);
        return made.Finish();
    }

    [Elm("Elm.Kernel.String.lines")]
    public static ElmList<string> Lines(string text)
    {
        var made = new ElmList<string>.Builder();
        var start = 0;
        for (var index = 0; index < text.Length; index++)
        {
            if (text[index] is not ('\r' or '\n'))
                continue;
            made.Add(text[start..index]);
            if (text[index] == '\r' && index + 1 < text.Length && text[index + 1] == '\n')
                index++;
            start = index + 1;
        }
        made.Add(text[start..]);
        return made.Finish();
    }

    [Elm("Elm.Kernel.String.contains")]
    public static bool Contains(string part, string text) => text.Contains(part, StringComparison.Ordinal);

    [Elm("Elm.Kernel.String.startsWith")]
    public static bool StartsWith(string part, string text) => text.StartsWith(part, StringComparison.Ordinal);

    [Elm("Elm.Kernel.String.endsWith")]
    public static bool EndsWith(string part, string text) => text.EndsWith(part, StringComparison.Ordinal);

    [Elm("Elm.Kernel.String.indexes")]
    public static ElmList<long> Indexes(string part, string text)
    {
        var made = new ElmList<long>.Builder();
        if (part.Length > 0)
            for (
                var at = text.IndexOf(part, StringComparison.Ordinal);
                at >= 0;
                at = text.IndexOf(part, at + part.Length, StringComparison.Ordinal)
            )
                made.Add(at);
        return made.Finish();
    }

    [Elm("Elm.Kernel.String.toUpper")]
    public static string ToUpper(string text) => Casing.Upper(text);

    [Elm("Elm.Kernel.String.toLower")]
    public static string ToLower(string text) => Casing.Lower(text);

    [Elm("Elm.Kernel.Char.toUpper"), Elm("Elm.Kernel.Char.toLocaleUpper")]
    public static Rune ToUpper(Rune rune) => rune.Value == 0x131 ? new Rune('I') : Rune.ToUpperInvariant(rune);

    [Elm("Elm.Kernel.Char.toLower"), Elm("Elm.Kernel.Char.toLocaleLower")]
    public static Rune ToLower(Rune rune) => rune.Value == 0x130 ? new Rune('i') : Rune.ToLowerInvariant(rune);

    [Elm("Elm.Kernel.Char.toCode")]
    public static long ToCode(Rune rune) => rune.Value;

    [Elm("Elm.Kernel.Char.fromCode")]
    public static Rune FromCode(long code) =>
        code is >= 0 and <= 0x10ffff && Rune.IsValid((int)code) ? new Rune((int)code) : Rune.ReplacementChar;

    [Elm("Elm.Kernel.String.fromNumber#int")]
    public static string FromInt(long number) => number.ToString(CultureInfo.InvariantCulture);

    [Elm("Elm.Kernel.String.fromNumber#float")]
    public static string FromFloat(double number) => Display.Real(number);

    /// <summary>Digits with an optional sign. A number too large for an <c>Int</c> is not one.</summary>
    [Elm("Elm.Kernel.String.toInt")]
    public static Maybe<long> ToInt(string text)
    {
        var start = text.Length > 0 && text[0] is '+' or '-' ? 1 : 0;
        for (var index = start; index < text.Length; index++)
            if (!char.IsAsciiDigit(text[index]))
                return Maybe<long>.Nothing.Value;
        return
            text.Length > start
            && long.TryParse(text, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out var number)
            ? new Maybe<long>.Just(number)
            : Maybe<long>.Nothing.Value;
    }

    [Elm("Elm.Kernel.String.toFloat")]
    public static Maybe<double> ToFloat(string text)
    {
        var body = text.Length > 0 && text[0] is '+' or '-' ? text[1..] : text;
        if (body == "Infinity")
            return new Maybe<double>.Just(text[0] == '-' ? double.NegativeInfinity : double.PositiveInfinity);
        var digits = false;
        foreach (var unit in body)
        {
            if (char.IsAsciiDigit(unit))
                digits = true;
            else if (unit is not ('.' or 'e' or 'E' or '+' or '-'))
                return Maybe<double>.Nothing.Value;
        }
        return
            digits
            && double.TryParse(
                text,
                NumberStyles.AllowLeadingSign | NumberStyles.AllowDecimalPoint | NumberStyles.AllowExponent,
                CultureInfo.InvariantCulture,
                out var number
            )
            ? new Maybe<double>.Just(number)
            : Maybe<double>.Nothing.Value;
    }
}
