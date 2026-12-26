using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;

namespace DotElm.Core;

/// <summary>
/// Writes a regular expression of JavaScript as one of .NET that matches the same. They differ in what a letter, a
/// space and the end of a line are, in how groups are numbered, and in what they refuse. The .NET one has no
/// options, and characters go by their code wherever one could have a meaning.
/// </summary>
sealed class JavaScriptPattern
{
    /// <summary>JavaScript has no such pattern.</summary>
    sealed class Refused : Exception;

    const string LineEnds = @"\n\r\u2028\u2029";
    const string Word = "[A-Za-z0-9_]";
    const string OtherThanAscii = @"(?![\u0000-\u007F])";

    readonly string pattern;
    readonly bool ignoresCase;
    readonly bool isMultiline;
    readonly StringBuilder made = new();
    readonly Dictionary<string, int> names = [];
    readonly int groups;
    int place;
    int opened;

    JavaScriptPattern(string pattern, bool ignoresCase, bool isMultiline)
    {
        this.pattern = pattern;
        this.ignoresCase = ignoresCase;
        this.isMultiline = isMultiline;
        groups = CountGroups();
    }

    /// <summary>Null for a pattern that JavaScript refuses.</summary>
    public static string Translate(string pattern, bool ignoresCase, bool isMultiline)
    {
        try
        {
            var one = new JavaScriptPattern(pattern, ignoresCase, isMultiline);
            one.Choices();
            return one.place == pattern.Length ? one.made.ToString() : null;
        }
        catch (Refused)
        {
            return null;
        }
    }

    bool Has(string next) => string.CompareOrdinal(pattern, place, next, 0, next.Length) == 0;

    bool Take(string next)
    {
        if (!Has(next))
            return false;
        place += next.Length;
        return true;
    }

    char Next() => place < pattern.Length ? pattern[place++] : throw new Refused();

    /// <summary>A pattern can refer to a group that comes later, so all are counted first.</summary>
    int CountGroups()
    {
        var count = 0;
        var isInClass = false;
        for (place = 0; place < pattern.Length; place++)
            if (pattern[place] == '\\')
                place++;
            else if (isInClass)
                isInClass = pattern[place] != ']';
            else if (pattern[place] == '[')
                isInClass = true;
            else if (Has("(?<") && !Has("(?<=") && !Has("(?<!"))
            {
                count++;
                place += 3;
                if (!names.TryAdd(Name(), count))
                    throw new Refused();
                place--;
            }
            else if (Has("(") && !Has("(?"))
                count++;
        place = 0;
        return count;
    }

    string Name()
    {
        var end = pattern.IndexOf('>', place);
        if (end <= place)
            throw new Refused();
        var name = pattern[place..end];
        if (char.IsAsciiDigit(name[0]) || !name.All(unit => char.IsLetterOrDigit(unit) || unit is '_' or '$'))
            throw new Refused();
        place = end + 1;
        return name;
    }

    void Choices()
    {
        while (place < pattern.Length && pattern[place] != ')')
            if (Take("|"))
                made.Append('|');
            else if (Take("^"))
                made.Append(isMultiline ? $@"(?<=\A|[{LineEnds}])" : @"\A");
            else if (Take("$"))
                made.Append(isMultiline ? $@"(?=[{LineEnds}]|\z)" : @"\z");
            else if (Take(@"\b"))
                made.Append($"(?:(?<={Word})(?!{Word})|(?<!{Word})(?={Word}))");
            else if (Take(@"\B"))
                made.Append($"(?:(?<={Word})(?={Word})|(?<!{Word})(?!{Word}))");
            else if (Has("*") || Has("+") || Has("?") || Quantifier() > 0)
                throw new Refused();
            else
            {
                var isBehind = Has("(?<=") || Has("(?<!");
                Atom();
                if (!isBehind)
                    Repeated();
            }
    }

    void Atom()
    {
        if (Take("("))
            Group();
        else if (Take("."))
            made.Append($"[^{LineEnds}]");
        else if (Take("["))
            Class();
        else if (Take(@"\"))
            Escape();
        else
            One(Next());
    }

    /// <summary>
    /// Every group has its number, as .NET gives the ones with names theirs last.
    /// </summary>
    void Group()
    {
        if (Take("?:"))
            made.Append("(?:");
        else if (Take("?="))
            made.Append("(?=");
        else if (Take("?!"))
            made.Append("(?!");
        else if (Take("?<="))
            made.Append("(?<=");
        else if (Take("?<!"))
            made.Append("(?<!");
        else if (Take("?<"))
        {
            Name();
            made.Append($"(?<{++opened}>");
        }
        else if (Has("?"))
            throw new Refused();
        else
            made.Append($"(?<{++opened}>");
        Choices();
        if (!Take(")"))
            throw new Refused();
        made.Append(')');
    }

    /// <summary>How long the quantifier in braces here is. Other braces are characters as they are.</summary>
    int Quantifier()
    {
        if (!Has("{"))
            return 0;
        var end = place + 1;
        while (end < pattern.Length && char.IsAsciiDigit(pattern[end]))
            end++;
        if (end == place + 1)
            return 0;
        if (end < pattern.Length && pattern[end] == ',')
            end++;
        while (end < pattern.Length && char.IsAsciiDigit(pattern[end]))
            end++;
        return end < pattern.Length && pattern[end] == '}' ? end + 1 - place : 0;
    }

    void Repeated()
    {
        var length = Has("*") || Has("+") || Has("?") ? 1 : Quantifier();
        if (length == 0)
            return;
        made.Append(pattern, place, length);
        place += length;
        if (Take("?"))
            made.Append('?');
    }

    void Escape()
    {
        if (Set() is { } set)
        {
            Append(set, false);
            return;
        }
        var start = place;
        if (names.Count > 0 && Take("k"))
            Again(Take("<") && names.TryGetValue(Name(), out var group) ? group : throw new Refused());
        else if (Number() is var number && number > 0 && number <= groups)
            Again(number);
        else
        {
            place = start;
            One(Unit(false));
        }
    }

    /// <summary>The number here, or 0.</summary>
    int Number()
    {
        var number = 0;
        if (Has("0"))
            return 0;
        for (; place < pattern.Length && char.IsAsciiDigit(pattern[place]) && number < 100000; place++)
            number = number * 10 + pattern[place] - '0';
        return number;
    }

    /// <summary>What a group matched. JavaScript finds nothing, and .NET no match, when it has not matched.</summary>
    void Again(int group) => made.Append($@"(?({group}){(ignoresCase ? "(?i:" : "(?:")}\{group})|)");

    /// <summary>The characters of `\d` and such after a backslash, or null for another escape.</summary>
    List<(char From, char To)> Set()
    {
        if (place >= pattern.Length)
            throw new Refused();
        List<(char, char)> set = char.ToLowerInvariant(pattern[place]) switch
        {
            'd' => [('0', '9')],
            'w' => [('0', '9'), ('A', 'Z'), ('_', '_'), ('a', 'z')],
            's' =>
            [
                ('\t', '\r'),
                (' ', ' '),
                ('\u00a0', '\u00a0'),
                ('\u1680', '\u1680'),
                ('\u2000', '\u200a'),
                ('\u2028', '\u2029'),
                ('\u202f', '\u202f'),
                ('\u205f', '\u205f'),
                ('\u3000', '\u3000'),
                ('\ufeff', '\ufeff'),
            ],
            _ => null,
        };
        if (set == null)
            return null;
        return char.IsAsciiLetterUpper(pattern[place++]) ? Others(set) : set;
    }

    /// <summary>All characters that are not in ranges, which are in order.</summary>
    static List<(char From, char To)> Others(List<(char From, char To)> ranges)
    {
        var others = new List<(char, char)>();
        var next = 0;
        foreach (var (from, to) in ranges)
        {
            if (from > next)
                others.Add(((char)next, (char)(from - 1)));
            next = to + 1;
        }
        if (next <= char.MaxValue)
            others.Add(((char)next, char.MaxValue));
        return others;
    }

    /// <summary>The one character that an escape stands for, without its backslash.</summary>
    char Unit(bool isInClass)
    {
        var start = place;
        var unit = Next();
        switch (unit)
        {
            case 't':
                return '\t';
            case 'n':
                return '\n';
            case 'v':
                return '\v';
            case 'f':
                return '\f';
            case 'r':
                return '\r';
            case 'b' when isInClass:
                return '\b';
            case 'x':
                return Hexadecimal(2) ?? 'x';
            case 'u':
                return Hexadecimal(4) ?? 'u';
            case 'c' when place < pattern.Length && char.IsAsciiLetter(pattern[place]):
                return (char)(pattern[place++] % 32);
            case 'c':
                place = start;
                return '\\';
            case >= '0' and <= '7':
                var code = unit - '0';
                var end = Math.Min(pattern.Length, start + (unit <= '3' ? 3 : 2));
                while (place < end && pattern[place] is >= '0' and <= '7')
                    code = code * 8 + pattern[place++] - '0';
                return (char)code;
            default:
                return unit;
        }
    }

    char? Hexadecimal(int length)
    {
        if (place + length > pattern.Length || !pattern.AsSpan(place, length).ToArray().All(char.IsAsciiHexDigit))
            return null;
        place += length;
        return (char)Convert.ToInt32(pattern.Substring(place - length, length), 16);
    }

    void Class()
    {
        var isOther = Take("^");
        var ranges = new List<(char, char)>();
        while (!Take("]"))
        {
            var (first, from) = Member();
            if (!Has("-") || Has("-]"))
            {
                ranges.AddRange(first);
                continue;
            }
            Take("-");
            var (second, to) = Member();
            if (from is { } low && to is { } high)
                ranges.Add(low <= high ? (low, high) : throw new Refused());
            else
                ranges.AddRange([.. first, ('-', '-'), .. second]);
        }
        Append(ranges, isOther);
    }

    /// <summary>What a part of a class has, and its character when it is a single one.</summary>
    (List<(char From, char To)> Ranges, char? Unit) Member()
    {
        var unit = Next();
        if (unit == '\\')
        {
            if (Set() is { } set)
                return (set, null);
            unit = Unit(true);
        }
        return ([(unit, unit)], unit);
    }

    void One(char unit) => Append([(unit, unit)], false);

    /// <summary>
    /// One character of these ranges, or one that is in none. In JavaScript a letter of ASCII is never the same as one
    /// outside it, as K and the sign for kelvin are in .NET.
    /// </summary>
    void Append(List<(char From, char To)> ranges, bool isOther)
    {
        var further = new StringBuilder();
        var plain = new StringBuilder();
        foreach (var (from, to) in ranges)
        {
            Write(plain, from, to);
            if (!ignoresCase)
                continue;
            Write(plain, (char)Math.Max(from, 'a'), (char)Math.Min(to, 'z'), 'A' - 'a');
            Write(plain, (char)Math.Max(from, 'A'), (char)Math.Min(to, 'Z'), 'a' - 'A');
            Write(further, (char)Math.Max(from, '\u0080'), to);
        }
        if (plain.Length == 0)
            made.Append(isOther ? @"[\s\S]" : "(?!)");
        else if (further.Length == 0)
            made.Append(isOther ? $"[^{plain}]" : $"[{plain}]");
        else
        {
            var either = $"(?:[{plain}]|{OtherThanAscii}(?i:[{further}]))";
            made.Append(isOther ? $@"(?:(?!{either})[\s\S])" : either);
        }
    }

    static void Write(StringBuilder to, char first, char last, int step = 0)
    {
        if (first > last)
            return;
        to.Append($@"\u{first + step:X4}");
        if (first < last)
            to.Append($@"-\u{last + step:X4}");
    }
}
