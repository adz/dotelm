using System;
using System.Collections.Generic;
using System.Text;
using System.Text.RegularExpressions;

namespace DotElm.Core;

/// <summary>Elm's <c>Regex</c>. Two are equal when they are written the same for .NET.</summary>
[ElmType("elm/regex@1.0.0 Regex.Regex")]
public sealed class Pattern(string source, string translated) : ElmValue
{
    internal Regex Regex { get; } = new(translated, RegexOptions.CultureInvariant);

    public override bool Same(ElmValue other, Equality work) => Regex.ToString() == ((Pattern)other).Regex.ToString();

    public override void Show(Display to) => to.Text($"<regex {source}>");
}

/// <summary>What elm/regex leaves to the world outside: JavaScript's regular expressions.</summary>
public static class Regexes
{
    [Elm("Elm.Kernel.Regex.never")]
    public static Pattern Never() => new(".^", "(?!)");

    [Elm("Elm.Kernel.Regex.infinity")]
    public static long Infinity() => long.MaxValue;

    /// <summary>Nothing for a pattern that JavaScript refuses.</summary>
    [Elm("Elm.Kernel.Regex.fromStringWith")]
    public static Maybe<Pattern> Read(bool caseInsensitive, bool multiline, string source)
    {
        if (JavaScriptPattern.Translate(source, caseInsensitive, multiline) is not { } translated)
            return Maybe<Pattern>.Nothing.Value;
        try
        {
            return new Maybe<Pattern>.Just(new(source, translated));
        }
        catch (ArgumentException)
        {
            // Both refuse such as {2,1}.
            return Maybe<Pattern>.Nothing.Value;
        }
    }

    [Elm("Elm.Kernel.Regex.contains")]
    public static bool Contains(Pattern pattern, string text) => pattern.Regex.IsMatch(text);

    /// <summary>
    /// The matches one after another, up to one that is empty right where the last one ended. JavaScript stays there,
    /// so elm/regex stops then, or splits forever.
    /// </summary>
    static IEnumerable<Match> Following(long most, Pattern pattern, string text)
    {
        var last = -1;
        for (var place = 0; most > 0; most--)
        {
            var match = pattern.Regex.Match(text, place);
            place = match.Index + match.Length;
            if (!match.Success || place == last)
                yield break;
            yield return match;
            last = place;
        }
    }

    static ElmList<Maybe<string>> Groups(Match match)
    {
        var made = new ElmList<Maybe<string>>.Builder();
        for (var index = 1; index < match.Groups.Count; index++)
            // elm/regex does not tell a group that matched no characters from one that did not match.
            made.Add(
                match.Groups[index].Length > 0
                    ? new Maybe<string>.Just(match.Groups[index].Value)
                    : Maybe<string>.Nothing.Value
            );
        return made.Finish();
    }

    [Elm("Elm.Kernel.Regex.findAtMost")]
    public static ElmList<M> Find<M>(
        Fn<long, Fn<string, Fn<long, Fn<ElmList<Maybe<string>>, M>>>> make,
        long most,
        Pattern pattern,
        string text
    )
    {
        var made = new ElmList<M>.Builder();
        var number = 0L;
        foreach (var match in Following(most, pattern, text))
            made.Add(Apply.Call4(make, match.Index, match.Value, ++number, Groups(match)));
        return made.Finish();
    }

    [Elm("Elm.Kernel.Regex.replaceAtMost")]
    public static string Replace<M>(
        Fn<long, Fn<string, Fn<long, Fn<ElmList<Maybe<string>>, M>>>> make,
        long most,
        Pattern pattern,
        Fn<M, string> replacement,
        string text
    )
    {
        var made = new StringBuilder(text.Length);
        var place = 0;
        var number = 0L;
        for (var match = pattern.Regex.Match(text); match.Success && number < most; match = match.NextMatch())
        {
            made.Append(text, place, match.Index - place);
            made.Append(replacement.Call(Apply.Call4(make, match.Index, match.Value, ++number, Groups(match))));
            place = match.Index + match.Length;
        }
        return made.Append(text, place, text.Length - place).ToString();
    }

    [Elm("Elm.Kernel.Regex.splitAtMost")]
    public static ElmList<string> Split(long most, Pattern pattern, string text)
    {
        var made = new ElmList<string>.Builder();
        var place = 0;
        foreach (var match in Following(most < 0 ? long.MaxValue : most, pattern, text))
        {
            made.Add(text[place..match.Index]);
            place = match.Index + match.Length;
        }
        made.Add(text[place..]);
        return made.Finish();
    }
}
