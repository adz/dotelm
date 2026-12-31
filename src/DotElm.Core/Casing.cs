using System;
using System.Collections.Generic;
using System.Text;

namespace DotElm.Core;

/// <summary>
/// Unicode's full casing of strings, where one character can become several. .NET only has the simple one, and what that
/// knows depends on the language data of the computer.
/// </summary>
static class Casing
{
    /// <summary>Each character whose upper case is several, followed by them.</summary>
    const string Longer =
        "\u00dfSS;\u0149\u02bcN;\u01f0J\u030c;\u0390\u0399\u0308\u0301;\u03b0\u03a5\u0308\u0301;\u0587\u0535\u0552;"
        + "\u1e96H\u0331;\u1e97T\u0308;\u1e98W\u030a;\u1e99Y\u030a;\u1e9aA\u02be;\u1f50\u03a5\u0313;"
        + "\u1f52\u03a5\u0313\u0300;\u1f54\u03a5\u0313\u0301;\u1f56\u03a5\u0313\u0342;\u1f80\u1f08\u0399;\u1f81\u1f09\u0399;\u1f82\u1f0a\u0399;"
        + "\u1f83\u1f0b\u0399;\u1f84\u1f0c\u0399;\u1f85\u1f0d\u0399;\u1f86\u1f0e\u0399;\u1f87\u1f0f\u0399;\u1f88\u1f08\u0399;"
        + "\u1f89\u1f09\u0399;\u1f8a\u1f0a\u0399;\u1f8b\u1f0b\u0399;\u1f8c\u1f0c\u0399;\u1f8d\u1f0d\u0399;\u1f8e\u1f0e\u0399;"
        + "\u1f8f\u1f0f\u0399;\u1f90\u1f28\u0399;\u1f91\u1f29\u0399;\u1f92\u1f2a\u0399;\u1f93\u1f2b\u0399;\u1f94\u1f2c\u0399;"
        + "\u1f95\u1f2d\u0399;\u1f96\u1f2e\u0399;\u1f97\u1f2f\u0399;\u1f98\u1f28\u0399;\u1f99\u1f29\u0399;\u1f9a\u1f2a\u0399;"
        + "\u1f9b\u1f2b\u0399;\u1f9c\u1f2c\u0399;\u1f9d\u1f2d\u0399;\u1f9e\u1f2e\u0399;\u1f9f\u1f2f\u0399;\u1fa0\u1f68\u0399;"
        + "\u1fa1\u1f69\u0399;\u1fa2\u1f6a\u0399;\u1fa3\u1f6b\u0399;\u1fa4\u1f6c\u0399;\u1fa5\u1f6d\u0399;\u1fa6\u1f6e\u0399;"
        + "\u1fa7\u1f6f\u0399;\u1fa8\u1f68\u0399;\u1fa9\u1f69\u0399;\u1faa\u1f6a\u0399;\u1fab\u1f6b\u0399;\u1fac\u1f6c\u0399;"
        + "\u1fad\u1f6d\u0399;\u1fae\u1f6e\u0399;\u1faf\u1f6f\u0399;\u1fb2\u1fba\u0399;\u1fb3\u0391\u0399;\u1fb4\u0386\u0399;"
        + "\u1fb6\u0391\u0342;\u1fb7\u0391\u0342\u0399;\u1fbc\u0391\u0399;\u1fc2\u1fca\u0399;\u1fc3\u0397\u0399;\u1fc4\u0389\u0399;"
        + "\u1fc6\u0397\u0342;\u1fc7\u0397\u0342\u0399;\u1fcc\u0397\u0399;\u1fd2\u0399\u0308\u0300;\u1fd3\u0399\u0308\u0301;\u1fd6\u0399\u0342;"
        + "\u1fd7\u0399\u0308\u0342;\u1fe2\u03a5\u0308\u0300;\u1fe3\u03a5\u0308\u0301;\u1fe4\u03a1\u0313;\u1fe6\u03a5\u0342;\u1fe7\u03a5\u0308\u0342;"
        + "\u1ff2\u1ffa\u0399;\u1ff3\u03a9\u0399;\u1ff4\u038f\u0399;\u1ff6\u03a9\u0342;\u1ff7\u03a9\u0342\u0399;\u1ffc\u03a9\u0399;"
        + "\ufb00FF;\ufb01FI;\ufb02FL;\ufb03FFI;\ufb04FFL;\ufb05ST;"
        + "\ufb06ST;\ufb13\u0544\u0546;\ufb14\u0544\u0535;\ufb15\u0544\u053b;\ufb16\u054e\u0546;\ufb17\u0544\u053d;";
    static readonly Dictionary<char, string> longer = Read();

    static Dictionary<char, string> Read()
    {
        var made = new Dictionary<char, string>();
        foreach (var entry in Longer.Split(';'))
            if (entry.Length > 0)
                made[entry[0]] = entry[1..];
        return made;
    }

    public static string Upper(string text)
    {
        if (Ascii.IsValid(text))
            return text.ToUpperInvariant();
        StringBuilder made = null;
        for (var index = 0; index < text.Length; index++)
        {
            if (text[index] >= '\u00df' && longer.TryGetValue(text[index], out var written))
                (made ??= new StringBuilder(text, 0, index, text.Length + 8)).Append(written);
            else
                made?.Append(text[index]);
        }
        return Changed(made?.ToString() ?? text, CharacterCasing.Upper);
    }

    public static string Lower(string text)
    {
        if (Ascii.IsValid(text))
            return text.ToLowerInvariant();
        StringBuilder made = null;
        for (var index = 0; index < text.Length; index++)
        {
            if (text[index] == '\u0130')
                (made ??= new StringBuilder(text, 0, index, text.Length + 8)).Append("i\u0307");
            // A capital sigma that ends a word has its own small form.
            else if (text[index] == '\u03a3' && EndsWord(text, index))
                (made ??= new StringBuilder(text, 0, index, text.Length + 8)).Append('\u03c2');
            else
                made?.Append(text[index]);
        }
        return Changed(made?.ToString() ?? text, CharacterCasing.Lower);
    }

    static string Changed(string text, Func<Rune, Rune> change)
    {
        var made = new StringBuilder(text.Length);
        for (var index = 0; index < text.Length; index++)
            if (!Rune.TryGetRuneAt(text, index, out var rune))
                made.Append(text[index]);
            else
            {
                made.Append(change(rune));
                index += rune.Utf16SequenceLength - 1;
            }
        return made.ToString();
    }

    static bool EndsWord(string text, int index)
    {
        var before = index;
        do before = before > 1 && char.IsSurrogatePair(text, before - 2) ? before - 2 : before - 1;
        while (before >= 0 && Ignored(text, before));
        var after = index + 1;
        while (after < text.Length && Ignored(text, after))
            after += char.IsSurrogatePair(text, after) ? 2 : 1;
        return before >= 0 && Cased(text, before) && !(after < text.Length && Cased(text, after));
    }

    static Rune At(string text, int index) =>
        Rune.TryGetRuneAt(text, index, out var rune) ? rune : Rune.ReplacementChar;

    static bool Cased(string text, int index) =>
        Rune.GetUnicodeCategory(At(text, index))
            is System.Globalization.UnicodeCategory.UppercaseLetter
                or System.Globalization.UnicodeCategory.LowercaseLetter
                or System.Globalization.UnicodeCategory.TitlecaseLetter;

    static bool Ignored(string text, int index) =>
        text[index]
            is '\''
                or '.'
                or ':'
                or '^'
                or '`'
                or '\u00a8'
                or '\u00ad'
                or '\u00af'
                or '\u00b4'
                or '\u00b7'
                or '\u00b8'
                or '\u2019'
        || Rune.GetUnicodeCategory(At(text, index))
            is System.Globalization.UnicodeCategory.NonSpacingMark
                or System.Globalization.UnicodeCategory.EnclosingMark
                or System.Globalization.UnicodeCategory.Format
                or System.Globalization.UnicodeCategory.ModifierLetter
                or System.Globalization.UnicodeCategory.ModifierSymbol;
}
