using System;
using System.Text;

namespace Termacy.Elm.Core;

/// <summary>What elm/url leaves to the world outside: ECMAScript's <c>encodeURIComponent</c> and its opposite.</summary>
public static class Urls
{
    static readonly UTF8Encoding strict = new(false, true);

    static bool IsPlain(byte code) => char.IsAsciiLetterOrDigit((char)code) || "-_.!~*'()".Contains((char)code);

    [Elm("Elm.Kernel.Url.percentEncode")]
    public static string Encode(string text)
    {
        var made = new StringBuilder(text.Length);
        foreach (var code in Encoding.UTF8.GetBytes(text))
            if (IsPlain(code))
                made.Append((char)code);
            else
                made.Append('%').Append(code.ToString("X2"));
        return made.ToString();
    }

    /// <summary>Nothing for an escape that is cut short, or bytes that are not UTF-8.</summary>
    [Elm("Elm.Kernel.Url.percentDecode")]
    public static Maybe<string> Decode(string text)
    {
        if (!text.Contains('%'))
            return new Maybe<string>.Just(text);
        var made = new StringBuilder(text.Length);
        for (var index = 0; index < text.Length; )
        {
            if (text[index] != '%')
            {
                made.Append(text[index++]);
                continue;
            }
            var bytes = new byte[(text.Length - index) / 3];
            var count = 0;
            while (index < text.Length && text[index] == '%')
            {
                if (
                    index + 2 >= text.Length
                    || !char.IsAsciiHexDigit(text[index + 1])
                    || !char.IsAsciiHexDigit(text[index + 2])
                )
                    return Maybe<string>.Nothing.Value;
                bytes[count++] = Convert.ToByte(text.Substring(index + 1, 2), 16);
                index += 3;
            }
            try
            {
                made.Append(strict.GetString(bytes, 0, count));
            }
            catch (DecoderFallbackException)
            {
                return Maybe<string>.Nothing.Value;
            }
        }
        return new Maybe<string>.Just(made.ToString());
    }
}
