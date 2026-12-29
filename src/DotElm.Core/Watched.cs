using System;

namespace DotElm.Core;

/// <summary>The fault a watched condition raises when it is false.</summary>
public static class Watched
{
    static Exception Fault(string kind, string text, string where, long packed, string result) =>
        new ElmFault(
            "F010",
            where,
            packed,
            "a condition or invariant that holds",
            result == null ? $"{kind}: {text}" : $"{kind}: {text}\nresult: {result}",
            "Correct the logic or the condition."
        );

    [Elm("Elm.Kernel.Watched.fail")]
    public static A Fail<A>(string kind, string text, string where, long packed) =>
        throw Fault(kind, text, where, packed, null);

    /// <summary>For a call from another language, which the prover has not seen.</summary>
    [Elm("Elm.Kernel.Watched.refuse")]
    public static A Refuse<A>(string kind, string text, string where, long packed) =>
        throw new ElmFault(
            "F010",
            where,
            packed,
            "a condition or invariant that holds",
            $"{kind}: {text}",
            "Give it a value that keeps this rule."
        );

    [Elm("Elm.Kernel.Watched.failWith")]
    public static A FailWith<A>(string kind, string text, string where, long packed, A result) =>
        throw Fault(kind, text, where, packed, Display.Of(result));
}
