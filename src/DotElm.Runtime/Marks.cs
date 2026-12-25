using System.Runtime.CompilerServices;

namespace DotElm;

/// <summary>What a finished program calls to mark values that have a second holder.</summary>
public static class Marks
{
    /// <summary>The same value, marked.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static A Shared<A>(A value)
    {
        if (value is ElmPart { Shared: false } own)
            own.Shared = true;
        return value;
    }

    /// <summary>For a value that surely is one of these.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static void Set(ElmPart value)
    {
        if (!value.Shared)
            value.Shared = true;
    }

    /// <summary>The same value, marked when the condition says so.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static A SharedIf<A>(A value, bool isShared) => isShared ? Shared(value) : value;
}
