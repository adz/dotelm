using System;
using System.Runtime.CompilerServices;

namespace Termacy.Elm.DebugHost;

public static class Caller
{
    [MethodImpl(MethodImplOptions.NoInlining)]
    public static long Invoke(Func<long, long> elm, long input) => elm(input);
}
