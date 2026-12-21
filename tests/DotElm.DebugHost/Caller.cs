using System;
using System.Runtime.CompilerServices;

namespace DotElm.DebugHost;

public static class Caller
{
    [MethodImpl(MethodImplOptions.NoInlining)]
    public static long Invoke(Func<long, long> elm, long input) => elm(input);
}
