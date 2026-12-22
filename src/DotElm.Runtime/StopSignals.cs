using System;
using System.Linq;
using System.Runtime.InteropServices;
using System.Threading;

namespace DotElm;

/// <summary>
/// Hears when this process is asked to end: by Ctrl+C, by <c>kill</c> or a service manager, or because its terminal was
/// closed. Without this, .NET ends at once, and a program cannot close what it has open or make its outputs safe.
/// </summary>
public sealed class StopSignals : IDisposable
{
    static readonly (PosixSignal Signal, int Code)[] known =
    [
        (PosixSignal.SIGHUP, 129),
        (PosixSignal.SIGINT, 130),
        (PosixSignal.SIGQUIT, 131),
        (PosixSignal.SIGTERM, 143),
    ];

    readonly CancellationTokenSource stop = new();
    readonly PosixSignalRegistration[] registrations;
    int code;

    public StopSignals() =>
        registrations = known
            .Select(one => PosixSignalRegistration.Create(one.Signal, heard =>
                {
                    heard.Cancel = true;
                    Interlocked.CompareExchange(ref code, one.Code, 0);
                    stop.Cancel();
                }))
            .ToArray();

    /// <summary>Give this to <see cref="Host.Run"/>, and wait for it to end.</summary>
    public CancellationToken Token => stop.Token;

    /// <summary>The exit code that tells which signal it was, or 0 when there was none.</summary>
    public int Code => Volatile.Read(ref code);

    public void Dispose()
    {
        foreach (var registration in registrations)
            registration.Dispose();
        stop.Dispose();
    }
}
