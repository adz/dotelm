/// The time that has passed, for limits on how long something may take and for how long it took.
module DotElm.Compiler.Elapsed

open System
open System.Runtime.InteropServices
open Axial

/// Milliseconds since some moment. It never goes back, also when somebody sets the computer's clock.
type Elapsed = unit -> int64

/// This computer's.
let live: Elapsed =
    fun () ->
        let time: Flow<unit, Never, System.TimeSpan> = Clock.elapsed
        match time |> Flow.run () with
        | Exit.Success passed -> int64 passed.TotalMilliseconds
        | Exit.Failure cause -> failwith (string cause)

[<Struct; StructLayout(LayoutKind.Sequential)>]
type private Time =
    val Seconds: int64
    val Nanoseconds: int64

[<DllImport "libc">]
extern int private clock_gettime(int clock, Time& time)

/// The number that Linux gives the clock of the thread that asks.
let private ownThread = 3

/// How long a processor has worked for the thread that asks. On another system than Linux, for the whole process.
let worked () : TimeSpan =
    let mutable time = Unchecked.defaultof<Time>
    if OperatingSystem.IsLinux() && clock_gettime (ownThread, &time) = 0 then
        TimeSpan.FromSeconds time.Seconds + TimeSpan.FromMicroseconds(float time.Nanoseconds / 1000.)
    else
        Environment.CpuUsage.TotalTime
