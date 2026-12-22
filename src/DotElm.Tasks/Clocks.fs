namespace DotElm.Core

open System
open System.Threading
open System.Threading.Tasks

/// Where programs get the time from.
[<AllowNullLiteral>]
type IClock =
    /// Milliseconds since the start of 1970, in UTC.
    abstract Now: float
    /// Finishes when `Now` has reached a time.
    abstract Until: time: float * stop: CancellationToken -> Task
    /// Whether waiting takes no real time. Then everything runs on one thread, and work that does take real time goes
    /// first, so that runs repeat.
    abstract Skips: bool
    abstract Zone: TimeZoneInfo

type SystemClock() =
    interface IClock with
        member _.Zone = TimeZoneInfo.Local
        member _.Now = (DateTime.UtcNow - DateTime.UnixEpoch).TotalMilliseconds
        member _.Skips = false
        member this.Until(time, stop) = task {
            let left () = time - (this :> IClock).Now
            // One delay has an upper limit of some weeks.
            while left () > 0. do
                do! Task.Delay(TimeSpan.FromMilliseconds(Math.Ceiling(Math.Min(left (), 86_400_000.))), stop)
        }

/// A clock that only moves when a program waits, and then at once.
type SimulatedClock(start: float) =
    let mutable now = start
    new() = SimulatedClock 0.
    member _.Now = now
    interface IClock with
        member _.Zone = TimeZoneInfo.Utc
        member _.Now = now
        member _.Skips = true
        member _.Until(time, stop) =
            stop.ThrowIfCancellationRequested()
            now <- Math.Max(now, time)
            Task.CompletedTask
