namespace DotElm.Core

open System
open System.Diagnostics
open System.Threading
open System.Threading.Tasks

/// Where programs get the time from.
[<AllowNullLiteral>]
type IClock =
    /// Milliseconds since the start of 1970, in UTC.
    abstract Now: float
    /// Milliseconds since some moment. Unlike `Now` it goes on evenly when somebody sets the computer's clock, so
    /// everything that waits or measures how long something takes uses this.
    abstract Passed: float
    /// Finishes when `Passed` has reached a time.
    abstract Until: time: float * stop: CancellationToken -> Task
    abstract Zone: TimeZoneInfo

/// A clock for which waiting takes no real time: it is moved. Then everything runs on one thread, and work that does
/// take real time goes first, so that runs repeat.
[<AllowNullLiteral>]
type ISkippingClock =
    inherit IClock
    abstract MoveTo: time: float -> unit

/// Limits on work that a skipping clock cannot measure.
module internal RealTime =
    let after (milliseconds: float) (stop: CancellationToken) : Task =
        Task.Delay(TimeSpan.FromMilliseconds milliseconds, stop)

type SystemClock() =
    interface IClock with
        member _.Zone = TimeZoneInfo.Local
        member _.Now = (DateTime.UtcNow - DateTime.UnixEpoch).TotalMilliseconds
        member _.Passed = Stopwatch.GetElapsedTime(0L).TotalMilliseconds
        member this.Until(time, stop) = task {
            let left () = time - (this :> IClock).Passed
            // One delay has an upper limit of some weeks.
            while left () > 0. do
                do! Task.Delay(TimeSpan.FromMilliseconds(Math.Ceiling(Math.Min(left (), 86_400_000.))), stop)
        }

/// A clock that only moves when a program waits, and then at once.
type SimulatedClock(start: float) =
    let mutable now = start
    new() = SimulatedClock 0.
    member _.Now = now
    member _.MoveTo time = now <- Math.Max(now, time)
    interface ISkippingClock with
        member _.Zone = TimeZoneInfo.Utc
        member _.Now = now
        member _.Passed = now
        member this.MoveTo time = this.MoveTo time
        member this.Until(time, stop) =
            stop.ThrowIfCancellationRequested()
            this.MoveTo time
            Task.CompletedTask
