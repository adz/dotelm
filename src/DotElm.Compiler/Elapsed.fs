/// The time that has passed, for limits on how long something may take and for how long it took.
module DotElm.Compiler.Elapsed

open System.Threading
open Axial

/// Milliseconds since some moment. It never goes back, also when somebody sets the computer's clock.
type Elapsed = unit -> int64

/// This computer's.
let live: Elapsed =
    fun () ->
        let time: Flow<unit, Never, System.TimeSpan> = Clock.elapsed
        match time.RunSynchronously((), CancellationToken.None) with
        | Exit.Success passed -> int64 passed.TotalMilliseconds
        | Exit.Failure cause -> failwith (string cause)
