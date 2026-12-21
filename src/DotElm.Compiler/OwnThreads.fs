/// Work that waits for other programs, on threads of its own. Waiting on the threads .NET shares would keep them from
/// everything else that needs one, such as reading what those programs answer.
module internal DotElm.Compiler.OwnThreads

open System
open System.Runtime.ExceptionServices
open System.Threading

/// The results are in the order of the items. After a failure nothing new starts, and what the first one threw is
/// thrown again once the rest have stopped.
let map (atOnce: int) (work: 'item -> 'result) (items: 'item array) : 'result array =
    let results = Array.zeroCreate items.Length
    let mutable next = -1
    let mutable failure: ExceptionDispatchInfo = null
    let run () =
        let mutable index = Interlocked.Increment &next
        while index < items.Length && isNull (Volatile.Read &failure) do
            try
                results[index] <- work items[index]
            with error ->
                Interlocked.CompareExchange(&failure, ExceptionDispatchInfo.Capture error, null) |> ignore
            index <- Interlocked.Increment &next
    // The thread that asks takes part, so a single item needs no other.
    let others = Array.init (min (max 1 atOnce) items.Length - 1 |> max 0) (fun _ -> Thread(run, IsBackground = true))
    for thread in others do
        thread.Start()
    run ()
    for thread in others do
        thread.Join()
    if not (isNull failure) then failure.Throw()
    results
