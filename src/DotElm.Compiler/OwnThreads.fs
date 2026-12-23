/// Work that waits for other programs, on threads of its own. Waiting on the threads .NET shares would keep them from
/// everything else that needs one, such as reading what those programs answer.
module internal DotElm.Compiler.OwnThreads

open System.Runtime.ExceptionServices
open System.Threading
open Axial

/// How many to run at once, from the number of processors of this computer.
let perProcessor (size: int -> int) = Parallelism.ofProcessors size |> Parallelism.count

/// The results are in the order of the items. After a failure nothing new starts, and what the first one threw is
/// thrown again once the rest have stopped.
let map (atOnce: int) (work: 'item -> 'result) (items: 'item array) : 'result array =
    let one item : Flow<unit, exn, 'result> =
        Flow.delay (fun () ->
            try
                Flow.succeed (work item)
            with error ->
                Flow.fail error)
    let all = items |> Flow.traversePar (Parallelism.blocking (max 1 atOnce)) one
    match all.RunSynchronously((), CancellationToken.None) with
    | Exit.Success results -> Array.ofList results
    | Exit.Failure cause ->
        let first = Cause.failures cause @ Cause.defects cause |> List.tryHead
        first |> Option.iter (fun error -> ExceptionDispatchInfo.Capture(error).Throw())
        failwith (string cause)
