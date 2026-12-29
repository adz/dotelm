/// Work that waits for other programs, on threads of its own. Waiting on the threads .NET shares would keep them from
/// everything else that needs one, such as reading what those programs answer.
module internal DotElm.Cli.OwnThreads

open System.Runtime.ExceptionServices
open Axial
open DotElm.Programs

/// How many to run at once, from the number of processors of this computer, and at most as many as the user allows.
let perProcessor (surroundings: Surroundings) (size: int -> int) =
    let usual = Parallelism.ofProcessors size |> Parallelism.count
    surroundings.Threads |> Option.fold min usual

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
    match all |> Flow.run () with
    | Exit.Success results -> Array.ofList results
    | Exit.Failure cause ->
        let first = Cause.failures cause @ Cause.defects cause |> List.tryHead
        first |> Option.iter (fun error -> ExceptionDispatchInfo.Capture(error).Throw())
        failwith (string cause)

/// Does both at the same time, each on a thread of its own.
let both (first: unit -> 'first) (second: unit -> 'second) : 'first * 'second =
    let work = [| (fun () -> Choice1Of2(first ())); (fun () -> Choice2Of2(second ())) |]
    match map 2 (fun part -> part ()) work with
    | [| Choice1Of2 one; Choice2Of2 other |] -> one, other
    | _ -> failwith "Work that was started side by side has lost its order."
