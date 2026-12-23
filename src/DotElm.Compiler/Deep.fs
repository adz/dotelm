/// Runs work that follows a program's nesting. Source can be nested far deeper than an ordinary stack allows, and
/// only a thread of its own can be given a larger one.
module DotElm.Compiler.Core.Deep

open System.Runtime.ExceptionServices
open System.Threading
open Axial

let private stackBytes = 1 <<< 29

let run (work: unit -> 'a) : 'a =
    let made: Flow<unit, Never, Deferred<exn, 'a>> = Deferred.make ()
    let result = made |> Flow.run () |> Exit.toResult |> Result.defaultWith Never.absurd
    let attempt () =
        try
            Deferred.succeedNow (work ()) result |> ignore
        with error ->
            Deferred.failNow error result |> ignore
    Thread(attempt, stackBytes).Start()
    match Deferred.await result |> Flow.run () with
    | Exit.Success value -> value
    | Exit.Failure(Cause.Fail error) ->
        ExceptionDispatchInfo.Throw error
        Unchecked.defaultof<'a>
    | Exit.Failure cause -> failwith (Cause.prettyPrint string cause)
