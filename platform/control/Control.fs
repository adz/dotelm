namespace DotElm.Control

open System
open System.Threading
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/control@1.0.0")>]
do ()

/// One part of a scan had to give up, or went wrong.
type private Step<'A> = Flow<World, string, 'A>

[<AbstractClass; Sealed>]
type Loop =
    /// The first scan waits for code to be compiled and connections to be made, so it gets this long.
    static member private Beginning = 10_000.

    static member private Doing(what: string, milliseconds: float, patience: float, work: Task<string, 'A>) : Step<'A> =
        Flows.Within(milliseconds, patience, work)
        |> Flow.exit
        |> Flow.bind (function
            | Exit.Success(ValueSome value) -> Flow.succeed value
            | Exit.Success ValueNone -> Flow.fail $"{what} took longer than the limit"
            // Who asked for the stop gets it back, so that it stays a stop.
            | Exit.Failure cause when Cause.isInterrupted cause -> Flow.ofExit (Exit.Failure Cause.Interrupt)
            | Exit.Failure cause ->
                match Cause.failures cause, Cause.defects cause with
                | problem :: _, _ -> Flow.fail $"{what} failed: {problem}"
                | [], defects -> Flow.fail $"{what} failed: {(List.head defects).Message}")

    /// The record's fields, in the order of their names.
    [<Elm("Control.Loop.run"); Needs(typeof<DotElm.Core.IClock>)>]
    static member Run
        (
            every: int64,
            limit: int64,
            read: Task<string, 'I>,
            safe: 'O,
            scan: Fn<'I, Fn<'S, ElmTuple<'S, 'O>>>,
            start: 'S,
            write: Fn<'O, Task<string, Unit>>
        ) : Task<string, Unit> =
        let now = Flow.envWith (fun (world: World) -> world.Get<DotElm.Core.IClock>().Now)
        /// Reads and works out the outputs, in what is left of the time since the scan began.
        let calculate state (left: unit -> Step<float>) = flow {
            let! time = left ()
            let! inputs = Loop.Doing("Reading the inputs", time, 0., read)
            let! time = left ()
            let logic = Flows.Calculate(fun () -> Apply.Call2(scan, inputs, state))
            return! Loop.Doing("The logic", time, 0., logic)
        }
        let rec cycle state due = flow {
            let left () = now |> Flow.map (fun time -> due + float limit - time)
            let! next = calculate state left
            let! time = left ()
            let what = "Writing the outputs"
            // Until a write answers it may still reach the equipment, and undo safe outputs written meanwhile.
            // So neither a stop nor the limit ends it at once.
            let! _ = Loop.Doing(what, time + float limit, float limit, write.Call next.Item1) |> Flows.Unstoppable
            let! time = left ()
            do! if time < 0. then Flow.fail $"{what} took longer than the limit" else Flow.succeed ()
            let! time = now
            let following = Math.Max(due + float every, time)
            do! Flow.sleep (TimeSpan.FromMilliseconds(following - time))
            return! cycle next.Item0 following
        }
        let writeSafe () =
            let work = Task<_, _>(Flow.delay (fun () -> (write.Call safe).Flow))
            Loop.Doing("Writing the safe outputs", Math.Max(float limit, 1000.), 0., work) |> Flows.Unstoppable
        let work = flow {
            let! _ = writeSafe ()
            // Nothing is written, so this only readies everything.
            let! _ = calculate start (fun () -> Flow.succeed Loop.Beginning)
            let! time = now
            return! cycle start time
        }
        let atEnd () = writeSafe () |> Flow.map Ok |> Flow.recover (Error >> Flow.succeed)
        Task<_, _>(
            work
            |> Flow.onInterrupt (atEnd () |> Flow.map ignore)
            |> Flow.recover (fun problem ->
                atEnd ()
                |> Flow.bind (function
                    | Ok _ -> Flow.fail $"{problem}. The outputs are safe."
                    | Error second -> Flow.fail $"{problem}. THE OUTPUTS MAY NOT BE SAFE: {second}."))
        )
