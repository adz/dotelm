namespace DotElm.Control

open System
open System.Threading
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/control@1.0.0")>]
do ()

[<RequireQualifiedAccess>]
type private Part =
    | Reading
    | Logic
    /// Neither alone.
    | ReadingAndLogic
    | Writing
    | WritingSafe

    override this.ToString() =
        match this with
        | Reading -> "Reading the inputs"
        | Logic -> "The logic"
        | ReadingAndLogic -> "Reading the inputs and the logic together"
        | Writing -> "Writing the outputs"
        | WritingSafe -> "Writing the safe outputs"

/// Why a scan cannot go on. Being stopped is not among these: that stays Axial's interruption.
[<RequireQualifiedAccess>]
type private Trouble =
    | TooLate of Part
    | Failed of Part * reason: string

    override this.ToString() =
        match this with
        | TooLate part -> $"{part.ToString()} took longer than the limit"
        | Failed(part, reason) -> $"{part.ToString()} failed: {reason}"

type private Step<'A> = Flow<World, Trouble, 'A>

/// What one run of a loop keeps when it tries again after a fault.
type private Kept<'S, 'O>(start: 'S) =
    member val State = start with get, set
    /// The outputs that the equipment may have now, unless they are the safe ones.
    member val Written: 'O voption = ValueNone with get, set
    /// Whether a fault was told and no scan has gone well since.
    member val InTrouble = false with get, set

[<AbstractClass; Sealed>]
type Loop =
    /// The first scan waits for code to be compiled and connections to be made, so it gets this long.
    static member private Beginning = 10_000.

    static member private Doing(part: Part, milliseconds: float, patience: float, work: Task<string, 'A>) : Step<'A> =
        Flows.Within(milliseconds, patience, work)
        |> Flow.exit
        |> Flow.bind (function
            | Exit.Success(ValueSome value) -> Flow.succeed value
            | Exit.Success ValueNone -> Flow.fail (Trouble.TooLate part)
            // Who asked for the stop gets it back, so that it stays a stop.
            | Exit.Failure cause when Cause.isInterrupted cause -> Flow.ofExit (Exit.Failure Cause.Interrupt)
            | Exit.Failure cause ->
                match Cause.failures cause, Cause.defects cause with
                | problem :: _, _ -> Flow.fail (Trouble.Failed(part, problem))
                | [], defects -> Flow.fail (Trouble.Failed(part, (List.head defects).Message)))

    [<AddsServices>]
    static member Services(services: Services) =
        services.With<IRecordings>(FolderOfRecordings "recordings").With<IFaults>(FaultsOnConsole())

    static member private Tell(message: string) : Step<unit> =
        Flow.envWith (fun (world: World) -> world.Get<IFaults>())
        |> Flow.bind (fun faults -> faults.Tell message |> Flow.provide ())
        // The equipment matters more than the message.
        |> Flow.recover (fun _ -> Flow.succeed ())

    /// Says where the last scans can be found, or why they cannot.
    static member private Save(recording: Recording<'I, 'S, 'O>, ended: string) : Flow<World, string, string> =
        match recording.Kept with
        | ValueNone -> Flow.succeed ""
        | ValueSome(start, scans) -> flow {
            let! world = Flow.env
            let clock = (world: World).Get<DotElm.Core.IClock>()
            let name = DateTimeOffset.UnixEpoch.AddMilliseconds(clock.Now).ToString("yyyy-MM-dd'T'HH-mm-ss-fff")
            let save () =
                let text = RecordingText.make ended (clock.Now - clock.Passed) start scans
                world.Get<IRecordings>().Save(name, text) |> Flow.provide ()
            let work = Task<_, _>(Flow.delay save |> Flow.runOn RunOn.DedicatedThread |> Flows.Simulated)
            let! saved = Flows.Within(10_000., 0., work) |> Flow.exit
            return
                match saved with
                | Exit.Success(ValueSome path) -> $" The last {scans.Length} scans are in {path}."
                | Exit.Success ValueNone -> " The last scans could not be saved in 10 seconds."
                | Exit.Failure cause ->
                    let reasons = Cause.failures cause @ (Cause.defects cause |> List.map _.Message)
                    let reasons = String.Join("; ", reasons)
                    $" The last scans could not be saved: {reasons}"
          }

    static member private Message
        (problem: Trouble, outputs: Microsoft.FSharp.Core.Result<unit, Trouble>, recording: Recording<'I, 'S, 'O>)
        : Flow<World, string, string> =
        flow {
            let state =
                match outputs with
                | Ok() -> "The outputs are safe."
                | Error second -> $"THE OUTPUTS MAY NOT BE SAFE: {second.ToString()}."
            // Only now, so that nothing about a recording can keep the outputs from becoming safe.
            let! recorded = Loop.Save(recording, problem.ToString())
            return $"{problem.ToString()}. {state}{recorded}"
        }

    static member private Now: Step<float> = Flow.envWith (fun (world: World) -> world.Get<DotElm.Core.IClock>().Passed)

    static member private Asking(questions: OpenQuestions, work: Task<string, 'A>) : Task<string, 'A> =
        Task<_, _>(work.Flow |> Flow.localEnv (fun (world: World) -> world.With questions))

    /// One run of a loop, with a recording of its own, also when one loop runs twice at once.
    static member private Scan
        (
            every: float,
            limit: float,
            kept: Kept<'S, 'O>,
            recording: Recording<'I, 'S, 'O>,
            read: Task<string, 'I>,
            scan: Fn<'I, Fn<'S, ElmTuple<'S, 'O>>>,
            write: 'O -> Task<string, Unit>
        ) =
        /// Reads and works out the outputs, in what is left of the time since the scan began.
        let calculate (recording: Recording<'I, 'S, 'O>) state (left: unit -> Step<float>) = flow {
            let! allowed = left ()
            let! inputs = Loop.Doing(Part.Reading, allowed, 0., read)
            let! time = Loop.Now
            recording.Read(time, inputs, state)
            let logic = Flows.Calculate(fun () -> Apply.Call2(scan, inputs, state))
            // Logic that is too slow ends the loop for good, so slow equipment must not take from its time.
            let! result = Loop.Doing(Part.Logic, Math.Max(limit, allowed), 0., logic)
            let! time = left ()
            // Nothing is left for writing then.
            do! if time <= 0. then Flow.fail (Trouble.TooLate Part.ReadingAndLogic) else Flow.succeed ()
            recording.Decided result.Item1
            return result
        }
        /// The first write waits for code and connections too, so its time does not count either.
        let rec cycle isFirst state due = flow {
            let left () = Loop.Now |> Flow.map (fun time -> due + limit - time)
            let! next = calculate recording state left
            let! time = left ()
            let time = if isFirst then Loop.Beginning else time
            kept.Written <- ValueSome next.Item1
            // Until a write answers it may still reach the equipment, and undo safe outputs written meanwhile.
            // So neither a stop nor the limit ends it at once.
            let! _ = Loop.Doing(Part.Writing, time + limit, limit, write next.Item1) |> Flows.Unstoppable
            let! time = left ()
            do! if time < 0. && not isFirst then Flow.fail (Trouble.TooLate Part.Writing) else Flow.succeed ()
            kept.State <- next.Item0
            if kept.InTrouble then
                kept.InTrouble <- false
                do! Loop.Tell "Reading and writing work again. The loop goes on."
            let! time = Loop.Now
            let following = Math.Max(due + every, time)
            do! Flow.sleep (TimeSpan.FromMilliseconds(following - time))
            return! cycle false next.Item0 following
        }
        flow {
            // Nothing is written and nothing is kept, so this only readies everything.
            let! _ = calculate (Recording 0.) kept.State (fun () -> Flow.succeed Loop.Beginning)
            return! Loop.Now |> Flow.bind (cycle true kept.State)
        }

    /// Work towards safe outputs, which a stop does not end.
    static member private Safely(milliseconds: float, work: Task<string, 'A>) : Step<'A> =
        Loop.Doing(Part.WritingSafe, milliseconds, 0., work) |> Flows.Unstoppable

    /// The steps down, all together within the time that the safe outputs get. One that fails does not keep the
    /// safe outputs from being written.
    static member private GoDown
        (kept: Kept<'S, 'O>, patience: float, down: Fn<'O, ElmList<'O>>, write: 'O -> Task<string, Unit>)
        : Step<unit> =
        flow {
            match kept.Written with
            | ValueNone -> ()
            | ValueSome last ->
                let! began = Loop.Now
                let left () = Loop.Now |> Flow.map (fun time -> began + patience - time)
                let! steps = Loop.Safely(patience, Flows.Calculate(fun () -> down.Call(last).ToArray()))
                for step in steps do
                    let! time = left ()
                    let! _ = Loop.Safely(time, write step)
                    ()
        }

    /// Runs the scans again after each fault of the equipment. `safeAtStop` makes the outputs safe when it is stopped
    /// while it waits, because the last try to do so may have failed.
    static member private Tries
        (
            retry: int64,
            kept: Kept<'S, 'O>,
            safeAtStop: Step<unit>,
            attempt: Step<struct (Trouble * Microsoft.FSharp.Core.Result<unit, Trouble> * Recording<'I, 'S, 'O>)>
        ) : Flow<World, string, Unit> =
        flow {
            let! struct (problem, outputs, recording) = attempt |> Flow.mapError string
            let goesOn =
                match problem with
                | Trouble.TooLate Part.Logic
                | Trouble.Failed(Part.Logic, _) -> false
                | _ -> retry > 0L
            // A fault that lasts is told and saved once.
            if not goesOn || not kept.InTrouble then
                let! message = Loop.Message(problem, outputs, recording)
                if not goesOn then return! Flow.fail message
                kept.InTrouble <- true
                do! Loop.Tell $"{message} Trying again every {retry} milliseconds." |> Flow.mapError string
            do!
                Flow.sleep (TimeSpan.FromMilliseconds(float retry))
                |> Flow.onInterrupt (safeAtStop |> Flow.recover (fun _ -> Flow.succeed ()))
            return! Loop.Tries(retry, kept, safeAtStop, attempt)
        }

    /// The record's fields, in the order of their names.
    [<Elm("Control.Loop.run"); Needs(typeof<DotElm.Core.IClock>); Needs(typeof<IRecordings>); Needs(typeof<IFaults>)>]
    static member Run
        (
            down: Fn<'O, ElmList<'O>>,
            every: int64,
            keep: int64,
            limit: int64,
            read: Task<string, 'I>,
            retry: int64,
            safe: 'O,
            scan: Fn<'I, Fn<'S, ElmTuple<'S, 'O>>>,
            start: 'S,
            write: Fn<'O, Task<string, Unit>>
        ) : Task<string, Unit> =
        let patience = Math.Max(float limit, 1000.)
        let writing questions outputs =
            Loop.Asking(questions, Task<_, _>(Flow.delay (fun () -> (write.Call outputs).Flow)))
        /// From one start of the scans to the fault that ends them. Each has questions and a recording of its own.
        let attempt (kept: Kept<'S, 'O>) = flow {
            let recording = Recording(float keep)
            let questions = OpenQuestions()
            /// Work of the loop itself, which may ask questions.
            let read = Loop.Asking(questions, read)
            let write = writing questions
            let writeSafe = flow {
                let! _ = Loop.Safely(patience, write safe)
                kept.Written <- ValueNone
            }
            let atEnd () = flow {
                do! Flow.sync questions.Stop
                do! Loop.GoDown(kept, patience, down, write) |> Flow.recover (fun _ -> Flow.succeed ())
                return! writeSafe |> Flow.map Ok |> Flow.recover (Error >> Flow.succeed)
            }
            return!
                writeSafe
                |> Flow.bind (fun () -> Loop.Scan(float every, float limit, kept, recording, read, scan, write))
                |> Flow.onInterrupt (atEnd () |> Flow.map ignore)
                |> Flow.recover (fun problem -> flow {
                    let! outputs = atEnd ()
                    return struct (problem, outputs, recording)
                })
        }
        // Made when it runs: a program can run one loop again, or twice at once.
        Task<_, _>(
            Flow.delay (fun () ->
                let kept = Kept start
                let safeAtStop = Flow.delay (fun () -> Loop.Safely(patience, writing (OpenQuestions()) safe))
                Loop.Tries(retry, kept, safeAtStop |> Flow.map ignore, attempt kept))
        )
