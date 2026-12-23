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
    | Writing
    | WritingSafe

    override this.ToString() =
        match this with
        | Reading -> "Reading the inputs"
        | Logic -> "The logic"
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
    static member Services(services: Services) = services.With<IRecordings>(FolderOfRecordings "recordings")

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
            let work = Task<_, _>(Flow.delay save |> Flow.runOn RunOn.DedicatedThread)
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

    static member private Fail
        (
            problem: Trouble,
            atEnd: Flow<World, string, Microsoft.FSharp.Core.Result<Unit, Trouble>>,
            recording: Recording<'I, 'S, 'O>
        ) : Flow<World, string, Unit> =
        flow {
            let! outputs = atEnd
            let state =
                match outputs with
                | Ok _ -> "The outputs are safe."
                | Error second -> $"THE OUTPUTS MAY NOT BE SAFE: {second.ToString()}."
            // Only now, so that nothing about a recording can keep the outputs from becoming safe.
            let! recorded = Loop.Save(recording, problem.ToString())
            return! Flow.fail $"{problem.ToString()}. {state}{recorded}"
        }

    static member private Now: Step<float> = Flow.envWith (fun (world: World) -> world.Get<DotElm.Core.IClock>().Passed)

    static member private Asking(questions: OpenQuestions, work: Task<string, 'A>) : Task<string, 'A> =
        Task<_, _>(work.Flow |> Flow.localEnv (fun (world: World) -> world.With questions))

    /// One run of a loop, with a recording of its own, also when one loop runs twice at once.
    static member private Scan
        (
            every: float,
            limit: float,
            recording: Recording<'I, 'S, 'O>,
            read: Task<string, 'I>,
            scan: Fn<'I, Fn<'S, ElmTuple<'S, 'O>>>,
            write: 'O -> Task<string, Unit>
        ) =
        /// Reads and works out the outputs, in what is left of the time since the scan began.
        let calculate (recording: Recording<'I, 'S, 'O>) state (left: unit -> Step<float>) = flow {
            let! time = left ()
            let! inputs = Loop.Doing(Part.Reading, time, 0., read)
            let! time = Loop.Now
            recording.Read(time, inputs, state)
            let! time = left ()
            let logic = Flows.Calculate(fun () -> Apply.Call2(scan, inputs, state))
            let! result = Loop.Doing(Part.Logic, time, 0., logic)
            recording.Decided result.Item1
            return result
        }
        let rec cycle state due = flow {
            let left () = Loop.Now |> Flow.map (fun time -> due + limit - time)
            let! next = calculate recording state left
            let! time = left ()
            // Until a write answers it may still reach the equipment, and undo safe outputs written meanwhile.
            // So neither a stop nor the limit ends it at once.
            let! _ = Loop.Doing(Part.Writing, time + limit, limit, write next.Item1) |> Flows.Unstoppable
            let! time = left ()
            do! if time < 0. then Flow.fail (Trouble.TooLate Part.Writing) else Flow.succeed ()
            let! time = Loop.Now
            let following = Math.Max(due + every, time)
            do! Flow.sleep (TimeSpan.FromMilliseconds(following - time))
            return! cycle next.Item0 following
        }
        fun start -> flow {
            // Nothing is written and nothing is kept, so this only readies everything.
            let! _ = calculate (Recording 0.) start (fun () -> Flow.succeed Loop.Beginning)
            return! Loop.Now |> Flow.bind (cycle start)
        }

    /// The record's fields, in the order of their names.
    [<Elm("Control.Loop.run"); Needs(typeof<DotElm.Core.IClock>); Needs(typeof<IRecordings>)>]
    static member Run
        (
            every: int64,
            keep: int64,
            limit: int64,
            read: Task<string, 'I>,
            safe: 'O,
            scan: Fn<'I, Fn<'S, ElmTuple<'S, 'O>>>,
            start: 'S,
            write: Fn<'O, Task<string, Unit>>
        ) : Task<string, Unit> =
        let run () =
            let recording = Recording(float keep)
            let questions = OpenQuestions()
            /// Work of the loop itself, which may ask questions.
            let read = Loop.Asking(questions, read)
            let write outputs = Loop.Asking(questions, Task<_, _>(Flow.delay (fun () -> (write.Call outputs).Flow)))
            let writeSafe =
                Loop.Doing(Part.WritingSafe, Math.Max(float limit, 1000.), 0., write safe) |> Flows.Unstoppable
            let atEnd () =
                Flow.sync questions.Stop
                |> Flow.bind (fun () -> writeSafe)
                |> Flow.map Ok
                |> Flow.recover (Error >> Flow.succeed)
            writeSafe
            |> Flow.bind (fun _ -> Loop.Scan (float every, float limit, recording, read, scan, write) start)
            |> Flow.onInterrupt (atEnd () |> Flow.map ignore)
            |> Flow.recover (fun problem -> Loop.Fail(problem, atEnd (), recording))
        Task<_, _>(Flow.delay run)
