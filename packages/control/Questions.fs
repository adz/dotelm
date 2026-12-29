namespace DotElm.Control

open System.Collections.Concurrent
open System.Runtime.CompilerServices
open System.Threading
open Axial
open DotElm
open DotElm.Core

/// One question that was asked, and what came of it.
[<AllowNullLiteral>]
type internal Asked<'A>(holder: Process voption) =
    let mutable answer: DotElm.Core.Result<string, 'A> = null
    // 0 while it waits for the device, 1 once it has it, 2 when it was given up before that.
    let mutable state = 0
    member val Process: Process voption = ValueNone with get, set
    /// The question that may still have the device. This one waits for it.
    member val Holder = holder with get, set
    /// Whether the device is this question's now. One that was given up never gets it.
    member _.Begin() = Interlocked.CompareExchange(&state, 1, 0) = 0
    /// Whether it was given up while it waited, so that it never has the device.
    member _.GiveUp() = Interlocked.CompareExchange(&state, 2, 0) = 0
    member _.Answered
        with set value = Volatile.Write(&answer, value)
    /// An answer is given once.
    member _.Take() = Interlocked.Exchange(&answer, null)

/// The questions that one run of a loop has open. When the loop ends they are stopped first, so that none of them holds
/// a connection that the safe outputs need.
[<Sealed>]
type internal OpenQuestions() =
    let asked = ConcurrentDictionary<Process, int64>(HashIdentity.Reference)
    let mutable count = 0L
    let mutable ended = false
    member _.Add(question: Process) =
        asked[question] <- Interlocked.Increment &count
        if Volatile.Read &ended then Flows.Stop question
    member _.Remove(question: Process) = asked.TryRemove question |> ignore
    member _.Stop() =
        Volatile.Write(&ended, true)
        // In the order they were asked, so that a run with the same seed ends in the same way.
        for question in asked.ToArray() |> Array.sortBy _.Value do
            Flows.Stop question.Key

/// A place for one question at a time and its answer. Each run of a loop starts with an empty one.
[<Sealed; ElmType("Control.Question.Question")>]
type Question<'A>() =
    inherit ElmValue()
    let asked = ConditionalWeakTable<OpenQuestions, Asked<'A>>()
    member internal _.Last loop =
        match asked.TryGetValue loop with
        | true, last -> last
        | _ -> null
    member internal _.Ask(loop, question) = asked.AddOrUpdate(loop, question)
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

[<AbstractClass; Sealed>]
type Questions =
    static member private InLoop(work: OpenQuestions -> Flow<World, string, 'A>) : Task<string, 'A> =
        Task<_, _>(
            Flow.env
            |> Flow.bind (fun (world: World) ->
                if world.Has<OpenQuestions>() then
                    work (world.Get<OpenQuestions>())
                else
                    Flow.fail "Control.ask and Control.answer work in a loop's read and write only")
        )

    [<Elm("Control.Question.question")>]
    static member Question<'A, 'X>() : Task<'X, Question<'A>> = Flows.Now(fun _ -> Question())

    /// Starts the work beside the loop. What was asked here before is stopped, and has closed everything before this
    /// begins.
    [<Elm("Control.Question.ask")>]
    static member Ask(question: Question<'A>, work: Task<string, 'A>) : Task<string, Unit> =
        Questions.InLoop(fun loop -> flow {
            // Whoever may have the device: the question before, or the one that it still waited for.
            let holder =
                match question.Last loop with
                | null -> ValueNone
                | before when before.GiveUp() ->
                    before.Process
                    |> ValueOption.iter (fun waiting ->
                        Flows.Stop waiting
                        loop.Remove waiting)
                    before.Holder
                | before -> before.Process
            let mine = Asked holder
            question.Ask(loop, mine)
            let body = flow {
                match mine.Holder with
                | ValueNone -> ()
                | ValueSome old ->
                    let! _ = (Flows.Kill old: Task<Never, Unit>).Flow
                    // Kept no longer, so that a device that never answers costs no memory.
                    loop.Remove old
                    mine.Holder <- ValueNone
                if mine.Begin() then
                    let! exit = work.Flow |> Flow.exit
                    match exit with
                    | Exit.Success value -> mine.Answered <- DotElm.Core.Result<_, _>.Ok value
                    | Exit.Failure cause when Cause.isInterrupted cause -> ()
                    | Exit.Failure cause ->
                        let reasons = Cause.failures cause @ (Cause.defects cause |> List.map _.Message)
                        mine.Answered <- DotElm.Core.Result<_, _>.Err(String.concat "; " reasons)
            }
            let! started = (Flows.Spawn(Task<_, _> body): Task<string, Process>).Flow
            mine.Process <- ValueSome started
            loop.Add started
            return Unit()
        })

    [<Elm("Control.Question.answer")>]
    static member Answer(question: Question<'A>) : Task<string, Maybe<DotElm.Core.Result<string, 'A>>> =
        Questions.InLoop(fun loop ->
            Flow.sync (fun () ->
                match question.Last loop with
                | null -> Maybe<_>.Nothing.Value :> Maybe<_>
                | last ->
                    match last.Take() with
                    | null -> Maybe<_>.Nothing.Value
                    | answer ->
                        ValueOption.iter loop.Remove last.Process
                        Maybe<_>.Just answer))

    [<Elm("Control.Question.now"); Needs(typeof<DotElm.Core.IClock>)>]
    static member Now<'X>() : Task<'X, int64> = Flows.Now(fun world -> int64 (world.Get<DotElm.Core.IClock>().Passed))
