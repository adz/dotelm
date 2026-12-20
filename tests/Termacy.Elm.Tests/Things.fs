/// A library with foreign modules, as its author would write it in F#. It uses only what any library can.
namespace Termacy.Elm.Tests.Things

open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open Termacy.Elm
open Termacy.Elm.Core

[<assembly: ElmPackage("demo/things@1.0.0")>]
do ()

/// Where notes go. A test keeps them, and says what time it is.
type INotes =
    abstract Write: string -> unit

type Notes() =
    member val Lines = List<string>()

    interface INotes with
        member this.Write text = this.Lines.Add text

[<ElmType("Things.Meter"); Sealed>]
type Meter(start: int64) =
    inherit ElmValue()
    member _.Start = start
    override _.Same(other, _) = start = (other :?> Meter).Start
    override _.Show shown = shown.Text $"<meter at {start}>"

/// A program that is not `init`, `update` and `subscriptions`: a state that steps at fixed times, and never gets a message.
[<ElmType("Cycle.Cycle"); Sealed>]
type Cycle<'S>(initial: 'S, period: float, step: Fn<float, Fn<'S, 'S>>, show: Fn<'S, string>) =
    inherit ElmValue()
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

    interface IElmProgram with
        member _.Run(services, stop) : Task<int> =
            task {
                let clock = services.Get<IClock>()
                let notes = services.Get<INotes>()
                let start = clock.Now
                let mutable state = initial

                for turn in 1..3 do
                    do! clock.Until(start + float turn * period, stop)
                    state <- Apply.Call2(step, clock.Now - start, state)
                    notes.Write(show.Call state)

                return 0
            }

[<AbstractClass; Sealed>]
type Things =
    [<Elm("Things.meter")>]
    static member Meter(start: int64) = Meter start

    [<Elm("Things.read")>]
    static member Read<'X>(meter: Meter) : Task<'X, int64> = Work.Now(fun _ -> meter.Start + 1L)

    [<Elm("Things.note"); Needs(typeof<INotes>)>]
    static member Note<'X>(text: string) : Task<'X, Unit> =
        Work.Now(fun services ->
            services.Get<INotes>().Write text
            Unit())

    /// The fields of a record argument arrive one by one, in the order of their names.
    [<Elm("Things.area")>]
    static member Area(height: int64, width: int64) = width * 1000L + height

    [<Elm("Things.apply")>]
    static member Apply<'A, 'B>(f: Fn<'A, 'B>, a: 'A) = f.Call a

    /// Really waits, off the program's own thread.
    [<Elm("Things.slowly")>]
    static member Slowly<'X, 'A>(answer: 'A) : Task<'X, 'A> =
        Work.Start(fun _ stop ->
            task {
                do! Task.Delay(5, stop)
                return Result<'X, 'A>.Ok answer :> Result<'X, 'A>
            })

    [<Elm("Things.refuse")>]
    static member Refuse<'X, 'A>(error: 'X) : Task<'X, 'A> =
        Work.Start(fun _ _ -> Task.FromResult(Result<'X, 'A>.Err error :> Result<'X, 'A>))

    [<Elm("Cycle.controller"); Needs(typeof<IClock>); Needs(typeof<INotes>)>]
    static member Controller<'S>(initial: 'S, period: float, show: Fn<'S, string>, step: Fn<float, Fn<'S, 'S>>) =
        Cycle<'S>(initial, period, step, show)

    [<Elm("Wrong.limited")>]
    static member Limited<'T when 'T: struct>(item: 'T) = item

    [<Elm("Wrong.placed")>]
    static member Placed(item: int64, place: int, range: int) = item

    [<Elm("Wrong.number")>]
    static member Number(text: string) = int64 text.Length
