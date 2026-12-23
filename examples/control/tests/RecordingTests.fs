/// The last scans of a control program, for finding out afterwards what happened.
module Example.Control.Tests.RecordingTests

open System
open DotElm.Control
open Xunit

/// Scans that count: each reads its number and decides ten times that, once in 100 ms.
let private scans (recording: Recording<int64, int64, int64>) from count =
    for number in from .. from + count - 1L do
        recording.Read(float number * 100., number, -number)
        recording.Decided(number * 10L)

let private kept (recording: Recording<int64, int64, int64>) =
    match recording.Kept with
    | ValueSome(start, scans) -> start, scans |> List.map _.Inputs
    | ValueNone -> failwith "nothing was kept"

[<Fact>]
let ``it keeps the last scans, in order, with the state before the first of them`` () =
    let recording = Recording 60_000.
    scans recording 1L 10L
    Assert.Equal((-1L, [ 1L .. 10L ]), kept recording)
    scans recording 11L 9_990L
    let start, inputs = kept recording
    Assert.Equal(-inputs.Head, start)
    Assert.Equal<int64 list>([ inputs.Head .. 10_000L ], inputs)
    // A minute is 600 scans. They go 64 at a time.
    Assert.InRange(inputs.Length, 600, 600 + 2 * 64)

[<Fact>]
let ``a scan whose logic failed is kept without outputs`` () =
    let recording = Recording 60_000.
    scans recording 1L 3L
    recording.Read(400., 4L, -4L)
    match recording.Kept with
    | ValueSome(_, scans) ->
        let decided = scans |> List.map _.Outputs
        Assert.Equal<int64 voption list>([ ValueSome 10L; ValueSome 20L; ValueSome 30L; ValueNone ], decided)
    | ValueNone -> failwith "nothing was kept"

[<Theory>]
[<InlineData(0.)>]
[<InlineData(-5.)>]
let ``with no time to keep it keeps nothing`` milliseconds =
    let recording = Recording milliseconds
    scans recording 1L 1000L
    Assert.True recording.Kept.IsNone

[<Fact>]
let ``a program that has run for a while makes nothing new to keep its scans`` () =
    let recording = Recording 60_000.
    scans recording 1L 100_000L
    let before = GC.GetAllocatedBytesForCurrentThread()
    scans recording 100_001L 100_000L
    Assert.InRange(GC.GetAllocatedBytesForCurrentThread() - before, 0L, 10_000L)

type private Settings = { Low: int64; High: int64 }
type private Inputs = { Level: int64; Settings: Settings }

[<Fact>]
let ``unchanged settings are kept as one reference`` () =
    let settings = { Low = 55L; High = 60L }
    let recording = Recording<Inputs, int64, int64> 60_000.
    for number in 1L .. 1000L do
        recording.Read(float number * 100., { Level = number; Settings = settings }, 0L)
        recording.Decided 0L
    match recording.Kept with
    | ValueSome(_, kept) ->
        Assert.NotEmpty kept
        Assert.True(kept |> List.forall (fun scan -> obj.ReferenceEquals(scan.Inputs.Settings, settings)))
    | ValueNone -> failwith "nothing was kept"
