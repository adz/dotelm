/// What `--timings` tells: how long each step of a command took.
module DotElm.Cli.Timings

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open DotElm.Compiler

/// The steps with the parts of each below it, in the order that they started. Equal steps in one place are one line.
let lines (steps: Activity seq) : string list =
    let all = steps |> Seq.sortBy _.StartTimeUtc |> List.ofSeq
    let byId = Dictionary(all |> Seq.map (fun step -> KeyValuePair(step.SpanId, step)))
    /// Axial's trace leaves a step as the current one after its end, so what comes next seems to be a part of it.
    let rec around (step: Activity) id =
        match byId.TryGetValue id with
        | true, outer when outer.StartTimeUtc + outer.Duration <= step.StartTimeUtc -> around step outer.ParentSpanId
        | true, outer -> Some outer.SpanId
        | _ -> None
    let parents = Dictionary(all |> Seq.map (fun step -> KeyValuePair(step.SpanId, around step step.ParentSpanId)))
    let rec below depth parts =
        parts
        |> List.groupBy (fun (step: Activity) -> step.DisplayName)
        |> List.collect (fun (name, same) ->
            let time = same |> List.sumBy _.Duration.TotalMilliseconds
            let name = String(' ', 2 * depth) + name + (if same.Length > 1 then $" ({same.Length} times)" else "")
            let inside =
                all |> List.filter (fun step -> same |> List.exists (fun it -> Some it.SpanId = parents[step.SpanId]))
            $"{name, -44}{time, 9:F0} ms" :: below (depth + 1) inside)
    all |> List.filter (fun step -> parents[step.SpanId].IsNone) |> below 0

/// Does the work, and then tells about its steps among the errors, where no other program takes it for the answer.
let told (command: string) (work: unit -> int) : int =
    let steps = ConcurrentQueue<Activity>()
    use listener = new ActivityListener()
    // By its name, because a source asks this while it is being made.
    listener.ShouldListenTo <- fun source -> source.Name = Timing.name
    listener.Sample <- SampleActivity<ActivityContext>(fun _ -> ActivitySamplingResult.AllData)
    listener.ActivityStopped <- fun step -> steps.Enqueue step
    ActivitySource.AddActivityListener listener
    let code = Timing.step command work
    lines steps |> List.iter Say.asideLine
    code
