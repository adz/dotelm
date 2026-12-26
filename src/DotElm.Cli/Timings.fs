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
    let known = all |> List.map _.SpanId |> HashSet
    let rec below depth parts =
        parts
        |> List.groupBy (fun (step: Activity) -> step.DisplayName)
        |> List.collect (fun (name, same) ->
            let time = same |> List.sumBy _.Duration.TotalMilliseconds
            let name = String(' ', 2 * depth) + name + (if same.Length > 1 then $" ({same.Length} times)" else "")
            let inside = all |> List.filter (fun step -> same |> List.exists (fun it -> it.SpanId = step.ParentSpanId))
            $"{name, -44}{time, 9:F0} ms" :: below (depth + 1) inside)
    all |> List.filter (fun step -> not (known.Contains step.ParentSpanId)) |> below 0

/// Does the work, and then tells about its steps among the errors, where no other program takes it for the answer.
let told (command: string) (work: unit -> int) : int =
    let steps = ConcurrentQueue<Activity>()
    // It is made when it is first used, and asks the listener at once, so it has to be there before.
    let source = Timing.source
    use listener = new ActivityListener()
    listener.ShouldListenTo <- fun one -> obj.ReferenceEquals(one, source)
    listener.Sample <- SampleActivity<ActivityContext>(fun _ -> ActivitySamplingResult.AllData)
    listener.ActivityStopped <- fun step -> steps.Enqueue step
    ActivitySource.AddActivityListener listener
    let code = Timing.step command work
    lines steps |> List.iter Say.asideLine
    code
