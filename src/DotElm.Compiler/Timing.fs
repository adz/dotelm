/// The steps of the work, for `--timings` and for any other tool that listens to .NET's activities, as OpenTelemetry
/// does. A step that nobody listens to costs next to nothing.
module DotElm.Compiler.Timing

open System.Diagnostics

let name = "DotElm"

let source = new ActivitySource(name)

/// Does the work as a step with this name. Steps inside it are parts of it.
let step (name: string) (work: unit -> 'made) : 'made =
    use _ = source.StartActivity name
    work ()
