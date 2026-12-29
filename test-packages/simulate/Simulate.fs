namespace DotElm.Simulate

open System
open System.Collections.Generic
open System.Reflection
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/simulate@1.0.0")>]
do ()

/// Where the power goes off in one run. The first run has it on until the work is done, and counts the changes.
[<Sealed>]
type internal Cuts(counts: List<int>, power: Power) =
    let mutable cuts = 0
    /// The power goes off during what follows, or right after it.
    member _.Begin() =
        let from = power.Steps
        let at = cuts
        cuts <- cuts + 1
        if at < counts.Count then power.CutAt <- from + power.Seed.Pick(counts[at] + 2)
        fun () -> if at >= counts.Count then counts.Add(power.Steps - from)

/// Why work together with a power cut ended.
[<RequireQualifiedAccess>]
type private Ended<'X> =
    | Done
    | Off
    | Failed of 'X

[<AbstractClass; Sealed>]
type Simulation =
    static member private Seeds = 200

    /// The simulated services of the libraries that this program uses.
    static member private Added(services: Services) : Services =
        if isNull Testing.Program then
            services
        else
            (services, Testing.Program.GetReferencedAssemblies() |> Seq.map Assembly.Load)
            ||> Seq.fold (fun services library ->
                (services, library.GetExportedTypes() |> Seq.collect _.GetMethods())
                ||> Seq.fold (fun services found ->
                    if found.IsDefined(typeof<AddsSimulatedServicesAttribute>, false) then
                        found.Invoke(null, [| services |]) :?> Services
                    else
                        services))

    /// What went wrong with this seed, and how long the story of it is.
    static member private Once(work: Task<string, Unit>, counts, number: int64) : struct (int * string) option =
        let power = Power(Seed(-number))
        let services =
            Services.None.With<IClock>(SimulatedClock()).With<Seed>(Seed number).With<Power>(power) |> Simulation.Added
        let services = services.With<Cuts>(Cuts(counts, power))
        let told (problem: string) =
            let story = [ for line in power.Story -> "    " + line ]
            Some(struct (story.Length, String.concat "\n" ($"{problem}\n\nSeed {number}. What happened:\n" :: story)))
        let run: Flow<unit, Never, Core.Result<string, Unit>> =
            Flow.fromTask (fun stop -> Work.Run(work, services, stop))
        match Flow.run () run with
        | Exit.Success(:? Core.Result<string, Unit>.Err as failed) -> told failed.Item0
        | Exit.Success _ -> None
        | Exit.Failure cause ->
            let problems = [
                for problem in Cause.defects cause ->
                    match problem with
                    | :? MissingServiceException as missing ->
                        $"There is no simulated {missing.Service.FullName} yet, so Simulate can't run this task."
                    | _ -> problem.Message
            ]
            told (String.concat "\n" ("The program stopped." :: problems))

    [<Elm("Simulate.Run.run")>]
    static member Run(work: Task<string, Unit>) : string =
        let counts = List<int>()
        // The power stays on for seed 1, whatever is asked for: it counts the changes. So the others don't depend on
        // where this begins.
        let first = Simulation.Once(work, counts, 1L)
        let from = max 1L Testing.Seed
        let others =
            [ max 2L from .. from + int64 Simulation.Seeds - 1L ]
            |> List.choose (fun number -> Simulation.Once(work, counts, number))
        let problems = if from = 1L then Option.toList first @ others else others
        match problems with
        | [] when counts.Contains 0 -> "The power could not go off in the middle: nothing was changed there."
        | [] -> ""
        | _ ->
            let struct (_, shortest) = problems |> List.minBy (fun (struct (length, _)) -> length)
            shortest

    [<Elm("Simulate.Run.powerCutDuring")>]
    static member PowerCutDuring<'X, 'A>(works: ElmList<Task<'X, 'A>>) : Task<'X, ElmList<'A>> =
        let during (world: World) : Flow<World, 'X, ElmList<'A>> = flow {
            let power = world.Get<Power>()
            let ended = world.Get<Cuts>().Begin()
            let confirmed = List<'A>()
            let failing (work: Flow<World, 'X, 'B>) = work |> Flow.mapError Ended.Failed
            let all: Flow<World, Ended<'X>, Unit> = flow {
                for work in works.ToArray() do
                    let! value = failing work.Flow
                    confirmed.Add value
                return! Flow.fail Ended.Done
            }
            let off: Flow<World, Ended<'X>, Unit> = flow {
                do! Flow.fromTask (fun stop -> task { do! power.Off stop })
                return! Flow.fail Ended.Off
            }
            let! result =
                (Flows.Together [ Task<_, _> all; Task<_, _> off ]).Flow
                |> Flow.map (fun _ -> Ended.Done)
                |> Flow.recover Flow.succeed
            ended ()
            match result with
            | Ended.Failed problem when not power.IsOff -> return! Flow.fail problem
            | _ ->
                power.Restart()
                return ElmList<'A>.Of(confirmed.ToArray())
        }
        Task<_, _>(Flow.env |> Flow.bind during)
