/// The control loop, with equipment that fails and answers late in the orders of many seeds.
module Example.Control.Tests.ControlStormTests

open System
open System.Collections.Generic
open Axial
open DotElm
open DotElm.Control
open DotElm.Core
open Example.Control.Tests.ControlTests
open Xunit

/// What was wrong in one run of 600 readings, and how many faults were told.
let private storm (image: ElmImage) (seed: int64) =
    let chance = Random(int seed)
    let clock = SimulatedClock()
    let wrong = List<string>()
    let mutable faults, last, told, isStormy = 0, 0., -1000., true
    let passed () = (clock :> IClock).Passed
    /// Some of what is asked takes long or fails. A device does not always stop when it is told to.
    let trouble longest : Flow<World, string, unit> =
        match (if isStormy then chance.Next 20 else 20) with
        | 0 -> Flow.fail "gone"
        | 1 -> slow (chance.Next(longest: int))
        | 2
        | 3 -> slow (chance.Next longest) |> Flows.Unstoppable
        | 4 -> slow 50
        | _ -> Flow.succeed ()
    let plant = ref Unchecked.defaultof<Pretend>
    let reading count =
        Flow.delay (fun () ->
            isStormy <- count < 500
            // It waited after a fault, so it began again with safe outputs.
            if passed () - last > 1000. && not plant.Value.Safe then
                wrong.Add $"it began again at {passed ()} without safe outputs"
            last <- passed ()
            trouble 80)
    // The loop waits at least twice the limit for a write. What arrives later still can undo the safe outputs.
    let writing _ =
        Flow.delay (fun () -> trouble 100)
        |> Flow.map (fun () ->
            if passed () > told && passed () < told + 1000. then
                wrong.Add $"a write arrived at {passed ()}, after it said at {told} that the outputs are safe")
    plant.Value <- Pretend(read = reading, write = writing)
    let telling =
        { new IFaults with
            member _.Tell message =
                Flow.sync (fun () ->
                    if message.Contains "Trying again" then faults <- faults + 1
                    if message.Contains "The outputs are safe" then
                        told <- passed ()
                        if not plant.Value.Safe then wrong.Add $"at {told} it said: {message}")
        }
    let services =
        Services.None.With<IClock>(clock).With<Seed>(Seed seed).With<IRecordings>(Recordings()).With<IFaults>(telling)
    match run image services plant.Value (fun plant -> plant.Reads > 600) with
    | None -> ()
    | Some code -> wrong.Add $"it ended by itself with {code} after {plant.Value.Reads} readings"
    if not plant.Value.Safe then wrong.Add "the outputs are not safe at the end"
    List.ofSeq wrong, faults

[<Fact>]
let ``equipment that fails at random never ends the loop, and the outputs are safe whenever it says so`` () =
    let image = load (goingOn id)
    let runs = [ for seed in 1L .. 15L -> seed, storm image seed ]
    let wrong = [
        for seed, (found, _) in runs do
            for one in found -> $"seed {seed}: {one}"
    ]
    Assert.True(wrong.IsEmpty, String.Join("\n", List.truncate 12 wrong))
    Assert.True(runs |> List.forall (fun (_, (_, faults)) -> faults > 3), "The equipment hardly failed.")
