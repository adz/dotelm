namespace Equipment

open System
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("local/plant@1.0.0")>]
do ()

/// The real one talks to the hardware.
type IPlant =
    abstract Level: Flow<World, string, int64>
    abstract Temperature: Flow<World, string, int64>
    abstract SetHeater: bool -> Flow<World, string, unit>
    abstract SetInlet: bool -> Flow<World, string, unit>

/// A tank that is not there. It prints what is done to it, so that the example runs without equipment.
type PretendPlant() =
    let mutable level, temperature, heater, inlet = 0L, 20L, false, false
    let set name (was: bool) (on: bool) =
        if was <> on then
            let state = if on then "on" else "off"
            Console.WriteLine $"level {level}, temperature {temperature}: {name} {state}"
    interface IPlant with
        member _.Level = flow {
            level <- level + (if inlet then 1L else 0L)
            return level
        }
        member _.Temperature = flow {
            temperature <- temperature + (if heater then 1L else 0L)
            return temperature
        }
        member _.SetHeater on = flow {
            set "heater" heater on
            heater <- on
        }
        member _.SetInlet on = flow {
            set "inlet" inlet on
            inlet <- on
        }

[<AbstractClass; Sealed>]
type Plant =
    [<AddsServices>]
    static member Services(services: Services) = services.With<IPlant>(PretendPlant())
    static member private Ask(what: IPlant -> Flow<World, string, 'A>) : Task<string, 'A> =
        Task<_, _>(Flow.envWith (fun (world: World) -> world.Get<IPlant>()) |> Flow.bind what)
    static member private Do(what: IPlant -> Flow<World, string, unit>) : Task<string, Unit> =
        Plant.Ask(fun plant -> what plant |> Flow.map (fun () -> Unit()))

    [<Elm("Plant.level"); Needs(typeof<IPlant>)>]
    static member Level() = Plant.Ask _.Level
    [<Elm("Plant.temperature"); Needs(typeof<IPlant>)>]
    static member Temperature() = Plant.Ask _.Temperature
    [<Elm("Plant.setHeater"); Needs(typeof<IPlant>)>]
    static member SetHeater(on: bool) = Plant.Do(fun plant -> plant.SetHeater on)
    [<Elm("Plant.setInlet"); Needs(typeof<IPlant>)>]
    static member SetInlet(on: bool) = Plant.Do(fun plant -> plant.SetInlet on)
