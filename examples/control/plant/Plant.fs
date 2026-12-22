namespace Example.Plant

open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("example/plant@1.0.0")>]
do ()

/// The real one talks to the hardware.
type IPlant =
    abstract Level: Flow<World, string, int64>
    abstract Temperature: Flow<World, string, int64>
    abstract SetHeater: bool -> Flow<World, string, unit>
    abstract SetInlet: bool -> Flow<World, string, unit>

[<AbstractClass; Sealed>]
type Plant =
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
