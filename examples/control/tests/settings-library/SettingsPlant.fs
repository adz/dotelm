namespace Equipment

open System
open System.Runtime.CompilerServices
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("test/settings@1.0.0")>]
do ()

/// A source of limits and recipes for the settings example in the tests.
type ISettingsPlant =
    abstract Limits: Flow<World, string, int64 * int64>
    abstract Recipe: Flow<World, string, int64>

type private LimitsState() =
    static let states = ConditionalWeakTable<ISettingsPlant, LimitsState>()
    let mutable known = false
    let mutable low, high = 0L, 0L
    let mutable current: obj = null
    static member For(plant: ISettingsPlant) = states.GetValue(plant, fun _ -> LimitsState())
    member _.Use(newLow: int64, newHigh: int64, make: unit -> obj) =
        if newLow >= newHigh then
            if known then
                Console.WriteLine $"settings refused: low {newLow} must be below high {newHigh}; keeping {low}..{high}"
                struct (true, current, "")
            else
                struct (false, null, $"settings refused: low {newLow} must be below high {newHigh}")
        elif known && newLow = low && newHigh = high then
            struct (true, current, "")
        else
            let made = make ()
            low <- newLow
            high <- newHigh
            current <- made
            known <- true
            struct (true, made, "")

[<AbstractClass; Sealed>]
type SettingsPlant =
    static member private Ask(what: ISettingsPlant -> Flow<World, string, 'A>) : Task<string, 'A> =
        Task<_, _>(Flow.envWith (fun (world: World) -> world.Get<ISettingsPlant>()) |> Flow.bind what)

    [<Elm("Settings.recipe"); Needs(typeof<ISettingsPlant>)>]
    static member Recipe() = SettingsPlant.Ask _.Recipe

    [<Elm("Settings.limits"); Needs(typeof<ISettingsPlant>)>]
    static member Limits<'S>(make: Fn<int64, Fn<int64, 'S>>) : Task<string, 'S> =
        SettingsPlant.Ask(fun plant -> flow {
            let! (newLow, newHigh) = plant.Limits
            let made () = box (make.Call(newLow).Call(newHigh))
            match (LimitsState.For plant).Use(newLow, newHigh, made) with
            | struct (true, value, _) -> return unbox<'S> value
            | struct (false, _, reason) -> return! Flow.fail reason
        })
