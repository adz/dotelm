namespace Example.Stock

open System.Collections.Generic
open Termacy.Elm
open Termacy.Elm.Core

[<assembly: ElmPackage("example/stock@1.0.0")>]
do ()

type IStock =
    abstract Take: name: string * count: int64 -> int64 option

/// What is left of each product, in memory.
type Shelf(products: (string * int64) seq) =
    let left = Dictionary<string, int64>(dict products)

    interface IStock with
        member _.Take(name, count) =
            lock left (fun () ->
                match left.TryGetValue name with
                | true, found when found >= count ->
                    left[name] <- found - count
                    Some left[name]
                | _ -> None)

[<AbstractClass; Sealed>]
type Stock =
    /// The record's fields, in the order of their names.
    [<Elm("Stock.reserve"); Needs(typeof<IStock>)>]
    static member Reserve(count: int64, name: string) : Task<string, int64> =
        Work.Start(fun services _ ->
            task {
                match services.Get<IStock>().Take(name, count) with
                | Some left -> return Result<string, int64>.Ok left :> Result<string, int64>
                | None -> return Result<string, int64>.Err $"too few of {name}"
            })
