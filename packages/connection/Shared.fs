namespace DotElm.Connection

open System
open Axial.Network
open DotElm
open DotElm.Core

module internal Reasons =
    /// The same words as in C, where the system's own words differ.
    let of' (error: NetworkError) =
        match error with
        | NetworkError.ConnectFailed _ -> "nothing accepts a connection there"
        | _ -> "the connection was lost"

module internal Bytes =
    let wrong (bytes: int64 array) =
        bytes
        |> Array.tryFind (fun value -> value < 0L || value > 255L)
        |> Option.map (fun value -> $"a byte is 0 to 255, not {value}")

    let toElm (bytes: byte array) = ElmList<int64>.Of(Array.map int64 bytes)

module internal Limits =
    let time (limit: int64) = TimeSpan.FromMilliseconds(float (min limit 1_000_000_000L))
