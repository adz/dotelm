namespace DotElm.Tests.WorkerFixtures

open System
open System.Diagnostics
open System.Threading
open DotElm

[<AbstractClass; Sealed>]
type Adversary =
    [<Elm("Verification.crash")>]
    static member Crash(_: Unit) : bool = raise (InvalidOperationException "thrown in isolated worker")

    [<Elm("Verification.die")>]
    static member Die(_: Unit) : bool =
        Environment.Exit 57
        false

    [<Elm("Verification.hang")>]
    static member Hang(_: Unit) : bool =
        Thread.Sleep Timeout.Infinite
        false

    [<Elm("Verification.flood")>]
    static member Flood(_: Unit) : bool =
        let text = String.replicate 1024 "x"
        while true do
            Console.Write text
        false

    [<Elm("Verification.memory")>]
    static member Memory(_: Unit) : bool =
        let chunks = ResizeArray<byte array>()
        while true do
            chunks.Add(Array.zeroCreate<byte> (16 * 1024 * 1024))
        GC.KeepAlive chunks
        false

    [<Elm("Verification.environment")>]
    static member Environment(_: Unit) = isNull (Environment.GetEnvironmentVariable "DOTELM_VERIFY_SENTINEL")

    [<Elm("Verification.children")>]
    static member Children(path: string) : bool =
        let start = ProcessStartInfo("/bin/sh", UseShellExecute = false)
        for argument in [ "-c"; "sleep 60 & echo $$ $! > \"$1\"; wait"; "worker-child"; path ] do
            start.ArgumentList.Add argument
        use child = Process.Start start
        Thread.Sleep Timeout.Infinite
        false
