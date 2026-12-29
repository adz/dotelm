namespace DotElm.Connection

open System
open System.Collections.Generic
open Axial
open Axial.Network
open DotElm.Core

/// What a device does with the bytes that arrive: it answers with bytes of its own, or with none.
type private Device = { Name: string; Answer: byte array -> byte array }

/// A network inside one test. On the other side are devices that the test makes, each a function.
/// A line can cut an answer in pieces, bring it late, or be lost before or after the device got the bytes. The seed of
/// the power chooses that, and only while `Unreliable` is on. A device is another computer: it goes on when the power
/// of this one is off.
[<Sealed>]
type SimulatedNetwork(power: Power) =
    let network: INetwork = TestNetwork()
    let devices = Dictionary<struct (string * int), Device>()
    let mutable lines = 0
    let mutable isUnreliable = false

    /// This counts as a change, so that the power can go off here too.
    let tell what = Flow.sync (fun () -> if not power.IsOff then power.Step what)

    let goesWrong () = isUnreliable && power.Seed.Pick 6 = 0

    /// Some of these come when the program has just given up, and some while it already asks for something else.
    let late () = TimeSpan.FromMilliseconds(float (1 + power.Seed.Pick 20_000))

    let send (answer: byte array) line = flow {
        if answer.Length > 1 && goesWrong () then
            let cut = 1 + power.Seed.Pick(answer.Length - 1)
            do! Network.send answer[.. cut - 1] line
            do! Flow.sleep (TimeSpan.FromMilliseconds 1.)
            do! Network.send answer[cut..] line
        else
            do! Network.send answer line
    }

    let rec serve device line : Flow<unit, NetworkError, unit> = flow {
        match! Network.receive line with
        | None -> return ()
        | Some _ when goesWrong () ->
            do! tell $"the connection is lost before {device.Name} gets anything"
            return! Network.close line
        | Some bytes ->
            let answer = device.Answer bytes
            do! tell $"{device.Name} gets {bytes.Length} bytes"
            if goesWrong () then
                do! tell $"the connection is lost before {device.Name} answers"
                return! Network.close line
            else
                if goesWrong () then
                    do! tell $"the answer of {device.Name} comes late"
                    do! Flow.sleep (late ())
                if answer.Length > 0 then do! send answer line
                return! serve device line
    }

    /// A device that is itself at fault closes the line, and the story says why.
    let over device (exit: Exit<unit, NetworkError>) =
        match exit with
        | Exit.Failure cause ->
            Cause.defects cause |> Flow.forEach (fun fault -> tell $"{device.Name} is at fault: {fault.Message}")
        | Exit.Success _ -> Flow.succeed ()

    /// One line to a device: a listener of its own, that takes one connection.
    let connected device = flow {
        lines <- lines + 1
        let place = Network.local $"line {lines}"
        let! ready = Deferred.make ()
        let! clock = Clock.service
        let life =
            flow {
                let! listener = network.Listen place
                let! _ = Deferred.succeed () ready
                let! line = Network.accept listener
                return! serve device line
            }
            |> Flow.scoped
            |> Flow.exit
            |> Flow.bind (over device)
            |> Flow.withClock clock
        // Not a fiber: that starts on the thread pool, which a run on one thread cannot see.
        do! Flow.sync (fun () -> life |> Flow.startTask () |> ignore)
        do! Deferred.await ready
        return! network.Connect place
    }

    /// While this is on, the seed decides whether something goes wrong.
    member _.Unreliable
        with set value = isUnreliable <- value

    /// From now on this device answers at that address.
    member _.Add(host: string, port: int, answer: byte array -> byte array) =
        devices[struct (host, port)] <- { Name = $"{host}:{port}"; Answer = answer }

    interface INetwork with
        member _.Listen place = network.Listen place
        member _.Connect place =
            match place with
            | Endpoint.Tcp(host, port) ->
                match devices.TryGetValue(struct (host, port)) with
                | true, device -> connected device
                | _ -> network.Connect place
            | _ -> network.Connect place
