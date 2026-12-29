/// A Modbus TCP device that is not there: a tank with a heater and an inlet valve, on this computer.
module Example.Modbus.Device

open System
open System.Buffers.Binary
open System.IO
open System.Net
open System.Net.Sockets
open System.Threading
open System.Threading.Tasks

type Tank(port: int) =
    let listener = new TcpListener(IPAddress.Loopback, port)
    let stop = new CancellationTokenSource()
    let gate = obj ()
    let mutable open': TcpClient list = []
    let registers = Array.zeroCreate<uint16> 1000
    let coils = Array.zeroCreate<bool> 2000
    let inputs = Array.zeroCreate<bool> 2000

    let number (data: byte array) at = int (BinaryPrimitives.ReadUInt16BigEndian(ReadOnlySpan(data, at, 2)))
    let bits (from: bool array) address count = [|
        for index in 0 .. (count + 7) / 8 - 1 ->
            Seq.sum [
                for bit in 0..7 do
                    if index * 8 + bit < count && from[address + index * 8 + bit] then 1uy <<< bit
            ]
    |]
    let words address count = [|
        for index in address .. address + count - 1 do
            yield byte (registers[index] >>> 8)
            yield byte registers[index]
    |]
    let sized data = Array.append [| byte (Array.length data) |] data

    let answer (request: byte array) =
        let code, address, count = request[0], number request 1, number request 3
        let refuse reason = [| code ||| 0x80uy; reason |]
        let within size = address + count <= size
        match code with
        | 1uy when within coils.Length -> Array.append [| code |] (sized (bits coils address count))
        | 2uy when within inputs.Length -> Array.append [| code |] (sized (bits inputs address count))
        | 3uy
        | 4uy when within registers.Length -> Array.append [| code |] (sized (words address count))
        | 15uy when within coils.Length ->
            for index in 0 .. count - 1 do
                coils[address + index] <- (request[6 + index / 8] >>> (index % 8)) &&& 1uy = 1uy
            request[..4]
        | 16uy when within registers.Length ->
            for index in 0 .. count - 1 do
                registers[address + index] <- uint16 (number request (6 + index * 2))
            request[..4]
        | 1uy
        | 2uy
        | 3uy
        | 4uy
        | 15uy
        | 16uy -> refuse 2uy
        | _ -> refuse 1uy

    /// The answer begins as the request did, with its own length.
    let framed (header: byte array) (reply: byte array) = [|
        yield! header[..3]
        0uy
        byte (reply.Length + 1)
        header[6]
        yield! reply
    |]

    let serve (tank: Tank) (client: TcpClient) = task {
        use client = client
        client.NoDelay <- true
        let stream = client.GetStream()
        try
            while true do
                let header = Array.zeroCreate<byte> 7
                do! stream.ReadExactlyAsync(Memory header, stop.Token)
                let request = Array.zeroCreate<byte> (number header 4 - 1)
                do! stream.ReadExactlyAsync(Memory request, stop.Token)
                do! tank.Delay()
                let reply = lock gate (fun () -> tank.Change(answer request))
                do! stream.WriteAsync(ReadOnlyMemory(framed header reply), stop.Token)
        with
        | :? IOException
        | :? ObjectDisposedException
        | :? OperationCanceledException -> ()
    }

    /// The level, or any other input register. Input and holding registers are the same ones here.
    member _.Register
        with get index = lock gate (fun () -> int registers[index])
        and set index (value: int) = lock gate (fun () -> registers[index] <- uint16 value)
    member _.Coil index = lock gate (fun () -> coils[index])
    member _.Press(on: bool) = lock gate (fun () -> inputs[0] <- on)
    member _.Heater = lock gate (fun () -> coils[0])
    member _.Inlet = lock gate (fun () -> coils[1])
    /// The answer to a whole request, for a tank without a network.
    member _.Reply(request: byte array) = lock gate (fun () -> framed request[..6] (answer request[7..]))
    /// Waited for before each answer.
    member val Delay: unit -> Task = (fun () -> Task.CompletedTask) with get, set
    /// Changes an answer on its way out.
    member val Change: byte array -> byte array = id with get, set
    member _.Port = (listener.LocalEndpoint :?> IPEndPoint).Port

    member this.Start() =
        listener.Start()
        let accept = task {
            try
                while true do
                    let! client = listener.AcceptTcpClientAsync stop.Token
                    lock gate (fun () -> open' <- client :: open')
                    serve this client |> ignore
            with
            | :? OperationCanceledException
            | :? ObjectDisposedException -> ()
        }
        ignore accept

    /// Closes the connections there are, as when a cable is pulled out and put back.
    member _.Drop() =
        lock gate (fun () ->
            for client in open' do
                client.Dispose()
            open' <- [])

    /// The water rises and gets warmer, or falls and cools.
    member _.Step() =
        lock gate (fun () ->
            let change on up down index =
                let next = int registers[index] + (if on then up else -down)
                registers[index] <- uint16 (Math.Clamp(next, 0, 100))
            change coils[1] 2 1 0
            change coils[0] 2 1 1)

    interface IDisposable with
        member this.Dispose() =
            stop.Cancel()
            listener.Stop()
            this.Drop()
