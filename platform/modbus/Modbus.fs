namespace DotElm.Modbus

open System
open System.Buffers.Binary
open System.Collections.Concurrent
open System.IO
open System.Net.Sockets
open System.Threading
open System.Threading.Tasks
open Axial
open DotElm
open DotElm.Core

[<assembly: ElmPackage("dotelm/modbus@1.0.0")>]
do ()

/// Numbers of two bytes, the higher one first.
[<AutoOpen>]
module private Words =
    let get (bytes: byte array) at = BinaryPrimitives.ReadUInt16BigEndian(ReadOnlySpan(bytes, at, 2))
    let put (bytes: byte array) at (value: uint16) = BinaryPrimitives.WriteUInt16BigEndian(Span(bytes, at, 2), value)

type private Answer<'A> = Microsoft.FSharp.Core.Result<'A, string>

/// Where a device is: its host, its port and its unit there.
type Address = { Host: string; Port: int; Unit: byte }

/// Asks a device one thing. Both are without the header that Modbus TCP puts before them.
type IModbus =
    abstract Ask:
        Address * request: byte array * stop: CancellationToken ->
            Task<Microsoft.FSharp.Core.Result<byte array, string>>

/// One connection, whose calls take turns.
type private Line(host: string, port: int) =
    let turn = new SemaphoreSlim 1
    let mutable client: TcpClient = null
    let mutable number = 0us

    let close () =
        if not (isNull client) then client.Dispose()
        client <- null

    /// The device closed it, or something is left from before that no call waits for.
    let isStale () = client.Client.Poll(0, SelectMode.SelectRead)

    let connect (stop: CancellationToken) = task {
        if not (isNull client) && isStale () then close ()
        if isNull client then
            client <- new TcpClient(NoDelay = true)
            do! client.ConnectAsync(host, port, stop)
    }

    let exchange unit (request: byte array) (stop: CancellationToken) = task {
        do! connect stop
        number <- number + 1us
        let frame = Array.zeroCreate<byte> (7 + request.Length)
        put frame 0 number
        put frame 4 (uint16 (request.Length + 1))
        frame[6] <- unit
        request.CopyTo(frame, 7)
        let stream = client.GetStream()
        do! stream.WriteAsync(ReadOnlyMemory frame, stop)
        let header = Array.zeroCreate<byte> 7
        do! stream.ReadExactlyAsync(Memory header, stop)
        let length = int (get header 4)
        let isAnswer = get header 0 = number && get header 2 = 0us && header[6] = unit
        if not isAnswer || length < 3 || length > 254 then
            return raise (InvalidDataException "it sent something that is no answer to the request")
        else
            let answer = Array.zeroCreate<byte> (length - 1)
            do! stream.ReadExactlyAsync(Memory answer, stop)
            return answer
    }

    member _.Ask(unit, request, patience: TimeSpan, stop: CancellationToken) : Task<Answer<byte array>> = task {
        do! turn.WaitAsync stop
        use limit = CancellationTokenSource.CreateLinkedTokenSource stop
        limit.CancelAfter patience
        let failed reason = Error $"{host}:{port}: {reason}"
        try
            try
                let! answer = exchange unit request limit.Token
                return Ok answer
            with error ->
                // Half an answer may still be on its way, and must not be taken for the next one.
                close ()
                match error with
                | :? OperationCanceledException when stop.IsCancellationRequested -> return raise error
                | :? OperationCanceledException -> return failed $"no answer within {patience.TotalSeconds} seconds"
                | :? EndOfStreamException -> return failed "it closed the connection"
                | :? IOException when (error.InnerException :? SocketException) ->
                    return failed error.InnerException.Message
                | _ -> return failed error.Message
        finally
            turn.Release() |> ignore
    }
    interface IDisposable with
        member _.Dispose() =
            close ()
            turn.Dispose()

/// Devices on the network. Connections are kept for as long as this is.
type ModbusTcp(patience: TimeSpan) =
    let lines = ConcurrentDictionary<struct (string * int), Line>()
    new() = new ModbusTcp(TimeSpan.FromSeconds 5.)
    interface IModbus with
        member _.Ask(address, request, stop) =
            let line =
                lines.GetOrAdd(struct (address.Host, address.Port), fun _ -> new Line(address.Host, address.Port))
            line.Ask(address.Unit, request, patience, stop)
    interface IDisposable with
        member _.Dispose() =
            for line in lines.Values do
                (line :> IDisposable).Dispose()

[<AbstractClass; Sealed>]
type Modbus =
    [<AddsServices>]
    static member Services(services: Services) = services.With<IModbus>(new ModbusTcp())

    static member private Refusal(code: byte) =
        match code with
        | 1uy -> "it cannot do that (exception 1)"
        | 2uy -> "it has no such address (exception 2)"
        | 3uy -> "it does not take that value or count (exception 3)"
        | 4uy -> "it failed while doing it (exception 4)"
        | 6uy -> "it is busy (exception 6)"
        | 10uy
        | 11uy -> $"the gateway cannot reach the unit (exception {code})"
        | code -> $"it refused (exception {code})"

    /// Sends a request once it is known to be one that Modbus can carry.
    static member private Ask
        (what: string, host: string, port: int64, unit: int64, wrong: string option, request: unit -> byte array, read)
        : Task<string, 'A> =
        let wrong =
            if port < 1L || port > 65535L then Some $"there is no port {port}"
            elif unit < 0L || unit > 255L then Some $"there is no unit {unit}"
            else wrong
        let failed reason = Error $"Modbus {what} at {host}:{port}: {reason}"
        let work (service: IModbus) (stop: CancellationToken) : Task<Answer<'A>> = task {
            match wrong with
            | Some reason -> return failed reason
            | None ->
                let request = request ()
                let address = { Host = host; Port = int port; Unit = byte unit }
                match! service.Ask(address, request, stop) with
                | Error reason -> return Error $"Modbus {what}: {reason}"
                | Ok answer when answer.Length = 2 && answer[0] = (request[0] ||| 0x80uy) ->
                    return failed (Modbus.Refusal answer[1])
                | Ok answer when answer[0] <> request[0] -> return failed "it answered something else"
                | Ok answer ->
                    match read answer with
                    | Some value -> return Ok value
                    | None -> return failed "it answered with a wrong size or other values"
        }
        Task<_, _>(
            Flow.envWith (fun (world: World) -> world.Get<IModbus>())
            |> Flow.bind (fun service -> Flow.fromTaskResult (work service))
        )

    static member private Outside(address: int64, count: int64, most: int64) =
        if count < 1L || count > most then
            Some $"one request takes 1 to {most} values, not {count}"
        elif address < 0L || address > 65536L - count then
            Some $"addresses are 0 to 65535, and this asks for {count} from {address}"
        else
            None

    static member private Start(code: int64, address: int64, count: int64, data: byte array) =
        let request = Array.zeroCreate<byte> (5 + data.Length)
        request[0] <- byte code
        put request 1 (uint16 address)
        put request 3 (uint16 count)
        data.CopyTo(request, 5)
        request

    [<Elm("Modbus.Wire.read"); Needs(typeof<IModbus>)>]
    static member Read(host: string, port: int64, unit: int64, code: int64, address: int64, count: int64) =
        let isBits = code < 3L
        let wrong = Modbus.Outside(address, count, (if isBits then 2000L else 125L))
        let size = if isBits then (int count + 7) / 8 else int count * 2
        let value (answer: byte array) index =
            if isBits then
                int64 ((answer[2 + index / 8] >>> (index % 8)) &&& 1uy)
            else
                int64 (get answer (2 + index * 2))
        let read (answer: byte array) =
            if answer.Length = size + 2 && int answer[1] = size then
                Some(ElmList<int64>.Of(Array.init (int count) (value answer)))
            else
                None
        let request () = Modbus.Start(code, address, count, [||])
        Modbus.Ask($"reading {count} from {address}", host, port, unit, wrong, request, read)

    [<Elm("Modbus.Wire.write"); Needs(typeof<IModbus>)>]
    static member Write(host: string, port: int64, unit: int64, code: int64, address: int64, values: ElmList<int64>) =
        let values = values.ToArray()
        let count = int64 values.Length
        let isBits = code = 15L
        let wrong =
            Modbus.Outside(address, count, (if isBits then 1968L else 123L))
            |> Option.orElseWith (fun () ->
                values
                |> Array.tryFind (fun value -> value < -32768L || value > 65535L)
                |> Option.map (fun value -> $"a register holds -32768 to 65535, not {value}"))
        let request () =
            let data = Array.zeroCreate<byte> (1 + (if isBits then (values.Length + 7) / 8 else values.Length * 2))
            data[0] <- byte (data.Length - 1)
            values
            |> Array.iteri (fun index value ->
                if isBits then
                    let place = 1 + index / 8
                    data[place] <- data[place] ||| (byte value <<< (index % 8))
                else
                    put data (1 + index * 2) (uint16 (value &&& 0xFFFFL)))
            Modbus.Start(code, address, count, data)
        /// It repeats the address and the count.
        let read (answer: byte array) =
            let expected = Modbus.Start(code, address, count, [||])
            if answer.AsSpan().SequenceEqual(ReadOnlySpan expected) then Some(Unit()) else None
        Modbus.Ask($"writing {count} to {address}", host, port, unit, wrong, request, read)
