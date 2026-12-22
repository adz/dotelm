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

/// Where a device is: its host, its port and its unit there.
type Address = { Host: string; Port: int; Unit: byte }

/// Why a device gave no answer.
[<RequireQualifiedAccess>]
type Silence =
    | NotConnected of reason: string
    | ConnectionLost of reason: string
    | NoAnswerWithin of seconds: float
    /// What came was not an answer to the request.
    | OtherAnswer

    override this.ToString() =
        match this with
        | NotConnected reason
        | ConnectionLost reason -> reason
        | NoAnswerWithin seconds -> $"no answer within {seconds} seconds"
        | OtherAnswer -> "it sent something that is no answer to the request"

/// Asks a device one thing. Both are without the header that Modbus TCP puts before them.
type IModbus =
    abstract Ask: Address * request: byte array -> Flow<unit, Silence, byte array>

[<RequireQualifiedAccess>]
type private Connection =
    | Closed
    | Open of TcpClient

/// The way to one host and port. Its calls take turns.
type private Line(host: string, port: int, patience: TimeSpan, turn: FlowSemaphore) =
    let mutable connection = Connection.Closed
    let mutable number = 0us

    let close () =
        match connection with
        | Connection.Open client -> client.Dispose()
        | Connection.Closed -> ()
        connection <- Connection.Closed

    let reasonOf (error: exn) =
        match error, error.InnerException with
        | :? EndOfStreamException, _ -> "it closed the connection"
        | _, (:? SocketException as inner) -> inner.Message
        | _ -> error.Message

    let connect: Flow<unit, Silence, TcpClient> = flow {
        let client = new TcpClient(NoDelay = true)
        // Known from here on, so that it is closed when connecting fails or is stopped.
        connection <- Connection.Open client
        do!
            Flow.attemptTask (fun stop -> task { do! client.ConnectAsync(host, port, stop) })
            |> Flow.mapError (reasonOf >> Silence.NotConnected)
        return client
    }

    let connected: Flow<unit, Silence, TcpClient> =
        Flow.delay (fun () ->
            match connection with
            // The device closed it, or something is left from before that no call waits for.
            | Connection.Open client when client.Client.Poll(0, SelectMode.SelectRead) ->
                close ()
                connect
            | Connection.Open client -> Flow.succeed client
            | Connection.Closed -> connect)

    let receive (stream: NetworkStream) count = flow {
        let bytes = Array.zeroCreate<byte> count
        do!
            Flow.attemptTask (fun stop -> task { do! stream.ReadExactlyAsync(Memory bytes, stop) })
            |> Flow.mapError (reasonOf >> Silence.ConnectionLost)
        return bytes
    }

    let exchange unit (request: byte array) = flow {
        let! client = connected
        number <- number + 1us
        let frame = Array.zeroCreate<byte> (7 + request.Length)
        put frame 0 number
        put frame 4 (uint16 (request.Length + 1))
        frame[6] <- unit
        request.CopyTo(frame, 7)
        let stream = client.GetStream()
        do!
            Flow.attemptTask (fun stop -> task { do! stream.WriteAsync(ReadOnlyMemory frame, stop) })
            |> Flow.mapError (reasonOf >> Silence.ConnectionLost)
        let! header = receive stream 7
        let length = int (get header 4)
        let isAnswer = get header 0 = number && get header 2 = 0us && header[6] = unit
        if not isAnswer || length < 3 || length > 254 then
            return! Flow.fail Silence.OtherAnswer
        else
            return! receive stream (length - 1)
    }

    member _.Ask(unit, request) : Flow<unit, Silence, byte array> =
        exchange unit request
        |> Flow.timeout patience (Silence.NoAnswerWithin patience.TotalSeconds)
        |> Flow.onExit (function
            | Exit.Success _ -> Flow.succeed ()
            // Half an answer may still be on its way, and must not be taken for the next one.
            | Exit.Failure _ -> Flow.sync close)
        |> Semaphore.withPermit turn

    interface IDisposable with
        member _.Dispose() = close ()

/// Devices on the network. Connections are kept for as long as this is.
type ModbusTcp(patience: TimeSpan) =
    let lines = ConcurrentDictionary<struct (string * int), Line>()
    new() = new ModbusTcp(TimeSpan.FromSeconds 5.)
    interface IModbus with
        member _.Ask(address, request) = flow {
            let! turn = Semaphore.make 1
            let line =
                lines.GetOrAdd(
                    struct (address.Host, address.Port),
                    fun _ -> new Line(address.Host, address.Port, patience, turn)
                )
            return! line.Ask(address.Unit, request)
        }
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
        let failed (reason: string) = Flow.fail $"Modbus {what} at {host}:{port}: {reason}"
        let ask (service: IModbus) = flow {
            let request = request ()
            let! answer =
                service.Ask({ Host = host; Port = int port; Unit = byte unit }, request)
                |> Flow.localEnv ignore
                |> Flow.recover (fun silence -> failed (silence.ToString()))
            if answer.Length = 2 && answer[0] = (request[0] ||| 0x80uy) then
                return! failed (Modbus.Refusal answer[1])
            elif answer[0] <> request[0] then
                return! failed "it answered something else"
            else
                match read answer with
                | Some(value: 'A) -> return value
                | None -> return! failed "it answered with a wrong size or other values"
        }
        Task<_, _>(
            match wrong with
            | Some reason -> failed reason
            | None -> Flow.envWith (fun (world: World) -> world.Get<IModbus>()) |> Flow.bind ask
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
