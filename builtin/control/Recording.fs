namespace DotElm.Control

open System
open System.IO
open System.Text
open System.Text.Json
open Axial
open Axial.Console
open Axial.FileSystem
open DotElm

/// One scan: when it read, what it read, and what it decided. A scan whose logic failed has decided nothing.
[<Struct>]
type Scan<'I, 'O> = { Time: float; Inputs: 'I; Outputs: 'O voption }

/// Some scans in a row, and what the logic remembered before the first of them.
type private Part<'I, 'S, 'O>(size: int) =
    member val Start = Unchecked.defaultof<'S> with get, set
    member val Count = 0 with get, set
    member val Scans: Scan<'I, 'O> array = Array.zeroCreate size

/// The scans of the last so many milliseconds. Older ones are written over, so it stays as large as it is, however long
/// a program runs. Elm values never change, so keeping one is keeping a reference to it: nothing is copied. With 0
/// milliseconds it keeps nothing.
type Recording<'I, 'S, 'O>(milliseconds: float) =
    /// To be repeated, the scans need a state to begin from. It is kept once for this many, and they go together.
    let size = 64
    let parts = System.Collections.Generic.Queue<Part<'I, 'S, 'O>>()
    let mutable current: Part<'I, 'S, 'O> = Unchecked.defaultof<_>
    let isOld time (part: Part<'I, 'S, 'O>) = part.Scans[part.Count - 1].Time < time - milliseconds
    let next time =
        // The one that is written over is used again, so a program that has run for a while makes no garbage here.
        let part = if parts.Count > 0 && isOld time (parts.Peek()) then parts.Dequeue() else Part size
        while parts.Count > 0 && isOld time (parts.Peek()) do
            parts.Dequeue() |> ignore
        part.Count <- 0
        parts.Enqueue part
        current <- part

    /// Before the logic runs, so that a scan is kept also when its logic fails.
    member _.Read(time: float, inputs: 'I, state: 'S) =
        if milliseconds > 0. then
            if parts.Count = 0 || current.Count = size then next time
            if current.Count = 0 then current.Start <- state
            current.Scans[current.Count] <- { Time = time; Inputs = inputs; Outputs = ValueNone }
            current.Count <- current.Count + 1

    member _.Decided(outputs: 'O) =
        if milliseconds > 0. then
            let last = current.Count - 1
            current.Scans[last] <- { current.Scans[last] with Outputs = ValueSome outputs }

    /// What the logic remembered before the first scan that is kept, and the scans.
    member _.Kept: ('S * Scan<'I, 'O> list) voption =
        if parts.Count = 0 then
            ValueNone
        else
            let scans = [
                for part in parts do
                    for index in 0 .. part.Count - 1 do
                        part.Scans[index]
            ]
            ValueSome(parts.Peek().Start, scans)

/// Where a control program leaves its recordings.
type IRecordings =
    /// Gives the place where it can be found.
    abstract Save: name: string * text: string -> Flow<unit, string, string>

/// Where a loop that goes on after a fault says so.
type IFaults =
    abstract Tell: message: string -> Flow<unit, string, unit>

/// Among the errors of the program, as a loop that ends does.
type FaultsOnConsole() =
    interface IFaults with
        member _.Tell message = Flow.sync (fun () -> Console.live.WriteErrorLine message)

type private Disk = {
    FileSystem: IFileSystem
} with

    interface IHasFileSystem with
        member disk.FileSystem = disk.FileSystem

/// Files in a folder. It holds the last ten, so a program that starts and fails again and again does not fill the disk.
type FolderOfRecordings(folder: string) =
    let most = 10
    let ending = ".recording.jsonl"
    interface IRecordings with
        member _.Save(name, text) =
            flow {
                let path = Path.Combine(Path.GetFullPath folder, name + ending)
                do! FileSystem.createDirectory folder
                do! Files.writeAtomic path (Encoding.UTF8.GetBytes text)
                let! all = FileSystem.getFiles folder ("*" + ending) SearchOption.TopDirectoryOnly
                // The names begin with the time.
                for old in all |> Seq.sortDescending |> Seq.skip (min most (Seq.length all)) do
                    do! FileSystem.deleteFile old
                return path
            }
            |> Flow.mapError string
            |> Flow.provide { FileSystem = FileSystem.live }

/// A recording as text: a line for how it began and ended, then one for each scan. Elm's values are as Elm writes them.
module internal RecordingText =
    let private line (write: Utf8JsonWriter -> unit) =
        use bytes = new MemoryStream()
        use writer = new Utf8JsonWriter(bytes)
        writer.WriteStartObject()
        write writer
        writer.WriteEndObject()
        writer.Flush()
        Encoding.UTF8.GetString(bytes.ToArray())

    /// `epoch` is what to add to the time of a scan for the time of day.
    let make (ended: string) (epoch: float) (start: 'S) (scans: Scan<'I, 'O> list) =
        let first =
            line (fun writer ->
                writer.WriteNumber("recording", 1)
                writer.WriteString("ended", ended)
                writer.WriteString("start", Display.Of start))
        let each (scan: Scan<'I, 'O>) =
            line (fun writer ->
                writer.WriteString("time", DateTimeOffset.UnixEpoch.AddMilliseconds(scan.Time + epoch).UtcDateTime)
                writer.WriteString("inputs", Display.Of scan.Inputs)
                match scan.Outputs with
                | ValueSome outputs -> writer.WriteString("outputs", Display.Of outputs)
                | ValueNone -> ())
        first :: List.map each scans |> List.map (fun text -> text + "\n") |> String.concat ""
