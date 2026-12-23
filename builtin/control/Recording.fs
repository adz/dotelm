namespace DotElm.Control

open System.Collections.Generic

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
    let parts = Queue<Part<'I, 'S, 'O>>()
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
