/// Functions for PurityTests. A name says what is expected: pure, impure or, for the others, not known.
module DotElm.Tests.PuritySamples

open System

type Marker = class end

type Shape =
    | Circle of radius: float
    | Square of side: float

type Order = { Id: int; Lines: (string * int) list }
type Task = { Run: unit -> int64 }

let started = DateTime.UtcNow
let greeting = "Hello, " + String('!', 2)
let mutable count = 0

let greet name = greeting + name
let sinceStart () = started.Ticks
let readCount () = count
let inRecord () = { Run = fun () -> DateTime.UtcNow.Ticks }
let inOption offset = Some(fun () -> DateTime.UtcNow.Ticks + offset)
let inList () = [
    fun () -> DateTime.UtcNow.Ticks
]
let inSequence () = seq { DateTime.UtcNow.Ticks }
let inAsync () = async { return DateTime.UtcNow.Ticks }

let countingFunction () =
    let sum = ref 0
    fun (number: int) ->
        sum.Value <- sum.Value + number
        sum.Value

let pureArea shape =
    match shape with
    | Circle radius -> Math.PI * radius * radius
    | Square side -> side * side

let pureChange order = { order with Id = order.Id + 1 }
let pureInOption offset = Some(fun number -> number + offset + 1)

let rec pureFactorial number = if number < 2 then 1 else number * pureFactorial (number - 1)

let impureCount () =
    count <- count + 1
    count

let impureLog (text: string) =
    Console.WriteLine text
    text
