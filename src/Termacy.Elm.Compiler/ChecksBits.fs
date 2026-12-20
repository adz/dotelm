/// Reduced ordered Boolean diagrams: 0 and 1 are terminals; every other node chooses a bit.
module internal Termacy.Elm.Compiler.ChecksBits

open System
open System.Collections.Generic

exception Limit

type Diagram(maximum: int, expired: unit -> bool) =
    let nodes = ResizeArray<struct (int * int * int)>()
    let unique = Dictionary<struct (int * int * int), int>()
    let memo = Dictionary<struct (int * int * int), int>()
    // Memoized decisions may outnumber nodes, but must stay within the same memory budget.
    let maximumDecisions = maximum * 4
    do
        nodes.Add(struct (Int32.MaxValue, 0, 0))
        nodes.Add(struct (Int32.MaxValue, 1, 1))
    let make variable low high =
        if low = high then
            low
        else
            let key = struct (variable, low, high)
            match unique.TryGetValue key with
            | true, found -> found
            | _ ->
                if nodes.Count >= maximum || (nodes.Count % 256 = 0 && expired ()) then raise Limit
                let found = nodes.Count
                nodes.Add key
                unique[key] <- found
                found
    let rec choose condition yes no =
        if condition = 1 || yes = no then
            yes
        elif condition = 0 then
            no
        elif yes = 1 && no = 0 then
            condition
        else
            let key = struct (condition, yes, no)
            match memo.TryGetValue key with
            | true, found -> found
            | _ ->
                if memo.Count >= maximumDecisions || (memo.Count % 1024 = 0 && expired ()) then raise Limit
                let variable node = let struct (v, _, _) = nodes[node] in v
                let first = min (variable condition) (min (variable yes) (variable no))
                let split high node =
                    let struct (v, low, upper) = nodes[node]
                    if v = first then (if high then upper else low) else node
                let low = choose (split false condition) (split false yes) (split false no)
                let high = choose (split true condition) (split true yes) (split true no)
                let found = make first low high
                memo[key] <- found
                found
    member _.MaximumNodes = maximum
    member _.MaximumDecisions = maximumDecisions
    member _.Variable index = make index 0 1
    member _.If(condition, yes, no) = choose condition yes no
    member _.Not value = choose value 0 1
    member _.And(a, b) = choose a b 0
    member _.Or(a, b) = choose a 1 b
    member _.Xor(a, b) = choose a (choose b 0 1) b
    member _.Model root =
        let values = Dictionary<int, bool>()
        let rec walk node =
            if node > 1 then
                let struct (variable, low, high) = nodes[node]
                let take = low = 0
                values[variable] <- take
                walk (if take then high else low)
        if root = 0 then
            None
        else
            walk root
            Some values

let constant (number: int64) = Array.init 64 (fun bit -> int ((uint64 number >>> bit) &&& 1UL))
let equal (d: Diagram) (a: int array) (b: int array) =
    Array.fold2 (fun answer a b -> d.And(answer, d.Not(d.Xor(a, b)))) 1 a b
let less (d: Diagram) (a: int array) (b: int array) =
    let mutable answer = 0
    for bit in 0..62 do
        answer <- d.If(d.Xor(a[bit], b[bit]), b[bit], answer)
    d.If(d.Xor(a[63], b[63]), a[63], answer)

/// Carries are exact modulo 2^64; the sign test separately preserves checked arithmetic.
let add (d: Diagram) subtract (a: int array) (b: int array) =
    let mutable carry = if subtract then 1 else 0
    let value = Array.zeroCreate 64
    for bit in 0..63 do
        let right = if subtract then d.Not b[bit] else b[bit]
        let different = d.Xor(a[bit], right)
        value[bit] <- d.Xor(different, carry)
        carry <- d.Or(d.And(a[bit], right), d.And(different, carry))
    let signs = d.Xor(a[63], b[63])
    let overflow = d.And((if subtract then signs else d.Not signs), d.Xor(a[63], value[63]))
    value, d.Not overflow

let multiply (d: Diagram) (a: int array) (b: int array) =
    let extend (bits: int array) = Array.init 128 (fun bit -> bits[min bit 63])
    let a, b = extend a, extend b
    let mutable product = Array.zeroCreate 128
    for shift in 0..127 do
        if b[shift] <> 0 then
            let mutable carry = 0
            product <-
                Array.init 128 (fun bit ->
                    let term = if bit < shift then 0 else d.And(a[bit - shift], b[shift])
                    let different = d.Xor(product[bit], term)
                    let sum = d.Xor(different, carry)
                    carry <- d.Or(d.And(product[bit], term), d.And(different, carry))
                    sum)
    let safe = product[64..] |> Array.fold (fun safe bit -> d.And(safe, d.Not(d.Xor(bit, product[63])))) 1
    product[..63], safe
