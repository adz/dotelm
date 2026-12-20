/// Dependency order over nodes numbered from zero. Uses no recursion, because a module can hold one very long chain.
module internal Termacy.Elm.Compiler.Checking.Graph

open System.Collections.Generic

/// Groups of nodes that depend on one another, each after every group it depends on. Nodes in a group are in number order.
let components (count: int) (dependencies: int -> int list) : int list list =
    let index = Array.create count -1
    let low = Array.zeroCreate<int> count
    let onPath = Array.create count false
    let path = Stack<int>()
    let found = ResizeArray<int list>()
    let work = Stack<struct (int * int list)>()
    let mutable next = 0

    let enter node =
        index[node] <- next
        low[node] <- next
        next <- next + 1
        path.Push node
        onPath[node] <- true
        work.Push(struct (node, dependencies node))

    for root in 0 .. count - 1 do
        if index[root] < 0 then
            enter root

        while work.Count > 0 do
            let struct (node, remaining) = work.Pop()

            match remaining with
            | target :: rest ->
                work.Push(struct (node, rest))

                if index[target] < 0 then
                    enter target
                elif onPath[target] then
                    low[node] <- min low[node] index[target]
            | [] ->
                if low[node] = index[node] then
                    let members = ResizeArray<int>()
                    let mutable more = true

                    while more do
                        let item = path.Pop()
                        onPath[item] <- false
                        members.Add item
                        more <- item <> node

                    found.Add(members |> Seq.sort |> Seq.toList)

                if work.Count > 0 then
                    let struct (parent, _) = work.Peek()
                    low[parent] <- min low[parent] low[node]

    List.ofSeq found

/// The shortest way from a node back to itself, with the node at both ends.
let shortestCycle start (dependencies: int -> int list) : int list option =
    let previous = Dictionary<int, int>()
    let queue = Queue<int>([ start ])
    let mutable last = None

    while last.IsNone && queue.Count > 0 do
        let node = queue.Dequeue()

        for target in dependencies node do
            if last.IsNone then
                if target = start then
                    last <- Some node
                elif previous.TryAdd(target, node) then
                    queue.Enqueue target

    last
    |> Option.map (fun node ->
        let rec back node taken =
            if node = start then
                start :: taken
            else
                back previous[node] (node :: taken)

        back node [ start ])
