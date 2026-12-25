/// Leaves out work whose result nobody needs. Elm code has no effects, so nothing else can tell, but a crash in such
/// work does not happen any more. So this is for finished programs only: tests and checks have to find that crash.
///
/// What goes: a name that is not used with its value, a value that is only taken apart for parts that are not used, a
/// parameter that is not used with what its callers give for it, and the methods that nothing reaches after that.
/// `Debug.log` stays, as showing something is what it is for.
module internal DotElm.Compiler.Generate.Needed

open System.Collections.Generic
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat

let private isLog view = view = "Elm.Kernel.Debug.log"

let private calledBy (code: Code) =
    match code.Op with
    | Op.Call(method, _, _)
    | Op.Value(method, _)
    | Op.Closure(method, _) -> Some method
    // every other form: it refers to no method itself.
    | _ -> None

let private exists test (code: Code) =
    let mutable found = false
    code |> iterate (fun code -> found <- found || test code)
    found

let private callersOf (methods: Method list) =
    let callers = Dictionary<int, HashSet<Method>>()
    for method in methods do
        method.Body
        |> iterate (fun code ->
            match calledBy code with
            | None -> ()
            | Some called ->
                if not (callers.ContainsKey called.Id) then callers[called.Id] <- HashSet HashIdentity.Reference
                callers[called.Id].Add method |> ignore)
    fun (method: Method) ->
        match callers.TryGetValue method.Id with
        | true, found -> List.ofSeq found
        | _ -> []

/// The methods that may get to a `Debug.log`.
let private loggingIn (methods: Method list) callersOf =
    let logging = HashSet<int>()
    let isLogging (code: Code) =
        match code.Op with
        | Op.External(view, _, _) -> isLog view
        // every other form: it logs only through a method that it calls.
        | _ -> false
    let rec add (method: Method) = if logging.Add method.Id then List.iter add (callersOf method)
    methods |> List.filter (fun method -> exists isLogging method.Body) |> List.iter add
    logging

/// `whole` has the methods that are called by others than calls, which give all arguments.
type private Finder(logging: HashSet<int>, whole: HashSet<int>) =
    let spare = Dictionary<int, HashSet<Local>>()

    let spareOf (method: Method) =
        match spare.TryGetValue method.Id with
        | true, found -> found
        | _ -> HashSet()

    let logs code =
        logging.Count > 0
        && code
           |> exists (fun code ->
               match code.Op with
               | Op.External(view, _, _) -> isLog view
               // every other form: it logs only through a method that it calls.
               | _ -> calledBy code |> Option.exists (fun method -> logging.Contains method.Id))

    let given (method: Method) items =
        let spare = spareOf method
        if spare.Count = 0 then
            items
        else
            List.zip method.Parameters items
            |> List.filter (fun (parameter, _) -> not (spare.Contains parameter.Local))
            |> List.map snd

    /// A subject is looked at to choose a branch, or for a part that the branch uses.
    let isNeeded (used: HashSet<Local>) subject tree (branches: (Parameter list * Code) list) =
        match tree, branches with
        | Tree.Leaf _, [ parameters, _ ] ->
            parameters |> List.exists (fun parameter -> used.Contains parameter.Local) || logs subject
        | _ -> true

    let isUsed (used: HashSet<Local>) (parameter: Parameter) value = used.Contains parameter.Local || logs value

    /// Adds the locals that the value of this code needs.
    let rec needs (method: Method) (used: HashSet<Local>) (code: Code) =
        let all = List.iter (needs method used)
        let hold (called: Method) =
            let spare = spareOf called
            for capture in called.Captures do
                if not (spare.Contains capture.Local) then used.Add capture.Local |> ignore
        match code.Op with
        | Op.Local local -> used.Add local |> ignore
        | Op.Let(parameter, value, body) ->
            needs method used body
            if isUsed used parameter value then needs method used value
        | Op.Match(subject, tree, branches) ->
            all (List.map snd branches)
            if isNeeded used subject tree branches then needs method used subject
        | Op.Call(called, _, items) ->
            hold called
            all (given called items)
        | Op.Value(called, _)
        | Op.Closure(called, _) -> hold called
        | Op.Again items ->
            for parameter, item in given method (List.zip method.Parameters items) do
                match item.Op with
                // What a round only hands to the next one is not used by that.
                | Op.Local local when local = parameter.Local -> ()
                // every other form: the next round may need it.
                | _ -> needs method used item
        | Op.Constant _ -> ()
        | Op.External(_, _, items)
        | Op.Case(_, items)
        | Op.Tuple items
        | Op.List items -> all items
        | Op.Record fields -> all (List.map snd fields)
        | Op.Update(target, fields)
        | Op.Overwrite(target, fields) -> all (target :: List.map snd fields)
        | Op.Part(target, _)
        | Op.Negate target -> needs method used target
        | Op.Apply(head, items) -> all (head :: items)
        | Op.If(condition, yes, no) -> all [ condition; yes; no ]
        | Op.Change _
        | Op.Shared _
        | Op.SharedIf _
        | Op.Sharing _
        | Op.Reuse _ -> invalidOp "marks come later"

    let usedIn (method: Method) =
        let used = HashSet<Local>()
        needs method used method.Body
        used

    let rec without (method: Method) used (code: Code) : Code =
        let inside = without method used
        let all = List.map inside
        let fields items = items |> List.map (fun (name, value) -> name, inside value)
        let same operation = { code with Op = operation }
        match code.Op with
        | Op.Let(parameter, value, body) ->
            if isUsed used parameter value then same (Op.Let(parameter, inside value, inside body)) else inside body
        | Op.Match(subject, tree, ([ _, body ] as branches)) when not (isNeeded used subject tree branches) ->
            inside body
        | Op.Match(subject, tree, branches) -> same (Op.Match(inside subject, tree, fields branches))
        | Op.Call(called, types, items) -> same (Op.Call(called, types, all (given called items)))
        | Op.Again items -> same (Op.Again(all (given method items)))
        | Op.External(view, types, items) -> same (Op.External(view, types, all items))
        | Op.Case(constructor, items) -> same (Op.Case(constructor, all items))
        | Op.Tuple items -> same (Op.Tuple(all items))
        | Op.List items -> same (Op.List(all items))
        | Op.Record items -> same (Op.Record(fields items))
        | Op.Update(target, items) -> same (Op.Update(inside target, fields items))
        | Op.Overwrite(target, items) -> same (Op.Overwrite(inside target, fields items))
        | Op.Part(target, step) -> same (Op.Part(inside target, step))
        | Op.Apply(head, items) -> same (Op.Apply(inside head, all items))
        | Op.Negate item -> same (Op.Negate(inside item))
        | Op.If(condition, yes, no) -> same (Op.If(inside condition, inside yes, inside no))
        | Op.Change _
        | Op.Shared _
        | Op.SharedIf _
        | Op.Sharing _
        | Op.Reuse _ -> invalidOp "marks come later"
        | Op.Constant _
        | Op.Local _
        | Op.Value _
        | Op.Closure _ -> code

    /// Whether the method turns out to need less than before.
    member _.Look(method: Method) =
        let used = usedIn method
        let unused = List.filter (fun (parameter: Parameter) -> not (used.Contains parameter.Local))
        let parameters =
            // What is given for a parameter may log.
            if whole.Contains method.Id || logging.Count > 0 then [] else unused method.Parameters
        let parameters =
            match parameters with
            // Without any parameter it would be a value.
            | _ :: rest when parameters.Length = method.Parameters.Length -> rest
            | _ -> parameters
        let found = unused method.Captures @ parameters |> List.map _.Local |> HashSet
        let isLess = found.Count > (spareOf method).Count
        if isLess then spare[method.Id] <- found
        isLess

    /// The bodies first, as they are made from the parameters that all methods had.
    member _.Change(methods: Method list) =
        let bodies = methods |> List.map (fun method -> without method (usedIn method) method.Body)
        for method, body in List.zip methods bodies do
            let spare = spareOf method
            let kept = List.filter (fun (parameter: Parameter) -> not (spare.Contains parameter.Local))
            method.Body <- body
            method.Captures <- kept method.Captures
            method.Parameters <- kept method.Parameters

let private reached (starts: Method list) =
    let found = HashSet<int>()
    let waiting = Stack<Method>(starts)
    while waiting.Count > 0 do
        let method = waiting.Pop()
        if found.Add method.Id then method.Body |> iterate (calledBy >> Option.iter waiting.Push)
    found

/// The program without that work. Other code can call what `isRoot` says, so those keep all their parameters.
let run isRoot (program: Program) : Program =
    let own = program.Methods
    let listings = program.Contents |> Map.toList |> List.map snd
    let roots = listings @ List.filter isRoot own
    let whole = roots |> List.map _.Id |> HashSet
    for method in own do
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Closure(called, _) -> whole.Add called.Id |> ignore
            // every other form: it makes no function value of a method.
            | _ -> ())
    let callersOf = callersOf own
    let finder = Finder(loggingIn own callersOf, whole)
    let waiting = Queue<Method>(own)
    while waiting.Count > 0 do
        let method = waiting.Dequeue()
        if finder.Look method then List.iter waiting.Enqueue (method :: callersOf method)
    finder.Change own
    let reached = reached roots
    let isLeft (method: Method) = reached.Contains method.Id
    { program with Methods = List.filter isLeft program.Methods; Values = List.filter isLeft program.Values }
