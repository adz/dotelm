/// Lets `{ model | count = 1 }` write into the old record, when nobody can see that one again. No program can tell, as
/// the new record has the old one's place and no name for the old one is left.
///
/// A value is new when it was just made, so that there is one address of it. It stays that until something keeps it: a
/// part of another value, a function value, or a function that is not known to let go of it. Reading a field keeps
/// nothing. A method that is given a new value gets a second version, in which that parameter is new at the start.
module internal DotElm.Compiler.Generate.InPlace

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat

let private isRecord kind =
    match kind with
    | Type.Record _ -> true
    | _ -> false

/// What a method does with its locals. `Passed` has those that go to a parameter of another method, and `Aliases` a new
/// name with the old one, the last one first.
type private Uses = { Updated: Set<Local>; Passed: (Local * struct (int * Local)) list; Aliases: (Local * Local) list }

let private usesOf (method: Method) =
    let mutable updated = Set.empty
    let mutable passed = []
    let mutable aliases = []
    method.Body
    |> iterate (fun code ->
        match code.Op with
        | Op.Update({ Op = Op.Local local }, _) -> updated <- updated.Add local
        | Op.Call(called, _, items) when not called.Imported ->
            for parameter, item in List.zip called.Parameters items do
                match item.Op with
                | Op.Local local when isRecord parameter.Type ->
                    passed <- (local, struct (called.Id, parameter.Local)) :: passed
                | _ -> ()
        | Op.Let(parameter, { Op = Op.Local local }, _) -> aliases <- (parameter.Local, local) :: aliases
        // every other form: it neither changes a record nor passes one on.
        | _ -> ())
    { Updated = updated; Passed = passed; Aliases = aliases }

/// The parameters that are updated where they are, or passed on to where they are, by the numbers of the methods.
let private worthReusing (methods: Method list) =
    let uses = [
        for method in methods do
            let records =
                method.Parameters |> List.filter (fun it -> isRecord it.Type) |> List.map _.Local |> Set.ofList
            if not records.IsEmpty then method.Id, records, usesOf method
    ]
    let rec spread (known: Map<int, Set<Local>>) =
        let isKnown struct (id, parameter) =
            match Map.tryFind id known with
            | Some worth -> worth.Contains parameter
            | None -> false
        let next =
            Map.ofList [
                for id, records, found in uses do
                    let passed = found.Passed |> List.filter (snd >> isKnown) |> List.map fst |> Set.ofList
                    let all =
                        (found.Updated + passed, found.Aliases)
                        ||> List.fold (fun all (name, old) -> if all.Contains name then all.Add old else all)
                    let worth = Set.intersect records all
                    if not worth.IsEmpty then id, worth
            ]
        if next = known then known else spread next
    spread Map.empty

/// A version of a method, and whether what it gives is new.
type private Version = { Method: Method; IsNew: bool }

/// What is new, and what something else around this code still needs.
type private Around = { New: Set<Local>; Later: Set<Local>; Method: Method }

let private captures (method: Method) =
    if method.Captures.IsEmpty then Set.empty else method.Captures |> List.map _.Local |> Set.ofList

let private mentions (code: Code) (found: Set<Local>) =
    let mutable found = found
    code
    |> iterate (fun code ->
        match code.Op with
        | Op.Local local -> found <- found.Add local
        | Op.Call(method, _, _)
        | Op.Closure(method, _)
        | Op.Value(method, _) -> found <- found + captures method
        // every other form: it names no local itself.
        | _ -> ())
    found

/// The same surroundings with other code that still has to run.
let private needing (others: Code list) around =
    if around.New.IsEmpty then around else { around with Later = List.foldBack mentions others around.Later }

type private Finder(methods: Method list, worth: Map<int, Set<Local>>) =
    let versions = Dictionary<struct (int * Set<Local>), Version>()
    let made = List<Method>()
    /// The bodies are changed when all is found, as other versions start from the old ones.
    let bodies = List<struct (Method * Code)>()
    let mutable last = (0, methods) ||> List.fold (fun most method -> max most method.Id)
    /// Locals that something may still have.
    let mutable kept: Set<Local> = Set.empty
    /// Parameters that a loop gives a value that is not new.
    let mutable lost: Set<Local> = Set.empty

    member _.Made = made
    member _.Bodies = bodies

    member this.Version(method: Method, ``new``: Set<Local>) : Version =
        let key = struct (method.Id, ``new``)
        match versions.TryGetValue key with
        | true, found -> found
        | _ ->
            let own =
                if ``new``.IsEmpty then
                    method
                else
                    last <- last + 1
                    Method(
                        last,
                        method.Home,
                        $"{method.Name}.{last}",
                        method.Owner,
                        method.Parameters,
                        method.Result,
                        Captures = method.Captures,
                        Keys = method.Keys,
                        Guarded = method.Guarded
                    )
            // A method that calls itself finds this while it is being made. Nothing is known then of what it gives.
            versions[key] <- { Method = own; IsNew = false }
            let around = kept, lost
            // Another version may be made of the method later, from the code as it was.
            let body, isNew = this.Settled(method, method.Body, ``new``)
            let found = { Method = own; IsNew = isNew }
            versions[key] <- found
            kept <- fst around
            lost <- snd around
            made.Add own
            bodies.Add(struct (own, body))
            found

    /// A parameter that gets an old value in one round of a loop is not new in any.
    member private this.Settled(method: Method, body: Code, ``new``: Set<Local>) : Code * bool =
        kept <- Set.empty
        lost <- Set.empty
        let found = this.Code({ New = ``new``; Later = Set.empty; Method = method }, body)
        if lost.IsEmpty then found else this.Settled(method, body, ``new`` - lost)

    /// The items of one expression. Their order is not relied on, so what one of them uses is needed by all others.
    member private this.Items(around: Around, items: Code list) : (Code * bool) list =
        items
        |> List.mapi (fun index item ->
            let around = if around.New.IsEmpty then around else needing (List.removeAt index items) around
            this.Code(around, item))

    /// One of these runs, so what one of them keeps is still new in the others.
    member private this.Branches(around: Around, bodies: Code list) : (Code * bool) list =
        let before = kept
        let mutable all = before
        let found =
            bodies
            |> List.map (fun body ->
                kept <- before
                let made = this.Code(around, body)
                all <- all + kept
                made)
        kept <- all
        found

    member private this.Update(around: Around, target: Code, fields: (string * Code) list) =
        let before = kept
        let item, isNew = this.Code(around, target)
        if isNew then kept <- before
        let changed = this.Items(needing [ target ] around, List.map snd fields) |> List.map fst
        let fields = (fields, changed) ||> List.map2 (fun (name, _) value -> name, value)
        let isKept =
            match target.Op with
            | Op.Local local -> kept.Contains local
            | _ -> false
        if isNew && not isKept then Op.Overwrite(item, fields) else Op.Update(item, fields)

    member private this.Call(around: Around, method: Method, given, items: Code list) =
        let held = captures method
        let made = this.Items({ around with Later = around.Later + held }, items)
        let codes = List.map fst made
        kept <- kept + held
        if method.Imported then
            Op.Call(method, given, codes), false
        else
            let worth = Map.tryFind method.Id worth |> Option.defaultValue Set.empty
            let ``new`` =
                List.zip method.Parameters made
                |> List.choose (fun (parameter, (_, isNew)) ->
                    if isNew && worth.Contains parameter.Local then Some parameter.Local else None)
                |> Set.ofList
            let chosen = this.Version(method, ``new``)
            Op.Call(chosen.Method, given, codes), chosen.IsNew

    /// The code with updates that write into the old record, and whether its value is new.
    member private this.Code(around: Around, code: Code) : Code * bool =
        let here (operation, isNew) = { code with Op = operation }, isNew
        let parts isNew form items = here (form (this.Items(around, items) |> List.map fst), isNew)
        match code.Op with
        | Op.Constant _ -> code, false
        | Op.Local local ->
            if around.New.Contains local && not (around.Later.Contains local || kept.Contains local) then
                code, true
            else
                kept <- kept.Add local
                code, false
        | Op.Part({ Op = Op.Local _ }, _) -> code, false
        | Op.Part(target, step) -> parts false (fun items -> Op.Part(items.Head, step)) [ target ]
        | Op.Value(method, _)
        | Op.Closure(method, _) ->
            kept <- kept + captures method
            code, false
        | Op.Call(method, given, items) -> here (this.Call(around, method, given, items))
        | Op.Again items ->
            let made = this.Items(around, items)
            for parameter, (_, isNew) in List.zip around.Method.Parameters made do
                if around.New.Contains parameter.Local && not isNew then lost <- lost.Add parameter.Local
            here (Op.Again(List.map fst made), true)
        | Op.External(view, types, items) -> parts false (fun items -> Op.External(view, types, items)) items
        | Op.Case(constructor, items) -> parts true (fun items -> Op.Case(constructor, items)) items
        | Op.Tuple items -> parts true Op.Tuple items
        | Op.List items -> parts true Op.List items
        | Op.Record fields ->
            parts true (List.map2 (fun (name, _) item -> name, item) fields >> Op.Record) (List.map snd fields)
        | Op.Update(target, fields) -> here (this.Update(around, target, fields), true)
        | Op.Overwrite _ -> code, true
        | Op.Change _
        | Op.Shared _
        | Op.SharedIf _
        | Op.Sharing _
        | Op.Reuse _ -> invalidOp "a program with marks is not looked at again"
        | Op.Apply(head, items) -> parts false (fun items -> Op.Apply(items.Head, items.Tail)) (head :: items)
        | Op.Negate item -> parts false (fun items -> Op.Negate items.Head) [ item ]
        | Op.If(condition, yes, no) ->
            let test, _ = this.Code(needing [ yes; no ] around, condition)
            let branches = this.Branches(around, [ yes; no ])
            here (Op.If(test, fst branches[0], fst branches[1]), List.forall snd branches)
        | Op.Let(parameter, value, body) ->
            let item, isNew = this.Code(needing [ body ] around, value)
            let inside =
                if isNew && isRecord parameter.Type then
                    { around with New = around.New.Add parameter.Local }
                else
                    around
            let made, isNew = this.Code(inside, body)
            here (Op.Let(parameter, item, made), isNew)
        | Op.Match(subject, tree, branches) ->
            let bodies = List.map snd branches
            let item, _ = this.Code(needing bodies around, subject)
            let made = this.Branches(around, bodies)
            let branches = (branches, made) ||> List.map2 (fun (parameters, _) (body, _) -> parameters, body)
            here (Op.Match(item, tree, branches), List.forall snd made)

/// The program with more methods, after those that it had.
let run (program: Program) : Program =
    let own = program.Methods |> List.filter (fun method -> not method.Imported)
    let worth = worthReusing own
    if worth.IsEmpty then
        program
    else
        let finder = Finder(own, worth)
        for method in own do
            finder.Version(method, Set.empty) |> ignore
        for struct (method, body) in finder.Bodies do
            method.Body <- body
        let known = program.Methods |> List.map _.Id |> Set.ofList
        let more = finder.Made |> Seq.filter (fun method -> not (known.Contains method.Id)) |> List.ofSeq
        { program with Methods = program.Methods @ List.sortBy _.Id more }
