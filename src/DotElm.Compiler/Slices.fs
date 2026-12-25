/// The part of a program that a change can reach, so that judging a small change does not take the whole program.
module internal DotElm.Compiler.Slices

open System.Collections.Generic
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// What a program is before any change, and who uses whom in it.
type Whole = {
    Modules: Map<ModuleId, Module>
    /// The modules that can change. All others are kept as they are.
    Own: Set<ModuleId>
    Definitions: Map<GlobalName, Definition>
    /// The functions that name this one, in their code or in their conditions.
    UsedBy: Dictionary<GlobalName, List<GlobalName>>
}

let private conditionUses (owner: Module) =
    owner.Conditions
    |> List.map (fun condition -> condition.Function, fst (Functions.usedIn condition.Predicate))
    |> List.groupBy fst
    |> List.map (fun (name, uses) -> name, List.collect snd uses)

let whole own (modules: Map<ModuleId, Module>) : Whole =
    let usedBy = Dictionary<GlobalName, List<GlobalName>>()
    let add name used =
        match usedBy.TryGetValue used with
        | true, names -> names.Add name
        | _ -> usedBy[used] <- List [ name ]
    let definitions = [
        for owner in modules.Values do
            for definition in Definitions.ofModule owner do
                (Functions.facts definition).Uses |> List.iter (add definition.Name)
                definition.Name, definition
            for name, uses in conditionUses owner do
                uses |> List.iter (add name)
    ]
    { Modules = modules; Own = own; Definitions = Map.ofList definitions; UsedBy = usedBy }

let private closure (next: GlobalName -> GlobalName seq) (roots: GlobalName seq) =
    let seen, waiting = HashSet<GlobalName>(), Stack<GlobalName> roots
    while waiting.Count > 0 do
        let name = waiting.Pop()
        if seen.Add name then Seq.iter waiting.Push (next name)
    seen

let private own (definition: Definition) = (Functions.facts definition).Own

/// The functions that a module has another version of, or none when more than functions and their conditions changed.
let private changedIn (before: Module) (after: Module) : GlobalName list option =
    let first, second = Definitions.ofModule before, Definitions.ofModule after
    let words (owner: Module) =
        owner.Conditions
        |> List.map (fun it -> struct (it.Function, it.Kind, it.Number), Fingerprints.ofExpression it.Predicate)
        |> Map.ofList
    let rules (owner: Module) = owner.Invariants |> List.map (fun rule -> rule.Target, own rule.Definition)
    let earlier = first |> List.map (fun definition -> definition.Name, own definition) |> Map.ofList
    let isSame =
        before.Types = after.Types
        && before.Exports = after.Exports
        && before.Externals = after.Externals
        && rules before = rules after
        && first.Length = second.Length
        && second |> List.forall (fun definition -> earlier.ContainsKey definition.Name)
    if not isSame then
        None
    else
        let said, says = words before, words after
        let others =
            Seq.append said.Keys says.Keys
            |> Seq.filter (fun key -> Map.tryFind key said <> Map.tryFind key says)
            |> Seq.map (fun struct (name, _, _) -> name)
        second
        |> List.filter (fun definition -> earlier[definition.Name] <> own definition)
        |> List.map _.Name
        |> Seq.append others
        |> Seq.distinct
        |> List.ofSeq
        |> Some

/// The functions with a condition that has another place than before.
let private movedIn (before: Module) (after: Module) =
    let places (owner: Module) =
        owner.Conditions |> List.map (fun it -> it.Function, it.Kind, it.Number, it.Range) |> Set.ofList
    Set.difference (places after) (places before) |> Seq.map (fun (name, _, _, _) -> name) |> Seq.distinct |> List.ofSeq

/// The named types that values of these types are made of.
let private typesIn (types: Map<GlobalName, TypeDefinition>) (kinds: Type seq) =
    let seen = HashSet<GlobalName>()
    let rec visit kind =
        match kind with
        | Type.Named(name, given) ->
            List.iter visit given
            if seen.Add name then
                match Map.tryFind name types with
                | Some definition -> definition.Cases |> List.iter (snd >> List.iter visit)
                | None -> ()
        | Type.Function(argument, result) ->
            visit argument
            visit result
        | Type.Tuple items -> List.iter visit items
        | Type.Record(fields, _) -> fields.Values |> Seq.iter visit
        | Type.Unit
        | Type.Variable _
        | Type.Poison _ -> ()
    Seq.iter visit kinds
    seen

let private only (keep: HashSet<GlobalName>) (whole: Whole) (modules: Map<ModuleId, Module>) =
    modules
    |> Map.map (fun id owner ->
        if not (whole.Own.Contains id) then
            owner
        else
            {
                owner with
                    Conditions = owner.Conditions |> List.filter (fun condition -> keep.Contains condition.Function)
                    Definitions =
                        owner.Definitions
                        |> List.choose (fun (recursive, members) ->
                            match members |> List.filter (fun definition -> keep.Contains definition.Name) with
                            | [] -> None
                            | members -> Some(recursive, members))
            })

/// Values of a type can be made by the exposed functions of its module that give one.
let private makersIn (own: Set<ModuleId>) (modules: Map<ModuleId, Module>) = [
    for id in own do
        for definition in Definitions.ofModule modules[id] do
            match snd (Arrows.split definition.Body.Type) with
            | Type.Named(kind, _) when kind.Module = id ->
                if modules[id].Exports.Contains definition.Name.Name then kind, definition.Name
            | _ -> ()
]

/// The functions that a change needs to be judged, or none when that takes the whole program. With `isWordForWord`
/// that goes for what an answer says too: it names lines of its own module, and of conditions in others.
let private needed (whole: Whole) (after: Map<ModuleId, Module>) isWordForWord : HashSet<GlobalName> option =
    let touched =
        whole.Own |> List.ofSeq |> List.filter (fun id -> not (obj.ReferenceEquals(whole.Modules[id], after[id])))
    let changed = touched |> List.map (fun id -> changedIn whole.Modules[id] after[id])
    if List.exists Option.isNone changed then
        None
    else
        let changed = changed |> List.collect Option.get
        let moved, others =
            if isWordForWord then
                touched |> List.collect (fun id -> movedIn whole.Modules[id] after[id]),
                touched |> List.collect (fun id -> Definitions.ofModule after[id] |> List.map _.Name)
            else
                [], []
        let usedBy name : GlobalName seq =
            match whole.UsedBy.TryGetValue name with
            | true, names -> names
            | _ -> Seq.empty
        let affected = closure usedBy (changed @ moved)
        let rules = [
            for owner in after.Values do
                yield! owner.Invariants |> List.map _.Definition
        ]
        let definitions =
            (whole.Definitions, touched)
            ||> List.fold (fun known id ->
                (known, Definitions.ofModule after[id])
                ||> List.fold (fun known definition -> known.Add(definition.Name, definition)))
        let conditions = after.Values |> Seq.collect conditionUses |> Map.ofSeq
        let uses name : GlobalName seq =
            match Map.tryFind name definitions with
            | Some definition ->
                Map.tryFind name conditions |> Option.defaultValue [] |> Seq.append (Functions.facts definition).Uses
            | None -> Seq.empty
        let rulesUse = rules |> List.collect (fun rule -> fst (Functions.usedIn rule.Body))
        if (closure uses rulesUse).Overlaps changed then
            None
        else
            let types =
                after.Values
                |> Seq.collect _.Types
                |> Seq.map (fun definition -> definition.Name, definition)
                |> Map.ofSeq
            let makers = makersIn whole.Own after
            let rec grow (kept: HashSet<GlobalName>) =
                let kinds =
                    kept
                    |> Seq.choose (fun name -> Map.tryFind name definitions)
                    |> Seq.map _.Body.Type
                    |> typesIn types
                let more = makers |> List.filter (fun (kind, maker) -> kinds.Contains kind && not (kept.Contains maker))
                if more.IsEmpty then kept else grow (closure uses (Seq.append kept (List.map snd more)))
            affected |> Seq.append others |> Seq.append rulesUse |> closure uses |> grow |> Some

/// The program before and after a change, both with only the functions whose rules the change can touch and all that
/// those need. The whole program, when the change is of another kind.
let around (whole: Whole) (after: Map<ModuleId, Module>) : Map<ModuleId, Module> * Map<ModuleId, Module> =
    match needed whole after false with
    | Some keep -> only keep whole whole.Modules, only keep whole after
    | None -> whole.Modules, after

/// What has to be judged again after an edit, so that every other answer still holds word for word, and the functions
/// in it. That is all of a changed module, as places in it may have moved. None, when it takes the whole program, as
/// when a file came or went.
let again (whole: Whole) (after: Map<ModuleId, Module>) : (Map<ModuleId, Module> * HashSet<GlobalName>) option =
    let isSameFiles = Seq.forall2 (=) whole.Modules.Keys after.Keys && whole.Modules.Count = after.Count
    if isSameFiles then needed whole after true |> Option.map (fun keep -> only keep whole after, keep) else None
