/// Unification for one inference call. An arena is never shared, kept or returned: results leave through `freeze`.
module internal DotElm.Compiler.Checking.Solve

[<RequireQualifiedAccess>]
type Rigidity =
    | Flexible
    | Rigid
[<RequireQualifiedAccess>]
type FailureKind =
    | Mismatch of Type * Type
    | Infinite of int * Type
type Failure = { Kind: FailureKind; Variables: Map<int, TypeVariable> }
type Generalisation = { Scheme: Scheme; Parameters: Type list }

/// `Link` is set once the variable stands for something else; the other fields then no longer matter.
[<Struct>]
type private Cell = {
    Link: Type voption
    Level: int
    Rank: int
    Constraint: Constraint
    RecordOnly: bool
    Rigidity: Rigidity
}

/// Cells are replaced, never changed, so undoing a write is putting the old one back.
type Arena = private {
    Cells: ResizeArray<Cell>
    Trail: ResizeArray<struct (int * Cell)>
    /// How many checkpoints a caller may still go back to. Without any, only one attempt ever needs undoing.
    mutable Held: int
}
type Mark = private { Allocated: int; Written: int }

let create () = { Cells = ResizeArray(); Trail = ResizeArray(); Held = 0 }

let private write id cell arena =
    arena.Trail.Add(struct (id, arena.Cells[id]))
    arena.Cells[id] <- cell

let fresh level constraint' recordOnly rigidity arena =
    arena.Cells.Add {
        Link = ValueNone
        Level = level
        Rank = 0
        Constraint = constraint'
        RecordOnly = recordOnly
        Rigidity = rigidity
    }
    Type.Variable(arena.Cells.Count - 1)

let private here arena = { Allocated = arena.Cells.Count; Written = arena.Trail.Count }

let private undo mark arena =
    for index in arena.Trail.Count - 1 .. -1 .. mark.Written do
        let struct (id, cell) = arena.Trail[index]
        arena.Cells[id] <- cell
    arena.Trail.RemoveRange(mark.Written, arena.Trail.Count - mark.Written)
    arena.Cells.RemoveRange(mark.Allocated, arena.Cells.Count - mark.Allocated)

let checkpoint arena =
    arena.Held <- arena.Held + 1
    here arena

let rollback mark arena =
    arena.Held <- arena.Held - 1
    undo mark arena

/// What the type is known to be at its root. A record with only a remainder is that remainder.
let rec private resolve arena kind : Type =
    match kind with
    | Type.Variable id ->
        match arena.Cells[id].Link with
        | ValueSome target -> resolve arena target
        | ValueNone -> kind
    | Type.Record(fields, Some tail) when fields.IsEmpty -> resolve arena (Type.Variable tail)
    | _ -> kind

[<RequireQualifiedAccess>]
type private Tail =
    | Closed
    | Open of int
    | Broken of DiagnosticId list

/// Every known field, and what follows them. A field nearer the outside hides one of the same name further in.
let private flatten arena fields tail =
    let rec go fields tail =
        match tail with
        | None -> fields, Tail.Closed
        | Some id ->
            match resolve arena (Type.Variable id) with
            | Type.Variable id -> fields, Tail.Open id
            | Type.Record(inner, next) -> go (Map.fold (fun all name kind -> Map.add name kind all) inner fields) next
            | Type.Poison origins -> fields, Tail.Broken origins
            | _ -> invalidOp "a record's remainder became something that is no record"
    go fields tail

let rec freeze kind arena =
    match resolve arena kind with
    | Type.Named(name, arguments) -> Type.Named(name, arguments |> List.map (fun item -> freeze item arena))
    | Type.Function(argument, result) -> Type.Function(freeze argument arena, freeze result arena)
    | Type.Tuple items -> Type.Tuple(items |> List.map (fun item -> freeze item arena))
    | Type.Record(fields, tail) ->
        let fields, tail = flatten arena fields tail
        let frozen = fields |> Map.map (fun _ item -> freeze item arena)
        match tail with
        | Tail.Closed -> Type.Record(frozen, None)
        | Tail.Open id -> Type.Record(frozen, Some id)
        | Tail.Broken origins -> Type.Poison origins
    | Type.Variable _
    | Type.Unit
    | Type.Poison _ as settled -> settled

/// Freezes types once nothing more will be learned. Whatever shares a variable then shares one copy of its type.
let finish arena : Type -> Type =
    let known = Array.zeroCreate<Type voption> arena.Cells.Count
    let rec go kind =
        match kind with
        | Type.Variable id ->
            match known[id] with
            | ValueSome settled -> settled
            | ValueNone ->
                let settled =
                    match arena.Cells[id].Link with
                    | ValueSome target -> go target
                    | ValueNone -> kind
                known[id] <- ValueSome settled
                settled
        | Type.Named(_, [])
        | Type.Unit
        | Type.Poison _ -> kind
        | Type.Named(name, arguments) -> Type.Named(name, List.map go arguments)
        | Type.Function(argument, result) -> Type.Function(go argument, go result)
        | Type.Tuple items -> Type.Tuple(List.map go items)
        | Type.Record _ ->
            match resolve arena kind with
            | Type.Record(fields, tail) ->
                match flatten arena fields tail with
                | _, Tail.Broken origins -> Type.Poison origins
                | fields, Tail.Closed -> Type.Record(Map.map (fun _ item -> go item) fields, None)
                | fields, Tail.Open id -> Type.Record(Map.map (fun _ item -> go item) fields, Some id)
            | other -> go other
    go

/// The outermost part of a type, followed through what is known so far.
let root kind arena = resolve arena kind

[<RequireQualifiedAccess>]
type Rest =
    | None
    | Extendable
    | Fixed
    | Broken

/// The fields a record is known to have so far, and whether it could still turn out to have others.
let record fields tail arena =
    match flatten arena fields tail with
    | known, Tail.Closed -> known, Rest.None
    | known, Tail.Broken _ -> known, Rest.Broken
    | known, Tail.Open id -> known, (if arena.Cells[id].Rigidity = Rigidity.Rigid then Rest.Fixed else Rest.Extendable)

let private describe id (cell: Cell) : TypeVariable = {
    Id = id
    Constraint = cell.Constraint
    RecordOnly = cell.RecordOnly
}

let variables arena : System.Collections.Generic.IReadOnlyDictionary<int, TypeVariable> =
    let found = System.Collections.Generic.Dictionary<int, TypeVariable>()
    for id in 0 .. arena.Cells.Count - 1 do
        if arena.Cells[id].Link.IsNone then found[id] <- describe id arena.Cells[id]
    found

/// The variables of a frozen type in the order a reader meets them.
let private variablesOf frozen =
    let seen = System.Collections.Generic.HashSet<int>()
    let found = ResizeArray<int>()
    let add id = if seen.Add id then found.Add id
    let rec go kind =
        match kind with
        | Type.Variable id -> add id
        | Type.Named(_, items)
        | Type.Tuple items -> List.iter go items
        | Type.Function(argument, result) ->
            go argument
            go result
        | Type.Record(fields, tail) ->
            Option.iter add tail
            for KeyValue(_, item) in fields do
                go item
        | Type.Unit
        | Type.Poison _ -> ()
    List.iter go frozen
    List.ofSeq found

let private failure kind shown arena = {
    Kind = kind
    Variables = variablesOf shown |> List.map (fun id -> id, describe id arena.Cells[id]) |> Map.ofList
}

/// The constraint that means both, if anything could satisfy it.
let private meet left right =
    match left, right with
    | Constraint.Any, other
    | other, Constraint.Any -> Some other
    | same, other when same = other -> Some same
    | (Constraint.Number, Constraint.Comparable)
    | (Constraint.Comparable, Constraint.Number) -> Some Constraint.Number
    | Constraint.Number, _
    | _, Constraint.Number -> None
    // Any two of comparable, appendable and compappend that differ.
    | _ -> Some Constraint.CompAppend

[<RequireQualifiedAccess>]
type private Outcome =
    | Agreed
    | Clash
    | Loop of int * Type

let private both first second =
    match first with
    | Outcome.Agreed -> second ()
    | failed -> failed

let rec private all step items =
    match items with
    | [] -> Outcome.Agreed
    | item :: rest -> both (step item) (fun () -> all step rest)

let private clashUnless condition = if condition then Outcome.Agreed else Outcome.Clash

/// Requires that a type satisfies a constraint, passing it on to the parts it depends on.
let rec private constrain needed kind arena =
    if needed = Constraint.Any then
        Outcome.Agreed
    else
        match resolve arena kind with
        | Type.Poison _ -> Outcome.Agreed
        | Type.Variable id ->
            let cell = arena.Cells[id]
            match meet cell.Constraint needed with
            | Some met when met = cell.Constraint -> Outcome.Agreed
            | Some met when cell.Rigidity = Rigidity.Flexible && not cell.RecordOnly ->
                write id { cell with Constraint = met } arena
                Outcome.Agreed
            | _ -> Outcome.Clash
        | Type.Named(name, arguments) ->
            match TypeText.primitive name, needed, arguments with
            | Some(Primitive.Int | Primitive.Float), (Constraint.Number | Constraint.Comparable), _
            | Some Primitive.Char, Constraint.Comparable, _
            | Some Primitive.String, (Constraint.Comparable | Constraint.Appendable | Constraint.CompAppend), _
            | Some Primitive.List, Constraint.Appendable, _ -> Outcome.Agreed
            | Some Primitive.List, (Constraint.Comparable | Constraint.CompAppend), [ item ] ->
                constrain Constraint.Comparable item arena
            | _ -> Outcome.Clash
        | Type.Tuple items when needed = Constraint.Comparable -> items |> all (fun item -> constrain needed item arena)
        | Type.Tuple _
        | Type.Function _
        | Type.Unit
        | Type.Record _ -> Outcome.Clash

/// Prepares `kind` to replace a variable: it must not contain the variable, nor a rigid variable that belongs to an inner
/// scope, and its own variables now live as far out as the one they replace.
let private admit id level kind arena =
    let rec go kind =
        match resolve arena kind with
        | Type.Variable other when other = id -> Outcome.Loop(id, kind)
        | Type.Variable other ->
            let cell = arena.Cells[other]
            if cell.Level <= level then
                Outcome.Agreed
            elif cell.Rigidity = Rigidity.Rigid then
                Outcome.Clash
            else
                write other { cell with Level = level } arena
                Outcome.Agreed
        | Type.Named(_, items)
        | Type.Tuple items -> all go items
        | Type.Function(argument, result) -> both (go argument) (fun () -> go result)
        | Type.Record(fields, tail) ->
            both
                (match tail with
                 | Some tail -> go (Type.Variable tail)
                 | None -> Outcome.Agreed)
                (fun () -> fields |> Map.toList |> all (fun (_, item) -> go item))
        | Type.Unit
        | Type.Poison _ -> Outcome.Agreed
    match go kind with
    | Outcome.Loop _ -> Outcome.Loop(id, kind)
    | other -> other

let private link id target arena = write id { arena.Cells[id] with Link = ValueSome target } arena

/// Gives a flexible variable a type that is not a variable.
let private assign id kind arena =
    let cell = arena.Cells[id]
    match cell.Rigidity, kind with
    | _, Type.Poison _ when cell.Rigidity = Rigidity.Rigid -> Outcome.Agreed
    | _, Type.Poison _ ->
        link id kind arena
        Outcome.Agreed
    | Rigidity.Rigid, _ -> Outcome.Clash
    | Rigidity.Flexible, _ ->
        // A type that contains the variable is reported as that, even if it would also break a constraint.
        both (admit id cell.Level kind arena) (fun () ->
            both (clashUnless (not cell.RecordOnly || kind.IsRecord)) (fun () ->
                both (constrain cell.Constraint kind arena) (fun () ->
                    link id kind arena
                    Outcome.Agreed)))

let private join left right arena =
    let a, b = arena.Cells[left], arena.Cells[right]
    let recordOnly = a.RecordOnly || b.RecordOnly
    match a.Rigidity, b.Rigidity with
    | Rigidity.Rigid, Rigidity.Rigid -> Outcome.Clash
    | Rigidity.Flexible, Rigidity.Flexible ->
        match meet a.Constraint b.Constraint with
        | Some met when not (recordOnly && met <> Constraint.Any) ->
            // The higher of the two trees stays the root, which keeps chains of links short.
            let root, other, rootCell = if a.Rank >= b.Rank then left, right, a else right, left, b
            let rank = if a.Rank = b.Rank then a.Rank + 1 else rootCell.Rank
            write
                root
                { rootCell with Constraint = met; RecordOnly = recordOnly; Level = min a.Level b.Level; Rank = rank }
                arena
            link other (Type.Variable root) arena
            Outcome.Agreed
        | _ -> Outcome.Clash
    | _ ->
        let flexible, rigid, rigidId = if a.Rigidity = Rigidity.Rigid then b, a, left else a, b, right
        let flexibleId = if rigidId = left then right else left
        let general = meet rigid.Constraint flexible.Constraint = Some rigid.Constraint
        // As in Elm, a named variable may stand for the rest of a record without saying so. Only a type without values
        // can then name something that is no record, because nothing makes a record out of its rest.
        if general && rigid.Level <= flexible.Level then
            link flexibleId (Type.Variable rigidId) arena
            Outcome.Agreed
        else
            Outcome.Clash

let rec private agree expected actual arena =
    match resolve arena expected, resolve arena actual with
    | Type.Variable left, Type.Variable right when left = right -> Outcome.Agreed
    | Type.Variable left, Type.Variable right -> join left right arena
    | Type.Variable id, kind
    | kind, Type.Variable id -> assign id kind arena
    | Type.Poison _, _
    | _, Type.Poison _ -> Outcome.Agreed
    | Type.Unit, Type.Unit -> Outcome.Agreed
    | Type.Named(left, these), Type.Named(right, those) when left = right && these.Length = those.Length ->
        pairwise these those arena
    | Type.Tuple these, Type.Tuple those when these.Length = those.Length -> pairwise these those arena
    | Type.Function(argument, result), Type.Function(argument', result') ->
        both (agree argument argument' arena) (fun () -> agree result result' arena)
    | Type.Record(fields, tail), Type.Record(fields', tail') -> records (fields, tail) (fields', tail') arena
    | _ -> Outcome.Clash

and private pairwise these those arena =
    List.zip these those |> all (fun (expected, actual) -> agree expected actual arena)

and private records expected actual arena =
    let current () = flatten arena (fst expected) (snd expected), flatten arena (fst actual) (snd actual)
    // Agreeing on one shared field can reveal more of either remainder, and so more shared fields.
    let rec shared compared =
        let (fields, _), (fields', _) = current ()
        let found = [
            for KeyValue(name, _) in fields do
                if Map.containsKey name fields' && not (Set.contains name compared) then name
        ]
        if found.IsEmpty then
            Outcome.Agreed
        else
            both (found |> all (fun name -> agree fields[name] fields'[name] arena)) (fun () ->
                shared (Set.union compared (Set.ofList found)))
    both (shared Set.empty) (fun () ->
        let (fields, tail), (fields', tail') = current ()
        let without (others: Map<string, Type>) = Map.filter (fun name _ -> not (Map.containsKey name others))
        let extra, extra' = without fields' fields, without fields fields'
        match tail, tail' with
        | Tail.Broken _, _
        | _, Tail.Broken _ -> Outcome.Agreed
        | Tail.Closed, Tail.Closed -> clashUnless (extra.IsEmpty && extra'.IsEmpty)
        | Tail.Open id, Tail.Closed ->
            if extra.IsEmpty then agree (Type.Variable id) (Type.Record(extra', None)) arena else Outcome.Clash
        | Tail.Closed, Tail.Open id ->
            if extra'.IsEmpty then agree (Type.Variable id) (Type.Record(extra, None)) arena else Outcome.Clash
        | Tail.Open id, Tail.Open id' when id = id' ->
            if extra.IsEmpty && extra'.IsEmpty then
                Outcome.Agreed
            else
                let more = if extra.IsEmpty then extra' else extra
                Outcome.Loop(id, Type.Record(more, Some id))
        | Tail.Open id, Tail.Open id' when extra.IsEmpty ->
            agree (Type.Variable id) (Type.Record(extra', Some id')) arena
        | Tail.Open id, Tail.Open id' when extra'.IsEmpty ->
            agree (Type.Variable id') (Type.Record(extra, Some id)) arena
        | Tail.Open id, Tail.Open id' ->
            let level = min arena.Cells[id].Level arena.Cells[id'].Level
            match fresh level Constraint.Any true Rigidity.Flexible arena with
            | Type.Variable rest ->
                both (agree (Type.Variable id) (Type.Record(extra', Some rest)) arena) (fun () ->
                    agree (Type.Variable id') (Type.Record(extra, Some rest)) arena)
            | _ -> Outcome.Clash)

/// Makes two types equal, or changes nothing. A mismatch shows both types as they were before the attempt.
let unify expected actual arena =
    if arena.Held = 0 then arena.Trail.Clear()
    let mark = here arena
    match agree expected actual arena with
    | Outcome.Agreed -> Ok()
    | Outcome.Loop(id, kind) ->
        // The equation can depend on what this attempt learned, so it is copied before that is undone.
        let frozen = freeze kind arena
        let failed = failure (FailureKind.Infinite(id, frozen)) [ Type.Variable id; frozen ] arena
        undo mark arena
        Error failed
    | Outcome.Clash ->
        undo mark arena
        let expected, actual = freeze expected arena, freeze actual arena
        Error(failure (FailureKind.Mismatch(expected, actual)) [ expected; actual ] arena)

let private substitute (replacements: Map<int, Type>) body =
    let rec go kind =
        match kind with
        | Type.Variable id -> Map.tryFind id replacements |> Option.defaultValue kind
        | Type.Named(name, items) -> Type.Named(name, List.map go items)
        | Type.Function(argument, result) -> Type.Function(go argument, go result)
        | Type.Tuple items -> Type.Tuple(List.map go items)
        | Type.Record(fields, tail) ->
            let tail =
                tail
                |> Option.map (fun id ->
                    match Map.tryFind id replacements with
                    | Some(Type.Variable replaced) -> replaced
                    | _ -> id)
            Type.Record(Map.map (fun _ item -> go item) fields, tail)
        | Type.Unit
        | Type.Poison _ -> kind
    go body

let private open' rigidity level (scheme: Scheme) arena =
    if scheme.Variables.IsEmpty then
        scheme.Body, []
    else

        let arguments =
            scheme.Variables
            |> List.map (fun variable -> fresh level variable.Constraint variable.RecordOnly rigidity arena)
        let replacements = List.zip (scheme.Variables |> List.map _.Id) arguments |> Map.ofList
        substitute replacements scheme.Body, arguments

let instantiate level scheme arena = open' Rigidity.Flexible level scheme arena
let skolemise level scheme arena = open' Rigidity.Rigid level scheme arena

/// Reuses enclosing annotation variables; substitution is simultaneous, since source and arena IDs can overlap.
let skolemiseUsing level (shared: Map<int, Type>) (scheme: Scheme) arena =
    let own =
        scheme.Variables
        |> List.filter (fun variable -> not (shared.ContainsKey variable.Id))
        |> List.map (fun variable ->
            variable.Id, fresh level variable.Constraint variable.RecordOnly Rigidity.Rigid arena)
    let replacements = (shared, own) ||> List.fold (fun found (identifier, kind) -> Map.add identifier kind found)
    substitute replacements scheme.Body, own

/// Quantifies what belongs to scopes inside `outerLevel`. The scheme keeps the arena's numbers for its own variables, so
/// they can never be confused with those of an enclosing function that the body still mentions.
let generalise outerLevel kind arena =
    let body = freeze kind arena
    let own = variablesOf [ body ] |> List.filter (fun id -> arena.Cells[id].Level > outerLevel)
    {
        Scheme = { Variables = own |> List.map (fun id -> describe id arena.Cells[id]); Body = body }
        Parameters = own |> List.map Type.Variable
    }

/// Gives up on every part of a type that is not yet known, so that one error is not reported again through them.
let poison origins kind arena =
    for id in variablesOf [ freeze kind arena ] do
        if arena.Cells[id].Rigidity = Rigidity.Flexible then link id (Type.Poison origins) arena
