/// Lets a finished program change a value where it is when nobody else can see it, for every type in the same way.
///
/// Each value has a mark for "somebody else may have this too". It is set when a value gets a second holder and never
/// cleared, and a value without it has one holder at most. A holder is a local that is still needed or a part of
/// another value. So whoever has the last name of a value without a mark may write into it.
///
/// A value is handed over to who uses it last. Who only looks at it is lent it, and lending needs no mark: else a look
/// into an array would make the next change of it a copy. What is lent is marked where somebody keeps it. The parts of
/// a value with a mark may be shared as well, so they get one when they are taken out of it.
module internal DotElm.Compiler.Generate.Marks

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat

[<Literal>]
let private GetItem = "Elm.Kernel.JsArray.unsafeGet"

[<Literal>]
let private SetItem = "Elm.Kernel.JsArray.unsafeSet"

[<Literal>]
let private PushItem = "Elm.Kernel.JsArray.push"

/// Library functions with a second version in .NET, which writes into an array without a mark.
let isChange view = view = SetItem || view = PushItem

/// Library functions that hand a state from one call to the next and keep nothing of it.
let private folds = set [ "Elm.Kernel.List.foldl"; "Elm.Kernel.List.foldReversed"; "Elm.Kernel.List.foldRange" ]

/// Library functions that only look at what they get, and give nothing of it.
let private looks = set [ "Elm.Kernel.Utils.compare" ]

/// Whether the code gives the same value each time and names nothing. Not a record, as `InPlace` may change that.
let rec isFixed (code: Code) =
    match code.Op with
    | Op.Constant _ -> true
    | Op.Case(_, items)
    | Op.Tuple items
    | Op.List items -> List.forall isFixed items
    // every other form: it can depend on something, or it has work to do.
    | _ -> false

/// Whether values of the type can have a mark. Those without one never change.
let isMarkable kind =
    match kind with
    | Type.Named(name, []) ->
        match TypeText.primitive name with
        | Some(Primitive.Int | Primitive.Float | Primitive.Bool | Primitive.Char | Primitive.String) -> false
        | _ -> true
    | Type.Function _
    | Type.Tuple [] -> false
    // Its items are marked when they are taken out.
    | Type.Named(name, [ _ ]) -> TypeText.primitive name <> Some Primitive.List
    | _ -> true

/// The locals that each code names, which is asked again and again on the way down.
type private Mentions() =
    let known = Dictionary<Code, Set<Local>>(HashIdentity.Reference)
    member this.Of(code: Code) : Set<Local> =
        match known.TryGetValue code with
        | true, found -> found
        | _ ->
            let mutable found = Set.empty
            let own =
                match code.Op with
                | Op.Local local
                | Op.Reuse(local, _, _)
                | Op.SharedIf(local, _) -> Set.singleton local
                | Op.Call(method, _, _)
                | Op.Closure(method, _)
                | Op.Value(method, _) -> method.Captures |> List.map _.Local |> Set.ofList
                // every other form: it names no local itself.
                | _ -> Set.empty
            found <- own
            code
            |> changed (fun part ->
                found <- Set.union found (this.Of part)
                part)
            |> ignore
            known[code] <- found
            found

/// The local that has the value of which this reads a part, or which this is.
let rec private rootOf (code: Code) =
    match code.Op with
    | Op.Local local -> Some local
    | Op.Part(target, _) -> rootOf target
    | Op.External(GetItem, _, [ _; array ]) -> rootOf array
    | _ -> None

/// The branches that a value of one constructor leads to, and that constructor.
let private constructors (tree: Tree) =
    let found = Dictionary<int, Set<Constructor option>>()
    let rec visit above tree =
        match tree with
        | Tree.Leaf(branch, _) ->
            let earlier =
                match found.TryGetValue branch with
                | true, earlier -> earlier
                | _ -> Set.empty
            found[branch] <- earlier.Add above
        | Tree.Switch(place, cases, otherwise) ->
            for test, tree in cases do
                match place, test with
                | Place.Subject, Test.Case constructor -> visit (Some constructor) tree
                | _ -> visit above tree
            Option.iter (visit above) otherwise
    visit None tree
    fun branch ->
        match found.TryGetValue branch with
        | true, all when all.Count = 1 -> all.MinimumElement
        | _ -> None

/// The place that each parameter of a branch is read from, when it is the same one in all leaves.
let private placesIn (tree: Tree) =
    let found = Dictionary<int, Place option list>()
    let rec visit tree =
        match tree with
        | Tree.Leaf(branch, places) ->
            found[branch] <-
                match found.TryGetValue branch with
                | true, earlier -> List.map2 (fun one place -> if one = Some place then one else None) earlier places
                | _ -> List.map Some places
        | Tree.Switch(_, cases, otherwise) ->
            List.iter (snd >> visit) cases
            Option.iter visit otherwise
    visit tree
    fun branch ->
        match found.TryGetValue branch with
        | true, places -> places
        | _ -> []

let private makes (kind: Type) constructor (code: Code) =
    let mutable isSo = false
    code
    |> iterate (fun code ->
        match code.Op with
        | Op.Case(made, _ :: _) when made = constructor && code.Type = kind && not (isFixed code) -> isSo <- true
        | _ -> ())
    isSo

/// Whether a call is among functions that call each other, and gives a type with a type variable inside it. Such calls
/// can ask for larger types without end.
let private isGrowing (methods: Method list) =
    let methods = Array.ofList methods
    let places = methods |> Seq.mapi (fun place method -> KeyValuePair(method.Id, place)) |> Dictionary
    let calls =
        methods
        |> Array.map (fun method -> [
            let found = HashSet<int>()
            method.Body
            |> iterate (fun code ->
                match code.Op with
                | Op.Call(called, _, _) when places.ContainsKey called.Id -> found.Add places[called.Id] |> ignore
                | _ -> ())
            yield! found
        ])
    let circles = Dictionary<int, int>()
    for number, members in Graph.components methods.Length (fun place -> calls[place]) |> List.indexed do
        for place in members do
            circles[methods[place].Id] <- number
    let isLarger kind =
        match kind with
        | Type.Variable _ -> false
        | Type.Record(fields, Some _) when fields.IsEmpty -> false
        | _ -> not (Specialised.isClosed kind)
    fun (method: Method) (called: Method) (given: Given) ->
        circles.TryGetValue called.Id = (true, circles[method.Id]) && Map.exists (fun _ kind -> isLarger kind) given

/// The constructors that a method makes a value of, itself or in what it calls. It could be given an old node for one.
let private makersIn (methods: Method list) =
    let made = Dictionary<int, Set<Constructor * Type>>()
    for method in methods do
        made[method.Id] <- Set.empty
    let isLoop (method: Method) =
        let mutable isSo = false
        method.Body |> iterate (fun code -> if code.Op.IsAgain then isSo <- true)
        isSo
    let able = methods |> List.filter (isLoop >> not)
    let isGrowing = isGrowing able
    let mutable isDone = false
    while not isDone do
        isDone <- true
        for method in able do
            let mutable found = made[method.Id]
            method.Body
            |> iterate (fun code ->
                match code.Op with
                | Op.Case(constructor, _ :: _) when not (isFixed code) -> found <- found.Add(constructor, code.Type)
                | Op.Call(called, given, _) when not (isGrowing method called given) ->
                    for constructor, kind in made[called.Id] do
                        found <- found.Add(constructor, substitute given kind)
                | _ -> ())
            if found.Count > made[method.Id].Count then
                made[method.Id] <- found
                isDone <- false
    made

/// Whether each way through the code builds a value of the constructor, in a call of another method at the latest.
let private surelyMakes (makers: Dictionary<int, Set<Constructor * Type>>) constructor =
    let known = Dictionary<int, bool>()
    let rec isSure (code: Code) =
        match code.Op with
        | Op.Case(made, _ :: items) -> made = constructor && not (isFixed code) || List.exists isSure items
        | Op.Call(method, _, items) -> isMaker method || List.exists isSure items
        | Op.If(condition, yes, no) -> isSure condition || (isSure yes && isSure no)
        | Op.Let(_, value, body) -> isSure value || isSure body
        | Op.Match(subject, _, branches) -> isSure subject || List.forall (snd >> isSure) branches
        | _ -> false
    and isMaker (method: Method) =
        match known.TryGetValue method.Id with
        | true, found -> found
        | _ ->
            // A method that calls itself is not sure to come to an end that builds one.
            known[method.Id] <- false
            let isOne = makers[method.Id] |> Set.exists (fst >> (=) constructor)
            let found = isOne && isSure method.Body
            known[method.Id] <- found
            found
    isMaker, isSure

/// Whether each way through the code builds a value of the constructor itself, and not in what it calls.
let rec private buildsItself constructor (kind: Type) (code: Code) =
    let builds = buildsItself constructor kind
    match code.Op with
    | Op.Case(made, _ :: _) when made = constructor && code.Type = kind && not (isFixed code) -> true
    | Op.Case(_, items)
    | Op.Tuple items
    | Op.External(_, _, items)
    | Op.Call(_, _, items) -> List.exists builds items
    | Op.If(condition, yes, no) -> builds condition || (builds yes && builds no)
    | Op.Let(_, value, body) -> builds value || builds body
    | Op.Match(subject, _, branches) -> builds subject || List.forall (snd >> builds) branches
    | _ -> false

/// Whether a match can do more with a value that is handed to it: one of its branches builds the same again, or has a
/// part among what it keeps.
let private isWorthHaving (subject: Code) tree (branches: (Parameter list * Code) list) (kept: Set<Local>) =
    let constructorOf = constructors tree
    let isRebuilt =
        branches
        |> List.indexed
        |> List.exists (fun (index, (_, body)) ->
            match constructorOf index with
            | Some constructor -> makes subject.Type constructor body
            | None -> false)
    // A part of the same type that moves on may be changed there, as in `balance (insert key left) right`.
    let isMovedOn =
        branches
        |> List.exists (fun (parameters, _) ->
            parameters |> List.exists (fun it -> it.Type = subject.Type && kept.Contains it.Local))
    isRebuilt || isMovedOn

/// The locals whose values the code keeps, gives away or can change. `owned` has the parameters of methods that do so.
let private taken (owned: Dictionary<int, Set<Local>>) (current: Method) (code: Code) =
    let mutable found = Set.empty
    let rec own (code: Code) =
        match code.Op with
        | Op.Local local -> found <- found.Add local
        | Op.Constant _
        | Op.Value _
        | Op.Closure _ -> ()
        | Op.Part _
        | Op.External(GetItem, _, _) -> look code
        | Op.External(view, _, items) ->
            items |> List.iter (if isMarkable code.Type && not (looks.Contains view) then own else look)
        | Op.Call(method, _, items) ->
            for parameter, item in List.zip method.Parameters items do
                if owned[method.Id].Contains parameter.Local then own item else look item
        | Op.Again items ->
            for parameter, item in List.zip current.Parameters items do
                if owned[current.Id].Contains parameter.Local then own item else look item
        | Op.Case(_, items)
        | Op.Tuple items
        | Op.List items -> List.iter own items
        | Op.Record fields -> List.iter (snd >> own) fields
        | Op.Update(target, fields)
        | Op.Overwrite(target, fields)
        | Op.Change(target, fields) ->
            own target
            List.iter (snd >> own) fields
        | Op.Apply(head, items) -> List.iter own (head :: items)
        | Op.Negate item
        | Op.Shared item
        | Op.SharedIf(_, item) -> own item
        | Op.Sharing(_, item) -> own item
        | Op.Reuse(_, _, items) -> List.iter own items
        | Op.If(condition, yes, no) -> List.iter own [ condition; yes; no ]
        | Op.Let(parameter, value, body) ->
            own body
            if found.Contains parameter.Local then
                match value.Op with
                // What a type with one constructor has in it moves on. A record is mostly read.
                | Op.Part({ Op = Op.Local _ } as whole, Step.Argument _) when isMarkable value.Type -> own whole
                | _ -> own value
            else
                look value
        | Op.Match(subject, tree, branches) ->
            List.iter (snd >> own) branches
            if isWorthHaving subject tree branches found then own subject else look subject
    /// Reading a part keeps nothing. Anything else is worked out first.
    and look code =
        match code.Op with
        | Op.Local _ -> ()
        | Op.Part(target, _) -> look target
        | Op.External(GetItem, _, items) -> List.iter look items
        | _ -> own code
    own code
    found

[<RequireQualifiedAccess>]
type private Holding =
    /// This local is the holder.
    | Own
    /// A match took it out of this local's value, and it is a holder once nobody needs that one.
    | Part of Local * Place
    /// Somebody else is: a local here, or whoever called.
    | Lent of Local option

type private Around = { Holdings: Map<Local, Holding>; Later: Set<Local> }

/// A node that nobody needs any more, whose place another one can get.
type private Spare = { Local: Local; Constructor: Constructor; Type: Type }

/// Whether all that the code does with the value is to write over this part of it, or to read others.
let private isOnlyOverwritten local (part: Code) (codes: Code list) =
    let mutable others = 0
    let rec visit (code: Code) =
        let isIt (code: Code) = code.Op = Op.Local local
        match code.Op, part.Op with
        | Op.Update(target, fields), Op.Part(_, Step.Label name) when isIt target ->
            if not (List.exists (fst >> (=) name) fields) then others <- others + 1
            List.iter (snd >> visit) fields
        | Op.Part(target, step), Op.Part(_, own) when isIt target -> if step = own then others <- others + 1
        | Op.External(SetItem, _, [ index; item; target ]), Op.External(_, _, [ own; _ ]) when isIt target ->
            if index.Op <> own.Op || rootOf index = Some local then others <- others + 1
            visit item
        | Op.Local found, _ -> if found = local then others <- others + 1
        | (Op.Call(method, _, _) | Op.Closure(method, _) | Op.Value(method, _)), _ ->
            if method.Captures |> List.exists (fun it -> it.Local = local) then others <- others + 1
            each code
        | _ -> each code
    and each code =
        match code.Op with
        | Op.Call(_, _, items)
        | Op.Again items
        | Op.External(_, _, items)
        | Op.Case(_, items)
        | Op.Tuple items
        | Op.List items -> List.iter visit items
        | Op.Record fields -> List.iter (snd >> visit) fields
        | Op.Update(target, fields) -> List.iter visit (target :: List.map snd fields)
        | Op.Part(target, _)
        | Op.Negate target -> visit target
        | Op.Apply(head, items) -> List.iter visit (head :: items)
        | Op.If(condition, yes, no) -> List.iter visit [ condition; yes; no ]
        | Op.Let(_, value, body) -> List.iter visit [ value; body ]
        | Op.Match(subject, _, branches) -> List.iter visit (subject :: List.map snd branches)
        | Op.Constant _
        | Op.Local _
        | Op.Value _
        | Op.Closure _ -> ()
        | _ -> others <- others + 1
    List.iter visit codes
    others = 0

/// A version of a method that gets an old node too.
type private Version = { Method: Method; Original: Method; Spare: Spare }

type private Marker
    (owned: Dictionary<int, Set<Local>>, makers: Dictionary<int, Set<Constructor * Type>>, firstId, lowest: Local) =
    let versions = Dictionary<struct (int * Constructor * Type), Version>()
    let waiting = Queue<Version>()
    let mutable lastId: int = firstId
    let mentions = Mentions()
    let mentionsOf codes = codes |> List.map mentions.Of |> Set.unionMany
    /// The locals of the method that somebody keeps. Each is bound once, so this holds for every part of it.
    let mutable keeps: Set<Local> = Set.empty
    let mutable current = Unchecked.defaultof<Method>
    let mutable last = lowest
    let mutable spares: Spare list = []
    let inheriting = HashSet<Local>()

    let fresh kind =
        last <- last - 1
        { Local = last; Name = "value"; Type = kind }

    /// Locals that gave their value away on the way here. Their parts have another holder since then.
    let mutable gone: Set<Local> = Set.empty

    let rec isInside outer place =
        place = outer
        || match place with
           | Place.Part(whole, _, _) -> isInside outer whole
           | Place.Subject -> false
    /// The local and those that its value is a part of.
    let rec above (around: Around) local =
        match Map.tryFind local around.Holdings with
        | Some(Holding.Part(whole, _)) -> local :: above around whole
        | _ -> [ local ]
    /// Whether the value of the other local is, has or is in that of these: a local and those that it is part of.
    let rec touches (around: Around) (those: Local list) other =
        List.contains other those
        || match Map.tryFind other around.Holdings with
           | Some(Holding.Lent(Some from)) -> touches around those from
           | Some(Holding.Part(whole, place)) ->
               let siblings =
                   those
                   |> List.choose (fun it ->
                       match Map.tryFind it around.Holdings with
                       | Some(Holding.Part(from, own)) when from = whole -> Some own
                       | _ -> None)
               if siblings.IsEmpty then
                   touches around those whole
               else
                   siblings |> List.exists (fun own -> isInside own place || isInside place own)
           | _ -> false
    let isLast (around: Around) local =
        match Map.tryFind local around.Holdings with
        | Some Holding.Own
        | Some(Holding.Part _) ->
            let those = above around local
            let isOwn = Map.tryFind (List.last those) around.Holdings = Some Holding.Own
            isOwn && not (List.exists gone.Contains those) && not (around.Later |> Set.exists (touches around those))
        | _ -> false
    let isHeld (around: Around) local =
        match Map.tryFind local around.Holdings with
        | Some Holding.Own
        | Some(Holding.Part _) -> not (gone.Contains local)
        | _ -> false
    let rec isAlias (around: Around) local other =
        match Map.tryFind other around.Holdings with
        | Some(Holding.Lent(Some from))
        | Some(Holding.Part(from, Place.Subject)) -> from = local || isAlias around local from
        | _ -> false
    let isUnused around used (spare: Spare) =
        not (used |> Set.exists (fun other -> other = spare.Local || isAlias around spare.Local other))
    /// A second name of a value goes with the first.
    let rec give (around: Around) local =
        gone <- gone.Add local
        spares <- spares |> List.filter (fun it -> it.Local <> local)
        match Map.tryFind local around.Holdings with
        | Some(Holding.Part(whole, Place.Subject)) -> give around whole
        | _ -> ()
    let needing codes (around: Around) = { around with Later = around.Later + mentionsOf codes }
    let holding (parameters: Parameter list) how (around: Around) = {
        around with
            Holdings = (around.Holdings, parameters) ||> List.fold (fun all it -> all.Add(it.Local, how))
    }
    let shared (code: Code) = if isMarkable code.Type then { code with Op = Op.Shared code } else code

    let version (original: Method) constructor kind =
        let key = struct (original.Id, constructor, kind)
        match versions.TryGetValue key with
        | true, found -> found
        | _ ->
            lastId <- lastId + 1
            // The number is the same in every version, whichever method asked for it first.
            let spare = { Local = lowest - 1; Name = "value"; Type = kind }
            let method =
                Method(
                    lastId,
                    original.Home,
                    $"{original.Name}.{lastId}",
                    original.Owner,
                    original.Parameters @ [ spare ],
                    original.Result,
                    Captures = original.Captures,
                    Keys = original.Keys,
                    Guarded = original.Guarded
                )
            let made = {
                Method = method
                Original = original
                Spare = { Local = spare.Local; Constructor = constructor; Type = kind }
            }
            versions[key] <- made
            waiting.Enqueue made
            made

    member _.Waiting = waiting

    /// The items of one expression from the left. What one of them lends is needed until all are there. A local that is
    /// handed over goes when the others are worked out, so they may still look at it: `Node left (height left)`.
    member private this.Items(around: Around, items: (bool * Code) list) : Code list =
        let isHandedOver (isOwn, item: Code) = isOwn && item.Op.IsLocal
        let isLent (isOwn, item) = not isOwn && (rootOf item).IsSome
        let after index chosen = items |> List.skip (index + 1) |> List.filter chosen |> List.map snd
        let before index chosen = items |> List.take index |> List.filter chosen |> List.map snd
        let handedOver = items |> List.filter isHandedOver |> List.map snd
        let made =
            items
            |> List.mapi (fun index (isOwn, item) ->
                if isHandedOver (isOwn, item) then
                    None
                else
                    let others = after index (isHandedOver >> not) @ handedOver @ before index isLent
                    let around = needing others around
                    Some(if isOwn then this.Own(around, item) else this.Look(around, item)))
        let lent = items |> List.filter isLent |> List.map snd
        List.zip items made
        |> List.mapi (fun index ((_, item), made) ->
            match made with
            | Some made -> made
            | None -> this.Own(needing (after index isHandedOver @ lent) around, item))

    member private this.OwnItems(around, items) = this.Items(around, items |> List.map (fun item -> true, item))

    /// One of these runs, so each can use the same old nodes.
    member private this.Branches(around: Around, bodies: (Spare option * Around * Code) list) =
        ignore around
        let before, goneBefore = spares, gone
        let mutable left = None
        let mutable allGone = gone
        let made =
            bodies
            |> List.map (fun (spare, around, body) ->
                spares <- Option.toList spare @ before
                gone <- goneBefore
                let made = this.Own(around, body)
                allGone <- allGone + gone
                let rest = spares |> List.filter (fun it -> Some it <> spare)
                left <-
                    match left with
                    | None -> Some rest
                    | Some earlier -> Some(List.filter (fun it -> List.contains it rest) earlier)
                made)
        spares <- Option.defaultValue before left
        gone <- allGone
        made

    /// The code for someone who does not keep its value.
    member private this.Look(around: Around, code: Code) : Code =
        match code.Op with
        | Op.Local _ -> code
        | Op.Part(target, step) -> { code with Op = Op.Part(this.Look(around, target), step) }
        | Op.External(GetItem, types, items) -> {
            code with
                Op = Op.External(GetItem, types, this.Items(around, items |> List.map (fun item -> false, item)))
          }
        | _ -> this.Own(around, code)

    member private this.Let(around: Around, code: Code, parameter: Parameter, value: Code, body: Code) =
        let made value holding' =
            let body = this.Own(holding [ parameter ] holding' around, body)
            { code with Op = Op.Let(parameter, value, body) }
        let inside = needing [ body ] around
        let isPath = (rootOf value).IsSome
        if not (isMarkable parameter.Type) then
            made (this.Own(inside, value)) (Holding.Lent None)
        elif
            isPath
            && not ((if parameter.Local < lowest then taken owned current body else keeps).Contains parameter.Local)
        then
            made (this.Look(inside, value)) (Holding.Lent(rootOf value))
        else
            let whole =
                match value.Op with
                | Op.Part({ Op = Op.Local local }, Step.Label _)
                | Op.External(GetItem, _, [ { Op = Op.Local _ }; { Op = Op.Local local } ]) -> Some local
                | _ -> None
            match whole with
            // The part leaves the value, as something else is written in its place or nobody looks at it again.
            | Some local when isLast around local && isOnlyOverwritten local value [ body ] ->
                made { value with Op = Op.SharedIf(local, value) } Holding.Own
            | _ ->
                match value.Op with
                | Op.Part({ Op = Op.Local local }, step) when isHeld around local ->
                    let place = Place.Part(Place.Subject, step, value.Type)
                    made { value with Op = Op.SharedIf(local, value) } (Holding.Part(local, place))
                | _ -> made (this.BeforeBuilding(inside, value, body)) Holding.Own

    /// A node that the body builds anew stays for it. Given to a call in the value, it would come to another place in
    /// the tree, and each node above would have to be written again.
    member private this.BeforeBuilding(around: Around, value: Code, body: Code) =
        let kept = spares |> List.tryFind (fun it -> buildsItself it.Constructor it.Type body)
        spares <- spares |> List.filter (fun it -> Some it <> kept)
        let value = this.Own(around, value)
        spares <- (kept |> Option.toList |> List.filter (fun it -> not (gone.Contains it.Local))) @ spares
        value

    member private this.Match(around: Around, code: Code, subject: Code, tree, branches: (Parameter list * Code) list) =
        let bodies = List.map snd branches
        let make subject bodies =
            let branches = (branches, bodies) ||> List.map2 (fun (parameters, _) body -> parameters, body)
            { code with Op = Op.Match(subject, tree, branches) }
        let hasParts = branches |> List.exists (fun (parameters, _) -> parameters |> List.exists (_.Type >> isMarkable))
        let under how = [ for parameters, body in branches -> None, holding parameters how around, body ]
        match subject.Op with
        | _ when not (isMarkable subject.Type) || (not hasParts && (rootOf subject).IsSome) ->
            let item = this.Look(needing bodies around, subject)
            make item (this.Branches(around, under (Holding.Lent(rootOf subject))))
        | Op.Local local when isLast around local ->
            let constructorOf = constructors tree
            let placesOf = placesIn tree
            let inside =
                branches
                |> List.mapi (fun index (parameters, body) ->
                    let holdings =
                        (around.Holdings, parameters, placesOf index)
                        |||> List.fold2 (fun all parameter place ->
                            match place with
                            | _ when not (isMarkable parameter.Type) -> all.Add(parameter.Local, Holding.Lent None)
                            | Some Place.Subject -> all.Add(parameter.Local, Holding.Part(local, Place.Subject))
                            | Some place ->
                                inheriting.Add parameter.Local |> ignore
                                all.Add(parameter.Local, Holding.Part(local, place))
                            // Leaves that read it from several places.
                            | _ -> all.Add(parameter.Local, Holding.Lent(Some local)))
                    let spare =
                        constructorOf index
                        |> Option.map (fun it -> { Local = local; Constructor = it; Type = subject.Type })
                    spare, { around with Holdings = holdings }, body)
            make subject (this.Branches(around, inside))
        | Op.Local local -> make subject (this.Branches(around, under (Holding.Lent(Some local))))
        | _ ->
            let leaves =
                match subject.Op with
                | Op.Part({ Op = Op.Local local }, Step.Label _)
                | Op.External(GetItem, _, [ { Op = Op.Local _ }; { Op = Op.Local local } ]) ->
                    isLast around local && isOnlyOverwritten local subject bodies
                | _ -> (rootOf subject).IsNone
            if leaves then
                let whole = fresh subject.Type
                let inner = { code with Op = Op.Match({ subject with Op = Op.Local whole.Local }, tree, branches) }
                let value =
                    match rootOf subject with
                    | Some local -> { subject with Op = Op.SharedIf(local, subject) }
                    | None -> this.Own(needing bodies around, subject)
                { code with Op = Op.Let(whole, value, this.Own(holding [ whole ] Holding.Own around, inner)) }
            else
                let item = this.Look(needing bodies around, subject)
                make item (this.Branches(around, under (Holding.Lent(rootOf subject))))

    /// `{ model | items = change model.items }` reads the old items before it, so that they can be changed too. All
    /// that read them share that one name, and the last of them has it alone.
    member private this.Update(around: Around, code: Code, target: Code, fields: (string * Code) list) =
        let read =
            match target.Op with
            | Op.Local local ->
                let parts = List<Code>()
                for _, value in fields do
                    value
                    |> iterate (fun code ->
                        match code.Op with
                        | Op.Part({ Op = Op.Local from }, Step.Label name) when
                            from = local && isMarkable code.Type && List.exists (fst >> (=) name) fields
                            ->
                            parts.Add code
                        | _ -> ())
                let step (part: Code) =
                    match part.Op with
                    | Op.Part(_, step) -> Some step
                    | _ -> None
                parts |> Seq.distinctBy step |> Seq.tryHead
            | _ -> None
        match read with
        | Some part when
            (match target.Op with
             | Op.Local local -> isLast around local
             | _ -> false)
            ->
            let whole = fresh part.Type
            let rec replaced (code: Code) =
                if code.Op = part.Op then { code with Op = Op.Local whole.Local } else changed replaced code
            let fields = fields |> List.map (fun (name, value) -> name, replaced value)
            this.Own(around, { code with Op = Op.Let(whole, part, { code with Op = Op.Update(target, fields) }) })
        | _ ->
            // The fields are all worked out before the first is written, so they may look at the old ones.
            let whole = this.Own(around, target)
            let values = this.OwnItems(needing [ target ] around, List.map snd fields)
            { code with Op = Op.Change(whole, (fields, values) ||> List.map2 (fun (name, _) value -> name, value)) }

    /// Another method may build what comes in the place of an old node, so it can be given that too.
    member private this.Call(around: Around, code: Code, method: Method, given, items: Code list) =
        let around = { around with Later = around.Later + (method.Captures |> List.map _.Local |> Set.ofList) }
        let owns (parameter: Parameter) = owned[method.Id].Contains parameter.Local
        let used = around.Later + mentionsOf items
        let fitting =
            spares
            |> List.filter (fun spare ->
                let isMaker, isSure = surelyMakes makers spare.Constructor
                isMaker method || not (List.exists isSure items))
            |> List.tryPick (fun spare ->
                makers[method.Id]
                |> Seq.tryFind (fun (constructor, kind) ->
                    constructor = spare.Constructor
                    && substitute given kind = spare.Type
                    && isUnused around used spare)
                |> Option.map (fun (constructor, kind) -> spare, version method constructor kind))
        fitting |> Option.iter (fun (spare, _) -> spares <- spares |> List.filter ((<>) spare))
        let items = this.Items(around, List.zip (method.Parameters |> List.map owns) items)
        match fitting with
        | Some(spare, version) ->
            let node = { code with Type = spare.Type; Op = Op.Local spare.Local }
            { code with Op = Op.Call(version.Method, given, items @ [ node ]) }
        | None -> { code with Op = Op.Call(method, given, items) }

    member private this.Case(around: Around, code: Code, constructor, items: Code list) =
        let used = around.Later + mentionsOf items
        let isFree spare = spare.Constructor = constructor && spare.Type = code.Type && isUnused around used spare
        match spares |> List.tryFind isFree with
        | Some spare ->
            spares <- spares |> List.filter ((<>) spare)
            { code with Op = Op.Reuse(spare.Local, constructor, this.OwnItems(around, items)) }
        | None -> { code with Op = Op.Case(constructor, this.OwnItems(around, items)) }

    /// The code for someone who becomes the holder of its value.
    member private this.Own(around: Around, code: Code) : Code =
        let here operation = { code with Op = operation }
        match code.Op with
        | Op.Constant _ -> code
        | Op.Local local when isMarkable code.Type ->
            let isLast = isLast around local
            give around local
            if isLast then code else shared code
        | Op.Local _ -> code
        | Op.Part _
        | Op.External(GetItem, _, _) -> shared (this.Look(around, code))
        | Op.Value _ -> shared code
        | Op.Closure(method, given) ->
            let captures =
                method.Captures |> List.map (retypedParameter (substitute given)) |> List.filter (_.Type >> isMarkable)
            for capture in captures do
                give around capture.Local
            if captures.IsEmpty then code else here (Op.Sharing(captures, code))
        | Op.Call(method, given, items) -> this.Call(around, code, method, given, items)
        | Op.Again items ->
            let owns (parameter: Parameter) = owned[current.Id].Contains parameter.Local
            here (Op.Again(this.Items(around, List.zip (current.Parameters |> List.map owns) items)))
        | Op.External(view, types, items) when isChange view || folds.Contains view ->
            here (Op.External(view, types, this.OwnItems(around, items)))
        | Op.External(view, types, items) ->
            let keeps = isMarkable code.Type && not (looks.Contains view)
            let made = here (Op.External(view, types, this.Items(around, items |> List.map (fun item -> keeps, item))))
            if keeps then shared made else made
        | Op.Case(_, [])
        | Op.List [] -> code
        | Op.Case _
        | Op.Tuple _
        | Op.List _ when isFixed code -> shared code
        | Op.Case(constructor, items) -> this.Case(around, code, constructor, items)
        | Op.Tuple items -> here (Op.Tuple(this.OwnItems(around, items)))
        | Op.List items -> here (Op.List(this.OwnItems(around, items)))
        | Op.Record fields ->
            let items = this.OwnItems(around, List.map snd fields)
            here (Op.Record((fields, items) ||> List.map2 (fun (name, _) item -> name, item)))
        | Op.Update(target, fields) -> this.Update(around, code, target, fields)
        | Op.Apply(head, items) ->
            let made = this.OwnItems(around, head :: items)
            here (Op.Apply(made.Head, made.Tail))
        | Op.Negate item -> here (Op.Negate(this.Own(around, item)))
        | Op.If(condition, yes, no) ->
            let condition = this.Own(needing [ yes; no ] around, condition)
            let made = this.Branches(around, [ None, around, yes; None, around, no ])
            here (Op.If(condition, made[0], made[1]))
        | Op.Let(parameter, value, body) -> this.Let(around, code, parameter, value, body)
        | Op.Match(subject, tree, branches) -> this.Match(around, code, subject, tree, branches)
        | Op.Overwrite _
        | Op.Change _
        | Op.Shared _
        | Op.SharedIf _
        | Op.Sharing _
        | Op.Reuse _ -> invalidOp "a program is marked once"

    member this.Method(method: Method, given: Spare option) =
        spares <- Option.toList given
        // The one below `lowest` is what a version gets.
        last <- lowest - 1
        gone <- Set.empty
        keeps <- taken owned method method.Body
        current <- method
        inheriting.Clear()
        let own, lent = method.Parameters |> List.partition (fun it -> owned[method.Id].Contains it.Local)
        let around =
            { Holdings = Map.empty; Later = Set.empty }
            |> holding method.Captures (Holding.Lent None)
            |> holding lent (Holding.Lent None)
            |> holding own Holding.Own
        this.Own(around, method.Body), Set.ofSeq inheriting

/// The parameters that each method keeps, gives away or can change.
let private ownedIn (methods: Method list) =
    let owned = Dictionary<int, Set<Local>>()
    for method in methods do
        owned[method.Id] <- Set.empty
    let callers = Dictionary<int, HashSet<int>>()
    let known = Dictionary<int, Method>()
    for method in methods do
        known[method.Id] <- method
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Call(called, _, _) ->
                match callers.TryGetValue called.Id with
                | true, all -> all.Add method.Id |> ignore
                | _ -> callers[called.Id] <- HashSet [ method.Id ]
            | Op.Again _ ->
                match callers.TryGetValue method.Id with
                | true, all -> all.Add method.Id |> ignore
                | _ -> callers[method.Id] <- HashSet [ method.Id ]
            | _ -> ())
    let waiting = Queue<int>(methods |> List.map _.Id)
    let isWaiting = HashSet<int>(waiting)
    while waiting.Count > 0 do
        let method = known[waiting.Dequeue()]
        isWaiting.Remove method.Id |> ignore
        let found = taken owned method method.Body
        let own =
            method.Parameters
            |> List.filter (fun it -> isMarkable it.Type && found.Contains it.Local)
            |> List.map _.Local
            |> Set.ofList
        if own <> owned[method.Id] then
            owned[method.Id] <- own
            match callers.TryGetValue method.Id with
            | true, all ->
                for caller in all do
                    if isWaiting.Add caller then waiting.Enqueue caller
            | _ -> ()
    owned

/// The lowest number of a local. `Flat` made some up too, and those of this step must not be the same.
let private lowestIn (methods: Method list) =
    let mutable lowest = 0
    let see (parameters: Parameter list) =
        for parameter in parameters do
            lowest <- min lowest parameter.Local
    for method in methods do
        see method.Captures
        see method.Parameters
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Let(parameter, _, _) -> see [ parameter ]
            | Op.Match(_, _, branches) -> List.iter (fst >> see) branches
            // every other form: it gives no value a name.
            | _ -> ())
    lowest

/// The program with marks.
let run (program: Program) : Program =
    let owned = ownedIn program.Methods
    let lastId = program.Methods |> List.map _.Id |> List.fold max 0
    let marker = Marker(owned, makersIn program.Methods, lastId, lowestIn program.Methods)
    let made = List<struct (Method * (Code * Set<Local>))>()
    for method in program.Methods do
        made.Add(struct (method, marker.Method(method, None)))
    while marker.Waiting.Count > 0 do
        let version = marker.Waiting.Dequeue()
        made.Add(struct (version.Method, marker.Method(version.Original, Some version.Spare)))
    for struct (method, (body, inheriting)) in made do
        method.Body <- body
        method.Inheriting <- inheriting
        method.IsMarked <- true
    { program with Methods = [ for struct (method, _) in made -> method ] }
