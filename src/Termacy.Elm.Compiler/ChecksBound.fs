/// A recursive call is admitted only when one fixed list argument is a strict tail on every call.
module internal Termacy.Elm.Compiler.ChecksBound

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

let private list = function
    | Type.Named(name, _) -> name.Module.Package = "elm/core@1.0.5" && name.Module.Name = [ "List" ] && name.Name = "List"
    | _ -> false

/// A property can be sampled in-process only when its reached definitions build no function-valued data and make no
/// indirect calls. Custom data types made of Int/Bool/unit are safe; anything function-valued runs in a killable child.
let safeToSample (types: Map<GlobalName, TypeDefinition>) (definitions: Map<GlobalName, Definition>) reached =
    let rec data active = function
        | Type.Unit | Type.Variable _ -> true
        | kind when kind = ChecksInput.intType || kind = ChecksInput.boolType -> true
        | Type.Function _ -> false
        | Type.Tuple items -> items |> List.forall (data active)
        | Type.Record(fields, None) -> fields |> Map.forall (fun _ t -> data active t)
        | Type.Named(name, given) ->
            if Set.contains name active then false
            else
                match Map.tryFind name types with
                | Some d when not d.Cases.IsEmpty ->
                    d.Cases |> List.forall (fun (_, fields) -> fields |> List.forall (Types.instantiate d.Parameters given >> data (Set.add name active)))
                | _ -> true
        | _ -> false
    let rec kind = function Type.Function(a, b) -> data Set.empty a && kind b | t -> data Set.empty t
    let memo = System.Collections.Generic.Dictionary<GlobalName, bool>()
    let mutable active = Set.empty
    let rec top name =
        if Set.contains name active then false
        else
            match memo.TryGetValue name with
            | true, result -> result
            | _ ->
                active <- Set.add name active
                let result = safe name definitions[name].Body
                active <- Set.remove name active
                memo[name] <- result
                result
    and safe current (expr: Expr) =
        let all items = items |> List.forall (safe current)
        kind expr.Type &&
        match expr.Form with
        | Form.Global(name, _) -> name <> current && top name
        | Form.Apply(head, args) ->
            (match head.Form with Form.Global _ | Form.External _ | Form.Constructor _ | Form.Lambda _ -> true | _ -> false) && all (head :: args)
        | Form.Lambda(parameters, body) -> parameters |> List.forall (fun p -> data Set.empty p.Type) && all [ body ]
        | Form.Tuple items | Form.List items -> all items
        | Form.Record fields -> all (List.map snd fields)
        | Form.Update(target, fields) -> all (target :: List.map snd fields)
        | Form.Part(target, _) | Form.Negate target -> all [ target ]
        | Form.If(a, b, c) -> all [ a; b; c ]
        | Form.Let(group, body) -> not group.Recursive && all (body :: List.map (fun (b: Binding) -> b.Body) group.Bindings)
        | Form.Match(subject, _, branches) -> all (subject :: List.map (fun (b: Branch) -> b.Body) branches)
        | _ -> true
    reached |> Set.forall top

let structural (definition: Definition) =
    match definition.Body.Form with
    | Form.Lambda(parameters, body) ->
        parameters |> List.mapi (fun i p -> i, p) |> List.exists (fun (decreasing, parameter) ->
            if not (list parameter.Type) then false
            else
                let rec origin roots smaller (item: Expr) =
                    match item.Form with
                    | Form.Local(id, _) -> if smaller |> Set.contains id then 2 elif roots |> Set.contains id then 1 else 0
                    | Form.Part(value, Step.Tail) when origin roots smaller value > 0 -> 2
                    | _ -> 0
                let rec fromPlace parent = function
                    | Place.Subject -> parent
                    | Place.Part(at, Step.Tail, _) when fromPlace parent at > 0 -> 2
                    | _ -> 0
                let rec walk roots smaller (item: Expr) =
                    let all items = List.forall (walk roots smaller) items
                    match item.Form with
                    | Form.Global(name, _) when name = definition.Name -> false
                    | Form.Apply({ Form = Form.Global(name, _) }, args) when name = definition.Name ->
                        args.Length > decreasing && origin roots smaller args[decreasing] = 2 && all args
                    | Form.Apply(head, args) -> all (head :: args)
                    | Form.Tuple items | Form.List items -> all items
                    | Form.Record fields -> all (List.map snd fields)
                    | Form.Update(target, fields) -> all (target :: List.map snd fields)
                    | Form.Part(target, _) | Form.Negate target | Form.Lambda(_, target) -> all [ target ]
                    | Form.If(a, b, c) -> all [ a; b; c ]
                    | Form.Let(group, body) -> not group.Recursive && all (body :: List.map (fun (b: Binding) -> b.Body) group.Bindings)
                    | Form.Match(subject, tree, branches) ->
                        let rec leaves = function
                            | Tree.Leaf(index, places) -> [ index, places ]
                            | Tree.Switch(_, cases, otherwise) -> (cases |> List.collect (snd >> leaves)) @ (otherwise |> Option.map leaves |> Option.defaultValue [])
                        walk roots smaller subject &&
                        (leaves tree |> List.forall (fun (index, places) ->
                            let branch = branches[index]
                            let innerRoots, innerSmaller =
                                List.zip branch.Parameters places |> List.fold (fun (roots, smaller) (p, place) ->
                                    match fromPlace (origin roots smaller subject) place with
                                    | 1 -> Set.add p.Local roots, smaller
                                    | 2 -> roots, Set.add p.Local smaller
                                    | _ -> roots, smaller) (roots, smaller)
                            walk innerRoots innerSmaller branch.Body))
                    | _ -> true
                walk (Set.singleton parameter.Local) Set.empty body)
    | _ -> false
