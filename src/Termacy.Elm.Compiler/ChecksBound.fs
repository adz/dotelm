/// Separates in-process compiled sampling from work that needs a killable worker.
module internal Termacy.Elm.Compiler.ChecksBound

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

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
