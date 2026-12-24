/// Separates in-process compiled sampling from work that needs a killable worker.
module internal DotElm.Compiler.ChecksBound

open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// A property can be sampled in-process only when its reached definitions build no function-valued data and make no
/// indirect calls. Custom data types made of Int/Bool/unit are safe; anything function-valued runs in a killable child.
/// What is found about a function serves every property that is asked about after it.
let safeToSample (types: Map<GlobalName, TypeDefinition>) (definitions: Map<GlobalName, Definition>) =
    let rec data active =
        function
        | Type.Unit
        | Type.Variable _ -> true
        | kind when kind = ChecksInput.intType || kind = ChecksInput.boolType -> true
        | Type.Function _ -> false
        | Type.Tuple items -> items |> List.forall (data active)
        | Type.Record(fields, None) -> fields |> Map.forall (fun _ t -> data active t)
        | Type.Named(name, given) ->
            if Set.contains name active then
                false
            else
                match Map.tryFind name types with
                | Some d when not d.Cases.IsEmpty ->
                    d.Cases
                    |> List.forall (fun (_, fields) ->
                        fields |> List.forall (Types.instantiate d.Parameters given >> data (Set.add name active)))
                | _ -> true
        | _ -> false
    let kind kind =
        let arguments, result = Arrows.split kind
        List.forall (data Set.empty) (result :: arguments)
    let memo = System.Collections.Generic.Dictionary<GlobalName, bool>()
    let mutable active = Set.empty
    let rec top name =
        if Set.contains name active then
            false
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
        kind expr.Type
        && match expr.Form with
           | Form.Global(name, _) -> name <> current && top name
           | Form.Apply(head, args) ->
               (match head.Form with
                | Form.Global _
                | Form.External _
                | Form.Constructor _
                | Form.Lambda _ -> true
                | _ -> false)
               && all (head :: args)
           | Form.Lambda(parameters, _) ->
               parameters |> List.forall (fun parameter -> data Set.empty parameter.Type)
               && all (Exprs.children expr.Form)
           | Form.Let(group, _) -> not group.Recursive && all (Exprs.children expr.Form)
           | _ -> all (Exprs.children expr.Form)
    fun reached -> reached |> Set.forall top
