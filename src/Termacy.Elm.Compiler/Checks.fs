/// Properties are ordinary exposed Bool definitions under checks/ or tests/.
module Termacy.Elm.Compiler.Checks

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Runtime.Loader
open Termacy.Elm
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate
open Termacy.Elm.Compiler.ChecksInput

[<RequireQualifiedAccess>]
type Verdict = Proved | Refuted | Unknown

type Answer =
    { Property: GlobalName; Verdict: Verdict; Counterexample: string option; Diagnostic: Diagnostic }

type Report = { Answers: Answer list; Replayed: int; Reused: int }

let private arrows kind =
    let rec loop made = function Type.Function(a, b) -> loop (a :: made) b | result -> List.rev made, result
    loop [] kind
let private selected (item: Module) =
    item.Path.Replace('\\', '/').Split('/') |> Array.exists (fun part -> part = "checks" || part = "tests")
let private supported =
    set [ "Elm.Kernel.Basics.add"; "Elm.Kernel.Basics.sub"; "Elm.Kernel.Basics.mul"
          "Elm.Kernel.Basics.idiv"; "Elm.Kernel.Basics.modBy"; "Elm.Kernel.Basics.remainderBy"; "Elm.Kernel.Basics.pow"
          "Elm.Kernel.Basics.not"; "Elm.Kernel.Basics.and"; "Elm.Kernel.Basics.or"; "Elm.Kernel.Basics.xor"
          "Elm.Kernel.Utils.equal"; "Elm.Kernel.Utils.notEqual"; "Elm.Kernel.Utils.lt"; "Elm.Kernel.Utils.gt"
          "Elm.Kernel.Utils.le"; "Elm.Kernel.Utils.ge"; "Elm.Kernel.List.cons" ]

exception private Unsupported of Module * Site * string

let private native = lazy (Library.load [ typeof<Termacy.Elm.Core.Order>.Assembly ])

let private dependencies (trusted: Set<string>) (reviewed: Set<string>) (opaque: Set<GlobalName>) (modules: Map<ModuleId, Module>) (definitions: Map<GlobalName, Definition>) (root: Definition) =
    let reached = HashSet<GlobalName>()
    let active = HashSet<GlobalName>()
    let costs = Dictionary<GlobalName, int>()
    let rec result = function Type.Function(_, rest) -> result rest | kind -> kind
    let isOpaque = function Type.Named(name, _) -> opaque.Contains name | _ -> false
    let rec kind owner site = function
        | Type.Named(name, _) when opaque.Contains name -> ()
        | Type.Named(name, _) when name.Module.Package = "elm/core@1.0.5" && name.Name = "Float" -> raise (Unsupported(owner, site, "Float is not modelled"))
        | Type.Named(_, items) | Type.Tuple items -> List.iter (kind owner site) items
        | Type.Function(a, b) -> kind owner site a; kind owner site b
        | Type.Record(fields, _) -> fields |> Map.iter (fun _ t -> kind owner site t)
        | _ -> ()
    let rec top depth name =
        if active.Contains name then raise (Unsupported(modules[name.Module], definitions[name].Body.Site, "recursion has no established bound"))
        match costs.TryGetValue name with
        | true, cost -> cost
        | _ ->
            active.Add name |> ignore
            reached.Add name |> ignore
            let cost = expr modules[name.Module] depth definitions[name].Body
            costs[name] <- cost
            active.Remove name |> ignore
            cost
    and expr owner depth (item: Expr) =
        if depth > 128 then raise (Unsupported(owner, item.Site, "core nesting exceeds the checker's 128-level work bound"))
        kind owner item.Site item.Type
        let all items =
            (1, items) ||> List.fold (fun cost item ->
                let cost = cost + expr owner (depth + 1) item
                if cost > 20000 then raise (Unsupported(owner, item.Site, "expanded computation exceeds the 20000-expression sampling bound"))
                cost)
        match item.Form with
        | Core.Form.Global(name, _) -> top (depth + 1) name
        | Core.Form.External(view, _) when not (trusted.Contains view) && not (reviewed.Contains view && isOpaque (result item.Type)) ->
            raise (Unsupported(owner, item.Site, $"foreign function {view} is not modelled"))
        | Core.Form.Tuple items | Core.Form.List items -> all items
        | Core.Form.Record fields -> all (List.map snd fields)
        | Core.Form.Update(target, fields) -> all (target :: List.map snd fields)
        | Core.Form.Part(target, _) | Core.Form.Negate target | Core.Form.Lambda(_, target) -> all [ target ]
        | Core.Form.Apply(head, items) -> all (head :: items)
        | Core.Form.If(a, b, c) -> all [ a; b; c ]
        | Core.Form.Let(group, body) ->
            if group.Recursive then raise (Unsupported(owner, item.Site, "local recursion has no established bound"))
            all (body :: List.map (fun (binding: Binding) -> binding.Body) group.Bindings)
        | Core.Form.Match(subject, _, branches) -> all (subject :: List.map (fun (branch: Branch) -> branch.Body) branches)
        | _ -> 1
    let cost = top 0 root.Name
    Set.ofSeq reached, cost

let private diagnostic (owner: Module) site name verdict reason =
    let code, hint =
        match verdict with
        | Verdict.Proved -> "Q001", "Keep this property when changing its dependencies."
        | Verdict.Refuted -> "Q002", "Correct the function or guard its inputs; keep this counterexample as a regression test."
        | Verdict.Unknown -> "Q003", "Simplify the property, add bounds, or check the unsupported dependency separately."
    { Id = $"{owner.Path}:{site}:{code}:{name}"; Code = code; Path = owner.Path; Range = owner.Sites[site]
      Expected = $"{name} returns True without a fault for all its arguments"
      Found = $"{verdict.ToString().ToLowerInvariant()}: {reason}"; Hint = hint; Related = [] }

let private answer owner (definition: Definition) verdict counterexample reason =
    { Property = definition.Name; Verdict = verdict; Counterexample = counterexample
      Diagnostic = diagnostic owner definition.Body.Site definition.Name.Name verdict reason }

let internal confirm (attempt: int64 array -> string option) owner definition plan values =
    match attempt values with
    | Some failure ->
        let example = show plan values
        answer owner definition Verdict.Refuted (Some example) $"{failure}; arguments {example}"
    | None -> answer owner definition Verdict.Unknown None "prover bug: the counterexample did not reproduce in compiled code"

let private wrapper bridge index (owner: Module) (definition: Definition) (plan: Plan) =
    let expr kind form : Expr = { Type = kind; Site = index; Form = form }
    let parameter = { Local = 0; Name = "inputs"; Type = listType }
    let input = { Type = listType; Site = 0; Form = Core.Form.Local(0, []) }
    let body = expr boolType (Core.Form.Apply(expr definition.Body.Type (Core.Form.Global(definition.Name, [])), List.map (decode input) plan.Arguments))
    { Name = { Module = bridge; Name = $"check{index}" }; Quantified = []
      Body = expr (Type.Function(listType, boolType)) (Core.Form.Lambda([ parameter ], body)) }

let private inputs (values: int64 array) =
    let mutable items = ElmList<int64>.Empty
    for value in Array.rev values do items <- ElmList<int64>(value, items)
    items

let private faultText (fault: ElmFault) =
    let struct (line, column) = fault.Start
    $"{fault.Code}: {fault.Found} at {fault.Place}:{line}:{column}"

let private replayImage (image: byte array) home name values =
    let context = new AssemblyLoadContext("check-replay", true)
    use unload = { new IDisposable with member _.Dispose() = context.Unload() }
    use stream = new MemoryStream(image)
    let assembly = context.LoadFromStream stream
    let program = assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage
    let run = assembly.GetType(home).GetMethod(name).CreateDelegate<Func<ElmList<int64>, bool>>()
    try
        program.Start()
        if run.Invoke(inputs values) then None else Some "returned False in compiled code"
    with :? ElmFault as fault -> Some(faultText fault)

/// Every accepted shrink still fails in compiled code; the final replay is independent of that search.
let private shrink (bits: bool array) (attempt: int64 array -> string option) (original: int64 array) =
    let values = Array.copy original
    for index in 0 .. values.Length - 1 do
        let before = values[index]
        let candidates =
            if bits[index] then [ 0L ]
            else
                let rec halves n = if n = 0L then [] else n :: halves (n / 2L)
                0L :: 1L :: -1L :: (halves (before / 2L) |> List.rev)
        let mutable smaller = false
        for candidate in candidates do
            // Never replace a smaller magnitude with a larger one, including MinValue.
            if not smaller && abs (bigint candidate) < abs (bigint before) then
                values[index] <- candidate
                if (attempt values).IsSome then smaller <- true else values[index] <- before
    values

/// Owns cached answers, not generated values or live images. Dependencies are tracked conservatively per core module.
type Checker(library: Library.Library, contents: Map<GlobalName, GlobalName>) =
    let trusted = supported |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)
    /// Reviewed core functions that may produce opaque values; anything else that does is not modelled.
    let reviewed = library.Functions |> Map.keys |> Set.ofSeq |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)
    let foreignTypes =
        library.Types |> Map.toSeq |> Seq.choose (fun (name, kind) -> if Map.tryFind name native.Value.Types = Some kind then None else Some name) |> Set.ofSeq
        |> Set.union (contents |> Map.keys |> Set.ofSeq)
    let cache = Dictionary<GlobalName, (Module list * Map<ModuleId, TypeDefinition list> * bool) * Answer>()
    member _.Run(modules: Map<ModuleId, Module>, ?quick: bool) : Report =
        let quick = defaultArg quick false
        let timing = System.Diagnostics.Stopwatch.StartNew()
        let expired () = quick && timing.ElapsedMilliseconds >= 850L
        let mutable pendingCost = 0
        let z3 = { ChecksZ3.Z3.Path = ChecksZ3.findZ3 (); ChecksZ3.Z3.Timeout = if quick then 150 else 2000 }
        let definitions = modules |> Seq.collect (fun entry -> [ for _, members in entry.Value.Definitions do for item in members -> item.Name, item ]) |> Map.ofSeq
        let typeKey = modules |> Map.map (fun _ item -> item.Types) |> Map.filter (fun _ types -> not types.IsEmpty)
        let inputTypes = typeKey |> Map.values |> Seq.collect id |> Seq.filter (fun t -> not (foreignTypes.Contains t.Name)) |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
        // A type whose constructors are not exported can only be made by a reviewed foreign function; its values are opaque.
        // Int, Float, Char, String and Never have hidden constructors in elm/core too, but are language primitives, not opaque data.
        let primitive (name: GlobalName) =
            name.Module.Package = "elm/core@1.0.5" && List.contains name.Name [ "Int"; "Float"; "Char"; "String"; "Never" ]
        let opaque =
            [ for KeyValue(_, item) in modules do
                for t in item.Types do
                    let hidden = t.Cases |> List.forall (fun (ctor, _) -> not (item.Exports.Contains ctor.Name))
                    if hidden && not (primitive t.Name) && (not t.Cases.IsEmpty || library.Types.ContainsKey t.Name || foreignTypes.Contains t.Name) then t.Name ]
            |> Set.ofList |> Set.union foreignTypes
        let typeMatches = Dictionary<obj, bool>(ReferenceEqualityComparer.Instance)
        let moduleMatches = Dictionary<obj, bool>(ReferenceEqualityComparer.Instance)
        let sameTypes types =
            match typeMatches.TryGetValue types with
            | true, same -> same
            | _ -> let same = unbox<Map<ModuleId, TypeDefinition list>> types = typeKey in typeMatches[types] <- same; same
        let sameModule (item: Module) =
            match moduleMatches.TryGetValue item with
            | true, same -> same
            | _ ->
                let same = match Map.tryFind item.Id modules with Some current -> obj.ReferenceEquals(item, current) || item = current | None -> false
                moduleMatches[item] <- same
                same
        let answers = SortedDictionary<GlobalName, Answer>()
        let pending = ResizeArray<Module * Definition * Plan * Set<GlobalName>>()
        let mutable replayed, reused = 0, 0
        let save (homes: Module list) (result: Answer) = cache[result.Property] <- (homes, typeKey, quick), result; answers[result.Property] <- result
        let homes reached = reached |> Seq.map (fun (name: GlobalName) -> name.Module) |> Seq.distinct |> Seq.map (fun id -> modules[id]) |> List.ofSeq
        for KeyValue(_, owner) in modules do
            if selected owner then
                for _, members in owner.Definitions do
                    for definition in members do
                        let arguments, result = arrows definition.Body.Type
                        if owner.Exports.Contains definition.Name.Name && result = boolType then
                            match cache.TryGetValue definition.Name with
                            | true, ((before, types, wasQuick), result) when (quick || not wasQuick || result.Verdict <> Verdict.Unknown) && sameTypes types && before |> List.forall sameModule ->
                                reused <- reused + 1
                                answers[definition.Name] <- result
                            | _ ->
                                try
                                    if expired () then raise (Unsupported(owner, definition.Body.Site, "quick request time budget exhausted"))
                                    let reached, cost = dependencies trusted reviewed opaque modules definitions definition
                                    if not definition.Quantified.IsEmpty then raise (Unsupported(owner, definition.Body.Site, "polymorphic property: add a concrete annotation"))
                                    match make inputTypes arguments with
                                    | Error reason -> raise (Unsupported(owner, definition.Body.Site, reason))
                                    | Ok plan ->
                                        if quick && (cost > 200 || plan.Bits.Length > 8 || pendingCost + cost + plan.Bits.Length * 8 > 15000) then
                                            raise (Unsupported(owner, definition.Body.Site, "quick request compilation-work budget exhausted; use a full check"))
                                        pendingCost <- pendingCost + cost + plan.Bits.Length * 8
                                        pending.Add(owner, definition, plan, reached)
                                with Unsupported(at, site, reason) ->
                                    let result = { answer owner definition Verdict.Unknown None reason with Diagnostic = diagnostic at site definition.Name.Name Verdict.Unknown reason }
                                    save (modules |> Map.values |> List.ofSeq) result
        if pending.Count > 0 then
            let mutable bridge = { Package = "app"; Name = [ "TermacyChecks" ] }
            while modules.ContainsKey bridge do bridge <- { bridge with Name = [ bridge.Name.Head + "_" ] }
            let wrappers = pending |> Seq.mapi (fun index (owner, definition, plan, _) -> wrapper bridge index owner definition plan) |> List.ofSeq
            let equalScheme = { Variables = [ { Id = 0; Constraint = Constraint.Any; RecordOnly = false } ]; Body = Type.Function(Type.Variable 0, Type.Function(Type.Variable 0, boolType)) }
            let consScheme = { Variables = [ { Id = 0; Constraint = Constraint.Any; RecordOnly = false } ]; Body = Type.Function(Type.Variable 0, Type.Function(Type.Named({ Module = { Package = "elm/core@1.0.5"; Name = [ "List" ] }; Name = "List" }, [ Type.Variable 0 ]), Type.Named({ Module = { Package = "elm/core@1.0.5"; Name = [ "List" ] }; Name = "List" }, [ Type.Variable 0 ]))) }
            let adapter : Module =
                { Id = bridge; Path = "checks"; Sites = pending |> Seq.map (fun (owner, definition, _, _) -> owner.Sites[definition.Body.Site]) |> Array.ofSeq
                  Types = []; Definitions = [ false, wrappers ]; Exports = wrappers |> List.map (fun d -> d.Name.Name) |> Set.ofList
                  Externals = Map.ofList [ "Elm.Kernel.Utils.equal", equalScheme; "Elm.Kernel.List.cons", consScheme ] }
            let reached = pending |> Seq.map (fun (_, _, _, reached) -> reached) |> Set.unionMany
            // Unrelated eager values must not execute during a check, especially unknown foreign code.
            let sliced = modules |> Map.map (fun _ item ->
                { item with
                    Definitions = item.Definitions |> List.choose (fun (recursive, members) ->
                        let members = members |> List.filter (fun d -> reached.Contains d.Name)
                        if members.IsEmpty then None else Some(recursive, members)) })
            let compiled = Emit.run "PropertyChecks" library contents (sliced.Add(bridge, adapter)) (List.map (fun (d: Definition) -> d.Name) wrappers) None
            let unavailable reason =
                for owner, definition, _, reached in pending do save (homes reached) (answer owner definition Verdict.Unknown None reason)
            match compiled with
            | Error problems -> unavailable ("compiled replay could not link: " + String.Join("; ", problems))
            | Ok image ->
                let context = new AssemblyLoadContext("checks", true)
                use unload = { new IDisposable with member _.Dispose() = context.Unload() }
                try
                    use stream = new MemoryStream(image)
                    let assembly = context.LoadFromStream stream
                    let start = assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage
                    let runs = Array.init pending.Count (fun index -> assembly.GetType(bridge.Name.Head).GetMethod($"check{index}").CreateDelegate<Func<ElmList<int64>, bool>>())
                    let initializationFailed = try start.Start(); false with :? ElmFault -> true
                    for index in 0 .. pending.Count - 1 do
                        let owner, definition, plan, reached = pending[index]
                        let run = runs[index]
                        let isolated = lazy (
                            let own = sliced |> Map.map (fun _ item ->
                                { item with
                                    Definitions = item.Definitions |> List.choose (fun (recursive, members) ->
                                        let keep = members |> List.filter (fun d -> reached.Contains d.Name)
                                        if keep.IsEmpty then None else Some(recursive, keep)) })
                            let adapter = { adapter with Definitions = [ false, [ wrappers[index] ] ] }
                            Emit.run "PropertyReplay" library contents (own.Add(bridge, adapter)) [ wrappers[index].Name ] None)
                        let attempt (values: int64 array) =
                            if initializationFailed then
                                match isolated.Value with
                                | Ok image -> replayImage image bridge.Name.Head wrappers[index].Name.Name values
                                | Error problems -> invalidOp (String.Join("; ", problems))
                            else
                                try if run.Invoke(inputs values) then None else Some "returned False in compiled code"
                                with :? ElmFault as fault -> Some(faultText fault)
                        let edge = [| 0L; 1L; -1L; Int64.MinValue; Int64.MaxValue; 2L; -2L |]
                        let random = Random 0
                        let mutable trial = 0
                        let mutable found = None
                        while trial < 64 && found.IsNone && not (expired ()) do
                            let values = plan.Bits |> Array.mapi (fun slot bit ->
                                if bit then int64 ((trial + slot) % 2)
                                elif trial < edge.Length then edge[(trial + slot) % edge.Length]
                                else random.NextInt64(Int64.MinValue, Int64.MaxValue))
                            match attempt values with Some failure -> found <- Some(values, failure) | None -> ()
                            trial <- trial + 1
                        let mutable result = answer owner definition Verdict.Unknown None "testing is not a proof"
                        if found.IsNone then
                            if expired () then
                                result <- answer owner definition Verdict.Unknown None "quick request time budget exhausted"
                            else
                                // The in-process Boolean-diagram solver answers the common laws at
                                // sampling speed, so 1,000 fresh laws still fit the quick gate. z3 is
                                // the fallback for the realistic rules that exhaust its diagram
                                // budget, not for unsupported meanings such as Float or recursion.
                                match ChecksSymbolic.solve (if quick then 6000 else 30000) trusted reviewed opaque definitions definition plan expired with
                                | ChecksSymbolic.Valid when not plan.Bounded -> result <- answer owner definition Verdict.Proved None "all signed 64-bit inputs and all constructors; reduced Boolean diagrams include every overflow path"
                                | ChecksSymbolic.Valid -> result <- answer owner definition Verdict.Unknown None "bounded check passed for lists of length 0..3, not a proof for all lists"
                                | ChecksSymbolic.Counterexample values ->
                                    match attempt values with
                                    | Some failure -> found <- Some(values, failure)
                                    | None -> result <- answer owner definition Verdict.Unknown None "prover bug: symbolic counterexample did not reproduce in compiled code"
                                | ChecksSymbolic.Incomplete(_, _, reason) when reason.StartsWith("Boolean diagram work", StringComparison.Ordinal) ->
                                    match ChecksZ3.solve z3 trusted reviewed opaque definitions definition plan with
                                    | ChecksZ3.Valid when not plan.Bounded -> result <- answer owner definition Verdict.Proved None "all signed 64-bit inputs and all constructors; z3 checked bit-vector overflow"
                                    | ChecksZ3.Valid -> result <- answer owner definition Verdict.Unknown None "bounded check passed for lists of length 0..3, not a proof for all lists"
                                    | ChecksZ3.Counterexample values ->
                                        match attempt values with
                                        | Some failure -> found <- Some(values, failure)
                                        | None -> result <- answer owner definition Verdict.Unknown None "prover bug: symbolic counterexample did not reproduce in compiled code"
                                    | ChecksZ3.Incomplete(name, site, reason) ->
                                        let at = match Map.tryFind name.Module modules with Some found -> found | None -> owner
                                        result <- { answer owner definition Verdict.Unknown None reason with Diagnostic = diagnostic at site definition.Name.Name Verdict.Unknown reason }
                                | ChecksSymbolic.Incomplete(name, site, reason) ->
                                    let at = match Map.tryFind name.Module modules with Some found -> found | None -> owner
                                    result <- { answer owner definition Verdict.Unknown None reason with Diagnostic = diagnostic at site definition.Name.Name Verdict.Unknown reason }
                        match found with
                        | Some(values, _) ->
                            let smaller = if expired () then values else shrink plan.Bits attempt values
                            result <- confirm attempt owner definition plan smaller
                            if result.Verdict = Verdict.Refuted then replayed <- replayed + 1
                        | None -> ()
                        save (homes reached) result
                with error -> unavailable ("compiled check unavailable: " + error.Message)
        for key in cache.Keys |> Array.ofSeq do if not (answers.ContainsKey key) then cache.Remove key |> ignore
        { Answers = answers.Values |> List.ofSeq; Replayed = replayed; Reused = reused }

let text (report: Report) = report.Answers |> List.map _.Diagnostic |> Diagnostics.text
let json lineAt (report: Report) = report.Answers |> List.map _.Diagnostic |> Diagnostics.json lineAt
