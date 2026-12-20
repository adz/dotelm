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
type Verdict =
    | Proved
    | Refuted
    | Unknown

type Answer =
    { Property: GlobalName
      Verdict: Verdict
      Counterexample: string option
      Diagnostic: Diagnostic
      Samples: int
      Bound: int option }

type Report =
    { Answers: Answer list
      Replayed: int
      Reused: int
      Notice: string option }

type private Trial =
    | Passed
    | Discarded
    | Failed of string
    | Unavailable of string

type private Slot =
    { Owner: Module
      Definition: Definition
      Plan: Plan
      Reached: Set<GlobalName>
      mutable Samples: int
      mutable Accepted: int
      mutable Result: Answer option
      mutable NeedsZ3: bool
      Attempt: int64 array -> Trial
      mutable Random: Random }

let private withNotices (modules: Map<ModuleId, Module>) (report: Report) =
    let notices =
        Conditions.notices (modules.Values |> Seq.map (fun owner -> owner.Path, owner.SourceText))

    let notices = (report.Notice |> Option.toList) @ notices

    { report with
        Notice =
            if notices.IsEmpty then
                None
            else
                Some(String.concat "\n" notices) }

let private arrows = Arrows.split

let private selected (item: Module) =
    item.Path.Replace('\\', '/').Split('/')
    |> Array.exists (fun part -> part = "checks" || part = "tests")

let private supported = ChecksPrimitives.views

exception private Unsupported of Module * Site * string

let private native = lazy (Library.load [ typeof<Termacy.Elm.Core.Order>.Assembly ])

let private dependencies
    (trusted: Set<string>)
    (reviewed: Set<string>)
    (opaque: Set<GlobalName>)
    (modules: Map<ModuleId, Module>)
    (definitions: Map<GlobalName, Definition>)
    (root: Definition)
    (known: Set<GlobalName>)
    =
    let reached = HashSet<GlobalName>()
    let active = HashSet<GlobalName>()
    let costs = Dictionary<GlobalName, int>()

    let isOpaque =
        function
        | Type.Named(name, _) -> opaque.Contains name
        | _ -> false

    let rec kind owner site =
        function
        | Type.Named(name, _) when opaque.Contains name -> ()
        | Type.Named(_, items)
        | Type.Tuple items -> List.iter (kind owner site) items
        | Type.Function(a, b) ->
            kind owner site a
            kind owner site b
        | Type.Record(fields, _) -> fields |> Map.iter (fun _ t -> kind owner site t)
        | _ -> ()

    let rec top depth name =
        match costs.TryGetValue name with
        | _ when known.Contains name -> 0
        | _ when active.Contains name -> 4
        // A reached definition is compiled and symbolically evaluated once, however many
        // places reference it, so repeated references add only their own node to the work.
        | true, _ -> 1
        | _ ->
            active.Add name |> ignore
            reached.Add name |> ignore
            let cost = expr modules[name.Module] depth definitions[name].Body
            costs[name] <- cost
            active.Remove name |> ignore
            cost

    and expr owner depth (item: Expr) =
        if depth > 128 then
            raise (Unsupported(owner, item.Site, "core nesting exceeds the checker's 128-level work bound"))

        kind owner item.Site item.Type

        let all items =
            (1, items)
            ||> List.fold (fun cost item ->
                let cost = cost + expr owner (depth + 1) item

                if cost > 20000 then
                    raise (
                        Unsupported(
                            owner,
                            item.Site,
                            "expanded computation exceeds the 20000-expression sampling bound"
                        )
                    )

                cost)

        match item.Form with
        | Core.Form.Global(name, _) -> top (depth + 1) name
        | Core.Form.External(view, _) when
            not (trusted.Contains view)
            && not (reviewed.Contains view && isOpaque (snd (Arrows.split item.Type)))
            ->
            raise (Unsupported(owner, item.Site, $"foreign function {view} is not modelled"))
        | _ -> all (Exprs.children item.Form)

    let cost = top 0 root.Name
    Set.ofSeq reached, cost

let private diagnostic (owner: Module) site name verdict reason =
    let code, hint =
        match verdict with
        | Verdict.Proved -> "Q001", "Keep this property when changing its dependencies."
        | Verdict.Refuted ->
            "Q002", "Correct the function or guard its inputs; keep this counterexample as a regression test."
        | Verdict.Unknown ->
            "Q003", "Simplify the property, add bounds, or check the unsupported dependency separately."

    { Id = $"{owner.Path}:{site}:{code}:{name}"
      Code = code
      Path = owner.Path
      Range = owner.Sites[site]
      Expected = $"{name} returns True without a fault for all its arguments"
      Found = $"{verdict.ToString().ToLowerInvariant()}: {reason}"
      Hint = hint
      Related = [] }

let private answer owner (definition: Definition) verdict counterexample reason =
    { Property = definition.Name
      Verdict = verdict
      Counterexample = counterexample
      Samples = 0
      Bound = None
      Diagnostic = diagnostic owner definition.Body.Site definition.Name.Name verdict reason }

let private bounded owner definition =
    let result =
        answer
            owner
            definition
            Verdict.Unknown
            None
            "proved up to 3 list elements (bounded); not a proof for arbitrary lists"

    { result with
        Bound = Some 3
        Diagnostic =
            { result.Diagnostic with
                Code = "Q004"
                Id = result.Diagnostic.Id.Replace(":Q003:", ":Q004:") } }

let private quoteCondition (modules: Map<ModuleId, Module>) (answer: Answer) =
    let condition =
        modules
        |> Map.values
        |> Seq.tryPick (fun owner ->
            let postcondition =
                owner.Conditions
                |> List.tryPick (fun condition ->
                    let name = condition.Function.Name + "/ensures" + string condition.Number

                    if
                        condition.Kind = Ensures
                        && condition.Function.Module = answer.Property.Module
                        && name = answer.Property.Name
                    then
                        Some(condition.Range, condition.Text)
                    else
                        None)

            let invariant =
                owner.Invariants
                |> List.tryPick (fun invariant ->
                    let qualified =
                        String.concat "." (invariant.Definition.Name.Module.Name @ [ invariant.Definition.Name.Name ])

                    let labels =
                        [ invariant.Definition.Name.Name
                          qualified
                          invariant.Definition.Name.Module.Package + "::" + qualified ]

                    if
                        labels
                        |> List.exists (fun label ->
                            answer.Property.Name.EndsWith("/" + label, StringComparison.Ordinal))
                    then
                        Some(owner.Sites[invariant.Definition.Body.Site], invariant.Text)
                    else
                        None)

            postcondition
            |> Option.orElse invariant
            |> Option.map (fun (range, text) -> owner.Path, range, text))

    match condition with
    | Some(path, range, text) ->
        let quote = "; condition: `" + text + "`"

        { answer with
            Diagnostic =
                { answer.Diagnostic with
                    Path = path
                    Range = range
                    Found =
                        if answer.Diagnostic.Found.EndsWith(quote, StringComparison.Ordinal) then
                            answer.Diagnostic.Found
                        else
                            answer.Diagnostic.Found + quote } }
    | None -> answer

/// The words an answer can carry. Q001 and Q002 keep their meaning; each other
/// outcome has its own code so a caller never reads a reason to tell them apart.
let private finish (result: Answer) =
    let code, word, hint =
        match result.Verdict with
        | Verdict.Proved -> "Q001", "proved", "Keep this property when changing its dependencies."
        | Verdict.Refuted ->
            "Q002", "fails", "Correct the function or guard its inputs; keep this counterexample as a regression test."
        | Verdict.Unknown ->
            let found = result.Diagnostic.Found

            if found.Contains "prover bug" then
                "Q003", "unknown", "Report the prover bug; the sampled cases are not a proof."
            elif
                found.Contains "quick request time budget exhausted"
                || found.Contains "quick request compilation-work budget exhausted"
            then
                "Q005", "still checking", "Run a full check to settle this property."
            elif result.Samples = 0 then
                "Q006", "not checked", "Fix the source or the request, then run the check again."
            else
                "Q004", "tested, not proved", "Add a proof, bounds, or induction; the sampled cases are not a proof."

    let reason =
        match result.Diagnostic.Found.IndexOf ": " with
        | -1 -> result.Diagnostic.Found
        | colon -> result.Diagnostic.Found.Substring(colon + 2)
    // A specific hint (for example from a rule or contract problem) outranks the word's default.
    let hint =
        if
            result.Verdict = Verdict.Unknown
            && result.Diagnostic.Hint
               <> "Simplify the property, add bounds, or check the unsupported dependency separately."
        then
            result.Diagnostic.Hint
        else
            hint

    let replace (code: string) (id: string) =
        id
            .Replace(":Q003:", ":" + code + ":")
            .Replace(":Q004:", ":" + code + ":")
            .Replace(":Q005:", ":" + code + ":")
            .Replace(":Q006:", ":" + code + ":")

    { result with
        Diagnostic =
            { result.Diagnostic with
                Code = code
                Id = replace code result.Diagnostic.Id
                Hint = hint
                Found = $"{word}: {reason}" } }

let private coverage (plan: Plan) samples accepted =
    let assumptions =
        if accepted = 0 then
            "none met the assumptions"
        else
            $"{accepted} met assumptions"

    let size =
        if plan.Sizes.Length = 0 then
            ""
        else
            $"; size reached {plan.Sizes |> Array.take (min samples plan.Sizes.Length) |> Array.fold max 0}"

    $"; {samples} generated cases ran; {assumptions}{size}"

let internal confirm (attempt: int64 array -> string option) owner definition plan values =
    match attempt values with
    | Some failure ->
        let example = show plan values

        let reason =
            if example = "" then
                failure
            else
                $"{failure}; arguments {example}"

        answer owner definition Verdict.Refuted (if example = "" then None else Some example) reason
    | None ->
        answer owner definition Verdict.Unknown None "prover bug: the counterexample did not reproduce in compiled code"

let private confirmTrial attempt owner definition plan values =
    match attempt values with
    | Unavailable reason -> answer owner definition Verdict.Unknown None reason
    | Failed text -> confirm (fun _ -> Some text) owner definition plan values
    | Passed
    | Discarded -> confirm (fun _ -> None) owner definition plan values

let internal wrapper bridge index (owner: Module) (definition: Definition) (plan: Plan) =
    let expr kind form : Expr =
        { Type = kind
          Site = index
          Form = form }

    let parameter =
        { Local = 0
          Name = "inputs"
          Type = listType }

    let input =
        { Type = listType
          Site = 0
          Form = Core.Form.Local(0, []) }

    let body =
        expr
            boolType
            (Core.Form.Apply(
                expr definition.Body.Type (Core.Form.Global(definition.Name, [])),
                List.map (decode input) plan.Arguments
            ))

    { Name =
        { Module = bridge
          Name = $"check{index}" }
      Quantified = []
      Body = expr (Type.Function(listType, boolType)) (Core.Form.Lambda([ parameter ], body)) }

let private eligibility bridge index owner definition plan premise rules =
    let adapter = wrapper bridge index owner definition plan

    let body =
        match adapter.Body.Form with
        | Core.Form.Lambda(parameters, body) ->
            match body.Form with
            | Core.Form.Apply(_, arguments) ->
                let truth =
                    { body with
                        Form = Core.Form.Constant(Constant.Bool true) }

                let input =
                    { Type = listType
                      Site = index
                      Form = Core.Form.Local(parameters.Head.Local, []) }

                let checks =
                    (premise
                     |> Option.map (fun premise ->
                         { body with
                             Form = Core.Form.Apply(premise, arguments) })
                     |> Option.toList)
                    @ (ChecksInput.functionRuleOutputs rules plan
                       |> List.collect (fun (shape, rules) ->
                           rules
                           |> List.map (fun rule ->
                               { body with
                                   Form = Core.Form.Apply(rule, [ ChecksInput.decode input shape ]) })))

                let condition =
                    List.foldBack
                        (fun condition rest ->
                            { body with
                                Form =
                                    Core.Form.If(
                                        condition,
                                        rest,
                                        { body with
                                            Form = Core.Form.Constant(Constant.Bool false) }
                                    ) })
                        checks
                        truth

                { adapter.Body with
                    Form = Core.Form.Lambda(parameters, condition) }
            | _ -> failwith "input adapter application"
        | _ -> failwith "input adapter lambda"

    { adapter with
        Name =
            { adapter.Name with
                Name = adapter.Name.Name + "_eligible" }
        Body = body }

let private inputs (values: int64 array) =
    let mutable items = ElmList<int64>.Empty

    for value in Array.rev values do
        items <- ElmList<int64>(value, items)

    items

let private faultText (fault: ElmFault) =
    let struct (line, column) = fault.Start
    $"{fault.Code}: {fault.Found} at {fault.Place}:{line}:{column}"

let private replayImage (image: byte array) home name values =
    let context = new AssemblyLoadContext("check-replay", true)

    use unload =
        { new IDisposable with
            member _.Dispose() = context.Unload() }

    use stream = new MemoryStream(image)
    let assembly = context.LoadFromStream stream

    let program =
        assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage

    let run =
        assembly.GetType(home).GetMethod(name).CreateDelegate<Func<ElmList<int64>, bool>>()

    let guard = assembly.GetType(home).GetMethod(name + "_eligible")

    let guard =
        if isNull guard then
            None
        else
            Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())

    try
        program.Start()
        let values = inputs values

        let admissible =
            try
                guard |> Option.forall (fun g -> g.Invoke values)
            with :? ElmFault ->
                false

        if not admissible then Some ChecksReplay.discarded
        elif run.Invoke values then None
        else Some "returned False in compiled code"
    with :? ElmFault as fault ->
        Some(faultText fault)

/// Every accepted shrink still fails in compiled code; the final replay is independent of that search.
let private shrink (plan: Plan) (attempt: int64 array -> string option) (original: int64 array) expired =
    let values = Array.copy original
    let mutable changed = true
    let mutable trials = 0

    while changed && trials < 1024 && not (expired ()) do
        changed <- false

        for index in 0 .. values.Length - 1 do
            let before = values[index]

            let candidates =
                if index = 0 && plan.Sizes.Length > 0 then
                    [ 0L .. before - 1L ]
                elif plan.Bits[index] then
                    [ 0L ]
                else
                    let rec halves n =
                        if n = 0L then [] else n :: halves (n / 2L)

                    0L :: 1L :: -1L :: (halves (before / 2L) |> List.rev)

            let mutable smaller = false

            for candidate in candidates do
                // Each accepted step decreases shape rank or magnitude; retry shapes after payloads change.
                if
                    not smaller
                    && trials < 1024
                    && not (expired ())
                    && abs (bigint candidate) < abs (bigint before)
                then
                    trials <- trials + 1
                    values[index] <- candidate

                    if (attempt values).IsSome then
                        smaller <- true
                        changed <- true
                    else
                        values[index] <- before

    values

/// Owns cached answers, not generated values or live images. Dependencies are tracked conservatively per core module.
type Checker(library: Library.Library, contents: Map<GlobalName, GlobalName>, ?clock: unit -> int64) =
    let clock = defaultArg clock (fun () -> Environment.TickCount64)

    let trusted =
        supported
        |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)

    /// Reviewed core functions that may produce opaque values; anything else that does is not modelled.
    let reviewed =
        library.Functions
        |> Map.keys
        |> Set.ofSeq
        |> Set.filter (fun view -> Map.tryFind view library.Functions = Map.tryFind view native.Value.Functions)

    let foreignTypes =
        library.Types
        |> Map.toSeq
        |> Seq.choose (fun (name, kind) ->
            if Map.tryFind name native.Value.Types = Some kind then
                None
            else
                Some name)
        |> Set.ofSeq
        |> Set.union (contents |> Map.keys |> Set.ofSeq)

    let cache =
        Dictionary<GlobalName, (Module list * Map<ModuleId, TypeDefinition list> * bool) * Answer>()

    member private _.RunCore
        (
            modules: Map<ModuleId, Module>,
            forced: Set<GlobalName>,
            assumptions: Map<GlobalName, Expr>,
            inputRules: Map<Type, Expr list>,
            ?quick: bool
        ) : Report =
        let quick = defaultArg quick false
        let started = clock ()
        let expired () = quick && clock () - started >= 850L
        let mutable pendingCost = 0

        let z3 =
            { ChecksZ3.Z3.Path = ChecksZ3.findZ3 ()
              ChecksZ3.Z3.Timeout = if quick then 150 else 2000 }

        let definitions =
            modules
            |> Map.values
            |> Seq.collect Definitions.ofModule
            |> Seq.map (fun d -> d.Name, d)
            |> Map.ofSeq

        let typeKey =
            modules
            |> Map.map (fun _ item -> item.Types)
            |> Map.filter (fun _ types -> not types.IsEmpty)

        let producers =
            lazy
                (definitions
                 |> Map.filter (fun name _ -> modules[name.Module].Exports.Contains name.Name))

        let inputTypes =
            typeKey
            |> Map.values
            |> Seq.collect id
            |> Seq.filter (fun t -> not (foreignTypes.Contains t.Name))
            |> Seq.map (fun t -> t.Name, t)
            |> Map.ofSeq
        // A type whose constructors are not exported can only be made by a reviewed foreign function; its values are opaque.
        // Int, Float, Char, String and Never have hidden constructors in elm/core too, but are language primitives, not opaque data.
        let primitive (name: GlobalName) =
            Language.primitive name |> Option.exists ((<>) Primitive.List)
            || (Language.isCorePackage name.Module.Package
                && name.Module.Name = [ "Basics" ]
                && name.Name = "Never")

        let opaque =
            [ for KeyValue(_, item) in modules do
                  for t in item.Types do
                      let hidden =
                          t.Cases |> List.forall (fun (ctor, _) -> not (item.Exports.Contains ctor.Name))

                      if
                          hidden
                          && not (primitive t.Name)
                          && (not t.Cases.IsEmpty
                              || library.Types.ContainsKey t.Name
                              || foreignTypes.Contains t.Name)
                      then
                          t.Name ]
            |> Set.ofList
            |> Set.union foreignTypes

        let functionBasis plan =
            if ChecksInput.functionResults plan |> List.isEmpty then
                ""
            else
                "; passed functions are arbitrary total extensional functions"

        let typeMatches = Dictionary<obj, bool>(ReferenceEqualityComparer.Instance)
        let moduleMatches = Dictionary<obj, bool>(ReferenceEqualityComparer.Instance)

        let sameTypes types =
            match typeMatches.TryGetValue types with
            | true, same -> same
            | _ ->
                let same = unbox<Map<ModuleId, TypeDefinition list>> types = typeKey in
                typeMatches[types] <- same
                same

        let sameModule (item: Module) =
            match moduleMatches.TryGetValue item with
            | true, same -> same
            | _ ->
                let same =
                    match Map.tryFind item.Id modules with
                    | Some current -> obj.ReferenceEquals(item, current) || item = current
                    | None -> false

                moduleMatches[item] <- same
                same

        let answers = SortedDictionary<GlobalName, Answer>()
        let pending = ResizeArray<Module * Definition * Plan * Set<GlobalName>>()
        let workCosts = Dictionary<GlobalName, int>()
        let mutable replayed, reused = 0, 0

        let save (homes: Module list) (result: Answer) =
            cache[result.Property] <- (homes, typeKey, quick), result
            answers[result.Property] <- result

        let homes reached =
            reached
            |> Seq.map (fun (name: GlobalName) -> name.Module)
            |> Seq.distinct
            |> Seq.map (fun id -> modules[id])
            |> List.ofSeq

        for KeyValue(_, owner) in modules do
            if selected owner || forced |> Set.exists (fun name -> name.Module = owner.Id) then
                for _, members in owner.Definitions do
                    for definition in members do
                        let arguments, result = arrows definition.Body.Type

                        if
                            (selected owner || forced.Contains definition.Name)
                            && owner.Exports.Contains definition.Name.Name
                            && result = boolType
                        then
                            match cache.TryGetValue definition.Name with
                            | true, ((before, types, wasQuick), result) when
                                (quick || not wasQuick || result.Verdict <> Verdict.Unknown)
                                && sameTypes types
                                && before |> List.forall sameModule
                                ->
                                reused <- reused + 1
                                answers[definition.Name] <- result
                            | _ ->
                                try
                                    if expired () then
                                        raise (
                                            Unsupported(
                                                owner,
                                                definition.Body.Site,
                                                "quick request time budget exhausted"
                                            )
                                        )

                                    let reached, cost =
                                        dependencies trusted reviewed opaque modules definitions definition Set.empty

                                    if not definition.Quantified.IsEmpty then
                                        raise (
                                            Unsupported(
                                                owner,
                                                definition.Body.Site,
                                                "checking every possible argument type of this polymorphic function is not supported; give the function a concrete annotation to check one type"
                                            )
                                        )

                                    let generators () =
                                        if quick then
                                            producers.Value
                                            |> Map.filter (fun _ d ->
                                                match d.Body.Type with
                                                | Type.Function _ -> false
                                                | _ -> true)
                                        else
                                            producers.Value

                                    match makeSampledUsing inputTypes generators arguments (if quick then 1 else 3) with
                                    | Error reason -> raise (Unsupported(owner, definition.Body.Site, reason))
                                    | Ok plan ->
                                        let extra =
                                            match Map.tryFind definition.Name assumptions with
                                            | Some { Form = Core.Form.Global(name, _) } -> Set.add name (globals plan)
                                            | _ -> globals plan

                                        let extra =
                                            extra
                                            + (ChecksInput.functionRuleOutputs inputRules plan
                                               |> List.collect snd
                                               |> List.map ChecksContracts.references
                                               |> Set.unionMany)

                                        let reached, cost =
                                            ((reached, cost), extra)
                                            ||> Set.fold (fun (reached, cost) name ->
                                                let more, expense =
                                                    dependencies
                                                        trusted
                                                        reviewed
                                                        opaque
                                                        modules
                                                        definitions
                                                        definitions[name]
                                                        reached

                                                Set.union reached more, cost + expense)

                                        if
                                            quick
                                            && (cost > 200
                                                || plan.Bits.Length > 8
                                                || pendingCost + cost + plan.Bits.Length * 8 > 15000)
                                        then
                                            raise (
                                                Unsupported(
                                                    owner,
                                                    definition.Body.Site,
                                                    "quick request compilation-work budget exhausted; use a full check"
                                                )
                                            )

                                        pendingCost <- pendingCost + cost + plan.Bits.Length * 8
                                        pending.Add(owner, definition, plan, reached)
                                        workCosts[definition.Name] <- cost
                                with Unsupported(at, site, reason) ->
                                    let result =
                                        { answer owner definition Verdict.Unknown None reason with
                                            Diagnostic = diagnostic at site definition.Name.Name Verdict.Unknown reason }

                                    save (modules |> Map.values |> List.ofSeq) result

        if pending.Count > 0 then
            let mutable bridge =
                { Package = "app"
                  Name = [ "TermacyChecks" ] }

            while modules.ContainsKey bridge do
                bridge <-
                    { bridge with
                        Name = [ bridge.Name.Head + "_" ] }

            let wrappers =
                pending
                |> Seq.mapi (fun index (owner, definition, plan, _) -> wrapper bridge index owner definition plan)
                |> List.ofSeq

            let guards =
                pending
                |> Seq.mapi (fun index (owner, definition, plan, _) ->
                    let premise = Map.tryFind definition.Name assumptions

                    if premise.IsNone && (ChecksInput.functionRuleOutputs inputRules plan).IsEmpty then
                        None
                    else
                        Some(eligibility bridge index owner definition plan premise inputRules))
                |> Seq.choose id
                |> List.ofSeq

            let adapters = wrappers @ guards

            let equalScheme =
                { Variables =
                    [ { Id = 0
                        Constraint = Constraint.Any
                        RecordOnly = false } ]
                  Body = Type.Function(Type.Variable 0, Type.Function(Type.Variable 0, boolType)) }

            let consScheme =
                { Variables =
                    [ { Id = 0
                        Constraint = Constraint.Any
                        RecordOnly = false } ]
                  Body =
                    Type.Function(
                        Type.Variable 0,
                        Type.Function(
                            Type.Named(
                                { Module =
                                    { Package = "elm/core@1.0.5"
                                      Name = [ "List" ] }
                                  Name = "List" },
                                [ Type.Variable 0 ]
                            ),
                            Type.Named(
                                { Module =
                                    { Package = "elm/core@1.0.5"
                                      Name = [ "List" ] }
                                  Name = "List" },
                                [ Type.Variable 0 ]
                            )
                        )
                    ) }

            let adapter: Module =
                { Id = bridge
                  Path = "checks"
                  SourceText = ""
                  Annotations = Map.empty
                  Conditions = []
                  Invariants = []
                  Document = "checks"
                  SourceHash = [||]
                  Sites =
                    pending
                    |> Seq.map (fun (owner, definition, _, _) -> owner.Sites[definition.Body.Site])
                    |> Array.ofSeq
                  Types = []
                  Definitions = [ false, adapters ]
                  Exports = adapters |> List.map (fun d -> d.Name.Name) |> Set.ofList
                  Externals = Map.ofList [ "Elm.Kernel.Utils.equal", equalScheme; "Elm.Kernel.List.cons", consScheme ] }

            let reached =
                pending |> Seq.map (fun (_, _, _, reached) -> reached) |> Set.unionMany
            // Unrelated eager values must not execute during a check, especially unknown foreign code.
            let sliced =
                modules
                |> Map.map (fun _ item ->
                    { item with
                        Definitions =
                            item.Definitions
                            |> List.choose (fun (recursive, members) ->
                                let members = members |> List.filter (fun d -> reached.Contains d.Name)
                                if members.IsEmpty then None else Some(recursive, members)) })

            let compiled =
                Emit.run
                    "PropertyChecks"
                    library
                    contents
                    (sliced.Add(bridge, adapter))
                    (List.map (fun (d: Definition) -> d.Name) adapters)
                    None

            let unavailable reason =
                for owner, definition, _, reached in pending do
                    save (homes reached) (answer owner definition Verdict.Unknown None reason)

            match compiled with
            | Error problems -> unavailable ("compiled replay could not link: " + String.Join("; ", problems))
            | Ok image ->
                let context = new AssemblyLoadContext("checks", true)

                use unload =
                    { new IDisposable with
                        member _.Dispose() = context.Unload() }

                try
                    use stream = new MemoryStream(image)
                    let assembly = context.LoadFromStream stream

                    let start =
                        lazy
                            (assembly.GetType("Image").GetConstructor(System.Type.EmptyTypes).Invoke([||]) :?> ElmImage)

                    let runs =
                        Array.init pending.Count (fun index ->
                            assembly
                                .GetType(bridge.Name.Head)
                                .GetMethod($"check{index}")
                                .CreateDelegate<Func<ElmList<int64>, bool>>())

                    let initializationFailed =
                        try
                            start.Value.Start()
                            false
                        with :? ElmFault ->
                            true
                    // Starting an isolated sampler costs far more than its next few cases. Finish cheap
                    // properties before starting more workers, then share the remaining time among z3 queries.
                    let disposers = ResizeArray<IDisposable>()

                    let attempts =
                        Array.init pending.Count (fun index ->
                            let _, _, _, reached = pending[index]
                            let run = runs[index]
                            let guard = assembly.GetType(bridge.Name.Head).GetMethod($"check{index}_eligible")

                            let guard =
                                if isNull guard then
                                    None
                                else
                                    Some(guard.CreateDelegate<Func<ElmList<int64>, bool>>())

                            let trial =
                                function
                                | Some text when text = ChecksReplay.discarded -> Discarded
                                | Some text -> Failed text
                                | None -> Passed

                            let unsafe = not (ChecksBound.safeToSample inputTypes definitions reached)

                            let isolated =
                                lazy
                                    (let own =
                                        sliced
                                        |> Map.map (fun _ item ->
                                            { item with
                                                Definitions =
                                                    item.Definitions
                                                    |> List.choose (fun (recursive, members) ->
                                                        let keep =
                                                            members |> List.filter (fun d -> reached.Contains d.Name)

                                                        if keep.IsEmpty then None else Some(recursive, keep)) })

                                     let ownAdapters =
                                         wrappers[index]
                                         :: (guards
                                             |> List.filter (fun d ->
                                                 d.Name.Name = wrappers[index].Name.Name + "_eligible"))

                                     let adapter =
                                         { adapter with
                                             Definitions = [ false, ownAdapters ] }

                                     Emit.run
                                         "PropertyReplay"
                                         library
                                         contents
                                         (own.Add(bridge, adapter))
                                         (List.map (fun (d: Definition) -> d.Name) ownAdapters)
                                         None)

                            let mutable worker: ChecksReplay.Client option = None

                            disposers.Add
                                { new IDisposable with
                                    member _.Dispose() =
                                        worker |> Option.iter (fun w -> (w :> IDisposable).Dispose()) }

                            fun (values: int64 array) ->
                                if unsafe then
                                    match isolated.Value with
                                    | Error problems -> Unavailable(String.Join("; ", problems))
                                    | Ok image ->
                                        let client =
                                            match worker with
                                            | Some client -> client
                                            | None ->
                                                let client =
                                                    new ChecksReplay.Client(
                                                        image,
                                                        bridge.Name.Head,
                                                        wrappers[index].Name.Name,
                                                        if quick then 200 else 1000
                                                    )

                                                worker <- Some client
                                                client

                                        match client.Attempt values with
                                        | Ok failure -> trial failure
                                        | Error reason -> Unavailable reason
                                elif initializationFailed then
                                    match isolated.Value with
                                    | Ok image ->
                                        trial (replayImage image bridge.Name.Head wrappers[index].Name.Name values)
                                    | Error problems -> Unavailable(String.Join("; ", problems))
                                else
                                    try
                                        let values = inputs values

                                        let admissible =
                                            try
                                                guard |> Option.forall (fun g -> g.Invoke values)
                                            with :? ElmFault ->
                                                false

                                        if not admissible then Discarded
                                        elif run.Invoke values then Passed
                                        else Failed "returned False in compiled code"
                                    with :? ElmFault as fault ->
                                        Failed(faultText fault))

                    use stopWorkers =
                        { new IDisposable with
                            member _.Dispose() =
                                for d in disposers do
                                    d.Dispose() }

                    let slots =
                        Array.init pending.Count (fun index ->
                            let owner, definition, plan, reached = pending[index]

                            { Owner = owner
                              Definition = definition
                              Plan = plan
                              Reached = reached
                              Samples = 0
                              Accepted = 0
                              Result = None
                              NeedsZ3 = false
                              Attempt = attempts[index]
                              Random = Random 0 })

                    if quick then
                        let tryAttempt (slot: Slot) values =
                            match slot.Attempt values with
                            | Failed text -> Some text
                            | _ -> None

                        let confirmSlot (slot: Slot) values =
                            let smaller =
                                if expired () then
                                    values
                                else
                                    shrink slot.Plan (tryAttempt slot) values expired

                            let result = confirmTrial slot.Attempt slot.Owner slot.Definition slot.Plan smaller

                            if result.Verdict = Verdict.Refuted then
                                replayed <- replayed + 1

                            result

                        let sample (slot: Slot) (round: int) =
                            slot.Samples <- slot.Samples + 1
                            ChecksInput.sample slot.Plan round slot.Random

                        let solved (slot: Slot) verdict reason =
                            answer slot.Owner slot.Definition verdict None reason

                        let cheapFirst =
                            slots
                            |> Array.sortBy (fun slot -> slot.Plan.Bits.Length, workCosts[slot.Definition.Name])

                        // Each property gets only a small sample batch and diagram share, so a hard proof
                        // cannot consume the request before the next cheap property gets a turn.
                        let remainingDiagram () =
                            slots
                            |> Array.filter (fun s -> s.Result.IsNone && not s.NeedsZ3)
                            |> Array.length

                        for slot in cheapFirst do
                            let mutable round = 0

                            while round < 8 && slot.Result.IsNone && not (expired ()) do
                                let values = sample slot round

                                match slot.Attempt values with
                                | Failed _ ->
                                    slot.Accepted <- slot.Accepted + 1
                                    slot.Result <- Some(confirmSlot slot values)
                                | Unavailable reason -> slot.Result <- Some(solved slot Verdict.Unknown reason)
                                | Passed -> slot.Accepted <- slot.Accepted + 1
                                | Discarded -> ()

                                round <- round + 1

                            if slot.Result.IsNone && not slot.NeedsZ3 && not (expired ()) then
                                let count = max 1 (remainingDiagram ())
                                let share = max 100 (6000 / count)

                                let outcome =
                                    if slot.Plan.Sizes.Length > 0 then
                                        ChecksSymbolic.Incomplete(
                                            slot.Definition.Name,
                                            slot.Definition.Body.Site,
                                            $"recursive inputs sampled through size {slot.Plan.Sizes
                                                                                     |> Array.take (min slot.Samples slot.Plan.Sizes.Length)
                                                                                     |> Array.fold max 0}; induction is not established"
                                        )
                                    else
                                        ChecksSymbolic.solveWith
                                            Map.empty
                                            inputTypes
                                            share
                                            trusted
                                            reviewed
                                            opaque
                                            definitions
                                            slot.Definition
                                            slot.Plan
                                            expired

                                match outcome with
                                | ChecksSymbolic.Valid when not slot.Plan.Bounded ->
                                    slot.Result <-
                                        Some(
                                            solved
                                                slot
                                                Verdict.Proved
                                                "all signed 64-bit inputs and all constructors; reduced Boolean diagrams include every overflow path"
                                        )
                                | ChecksSymbolic.Valid -> slot.Result <- Some(bounded slot.Owner slot.Definition)
                                | ChecksSymbolic.Counterexample values ->
                                    match slot.Attempt values with
                                    | Failed _ -> slot.Result <- Some(confirmSlot slot values)
                                    | Unavailable reason -> slot.Result <- Some(solved slot Verdict.Unknown reason)
                                    | Passed
                                    | Discarded ->
                                        slot.Result <-
                                            Some(
                                                solved
                                                    slot
                                                    Verdict.Unknown
                                                    "prover bug: symbolic counterexample did not reproduce in compiled code"
                                            )
                                | ChecksSymbolic.Incomplete(_, _, reason) when
                                    reason.StartsWith("Boolean diagram work", StringComparison.Ordinal)
                                    || reason.StartsWith("arbitrary function inputs", StringComparison.Ordinal)
                                    ->
                                    slot.NeedsZ3 <- true
                                | ChecksSymbolic.Incomplete(name, site, reason) ->
                                    let at =
                                        match Map.tryFind name.Module modules with
                                        | Some found -> found
                                        | None -> slot.Owner

                                    slot.Result <-
                                        Some(
                                            { answer slot.Owner slot.Definition Verdict.Unknown None reason with
                                                Diagnostic =
                                                    diagnostic at site slot.Definition.Name.Name Verdict.Unknown reason }
                                        )

                        // Phase 3: z3 for what diagrams could not settle, simplest queries first, in parallel
                        // within the time left. Each query shares the same deadline; together they must not overrun it.
                        let z3Order =
                            slots
                            |> Array.filter (fun s -> s.NeedsZ3 && s.Result.IsNone)
                            |> Array.sortBy (fun s -> s.Plan.Bits.Length)

                        if z3Order.Length > 0 && not (expired ()) then
                            let left = max 50L (850L - (clock () - started))

                            let outcomes =
                                z3Order
                                |> Array.Parallel.map (fun slot ->
                                    slot,
                                    ChecksZ3.solveWith
                                        inputRules
                                        Map.empty
                                        inputTypes
                                        { z3 with
                                            Timeout = int (min 150L left) }
                                        trusted
                                        reviewed
                                        opaque
                                        definitions
                                        slot.Definition
                                        slot.Plan)

                            for slot, outcome in outcomes do
                                if slot.Result.IsNone then
                                    match outcome with
                                    | ChecksZ3.Valid when not slot.Plan.Bounded ->
                                        slot.Result <-
                                            Some(
                                                solved
                                                    slot
                                                    Verdict.Proved
                                                    ("all signed 64-bit inputs and all constructors; z3 checked bit-vector overflow"
                                                     + functionBasis slot.Plan)
                                            )
                                    | ChecksZ3.Valid -> slot.Result <- Some(bounded slot.Owner slot.Definition)
                                    | ChecksZ3.Counterexample values ->
                                        match slot.Attempt values with
                                        | Failed _ -> slot.Result <- Some(confirmSlot slot values)
                                        | Unavailable reason -> slot.Result <- Some(solved slot Verdict.Unknown reason)
                                        | Passed
                                        | Discarded ->
                                            slot.Result <-
                                                Some(
                                                    solved
                                                        slot
                                                        Verdict.Unknown
                                                        "prover bug: symbolic counterexample did not reproduce in compiled code"
                                                )
                                    | ChecksZ3.Incomplete(name, site, reason) ->
                                        let at =
                                            match Map.tryFind name.Module modules with
                                            | Some found -> found
                                            | None -> slot.Owner

                                        slot.Result <-
                                            Some(
                                                { answer slot.Owner slot.Definition Verdict.Unknown None reason with
                                                    Diagnostic =
                                                        diagnostic
                                                            at
                                                            site
                                                            slot.Definition.Name.Name
                                                            Verdict.Unknown
                                                            reason }
                                            )

                        // Phase 4: what is left keeps the cases it ran and points at a full check.
                        for slot in slots do
                            match slot.Result with
                            | Some result ->
                                let result = { result with Samples = slot.Samples }

                                let result =
                                    { result with
                                        Diagnostic =
                                            { result.Diagnostic with
                                                Found =
                                                    result.Diagnostic.Found
                                                    + coverage slot.Plan slot.Samples slot.Accepted } }

                                save (homes slot.Reached) result
                            | None ->
                                let result =
                                    answer
                                        slot.Owner
                                        slot.Definition
                                        Verdict.Unknown
                                        None
                                        "quick request time budget exhausted"

                                let result =
                                    { result with
                                        Samples = slot.Samples
                                        Diagnostic =
                                            { result.Diagnostic with
                                                Found =
                                                    result.Diagnostic.Found
                                                    + coverage slot.Plan slot.Samples slot.Accepted
                                                Hint = "Run a full check to settle this property." } }

                                save (homes slot.Reached) result
                    else
                        // Full tier: each property gets the whole budget, as before, because there is no aggregate deadline.
                        for index in 0 .. pending.Count - 1 do
                            let owner, definition, plan, reached = pending[index]
                            let attempt = attempts[index]

                            let attemptOpt values =
                                match attempt values with
                                | Failed text -> Some text
                                | _ -> None

                            let mutable trial, accepted = 0, 0
                            let mutable found = None
                            let mutable unavailable = None
                            let random = Random 0

                            let limit =
                                if plan.Sizes.Length = 0 then
                                    64
                                else
                                    min 4096 (plan.Sizes.Length * 71)

                            let sampleStarted = clock ()
                            let samplingExpired () = clock () - sampleStarted >= 2000L

                            while trial < limit && found.IsNone && unavailable.IsNone && not (samplingExpired ()) do
                                let values = ChecksInput.sample plan trial random

                                match attempt values with
                                | Failed text ->
                                    accepted <- accepted + 1
                                    found <- Some(values, text)
                                | Unavailable reason -> unavailable <- Some reason
                                | Passed -> accepted <- accepted + 1
                                | Discarded -> ()

                                trial <- trial + 1

                            if trial < limit && found.IsNone && unavailable.IsNone then
                                unavailable <- Some "per-property sampling time budget exhausted (2000 ms)"

                            let mutable result =
                                answer owner definition Verdict.Unknown None "testing is not a proof"

                            if found.IsNone then
                                match unavailable with
                                | Some reason -> result <- answer owner definition Verdict.Unknown None reason
                                | None when plan.Sizes.Length > 0 ->
                                    result <-
                                        { answer
                                              owner
                                              definition
                                              Verdict.Unknown
                                              None
                                              $"recursive inputs sampled through size {Array.max plan.Sizes}; induction is not established" with
                                            Bound = Some(Array.max plan.Sizes) }
                                | None ->
                                    match
                                        ChecksSymbolic.solveWith
                                            Map.empty
                                            inputTypes
                                            30000
                                            trusted
                                            reviewed
                                            opaque
                                            definitions
                                            definition
                                            plan
                                            (fun () -> false)
                                    with
                                    | ChecksSymbolic.Valid when not plan.Bounded ->
                                        result <-
                                            answer
                                                owner
                                                definition
                                                Verdict.Proved
                                                None
                                                "all signed 64-bit inputs and all constructors; reduced Boolean diagrams include every overflow path"
                                    | ChecksSymbolic.Valid -> result <- bounded owner definition
                                    | ChecksSymbolic.Counterexample values ->
                                        match attempt values with
                                        | Failed text -> found <- Some(values, text)
                                        | Unavailable reason ->
                                            result <- answer owner definition Verdict.Unknown None reason
                                        | Passed
                                        | Discarded ->
                                            result <-
                                                answer
                                                    owner
                                                    definition
                                                    Verdict.Unknown
                                                    None
                                                    "prover bug: symbolic counterexample did not reproduce in compiled code"
                                    | ChecksSymbolic.Incomplete(_, _, reason) when
                                        reason.StartsWith("Boolean diagram work", StringComparison.Ordinal)
                                        || reason.StartsWith("arbitrary function inputs", StringComparison.Ordinal)
                                        ->
                                        match
                                            ChecksZ3.solveWith
                                                inputRules
                                                Map.empty
                                                inputTypes
                                                z3
                                                trusted
                                                reviewed
                                                opaque
                                                definitions
                                                definition
                                                plan
                                        with
                                        | ChecksZ3.Valid when not plan.Bounded ->
                                            result <-
                                                answer
                                                    owner
                                                    definition
                                                    Verdict.Proved
                                                    None
                                                    ("all signed 64-bit inputs and all constructors; z3 checked bit-vector overflow"
                                                     + functionBasis plan)
                                        | ChecksZ3.Valid -> result <- bounded owner definition
                                        | ChecksZ3.Counterexample values ->
                                            match attempt values with
                                            | Failed text -> found <- Some(values, text)
                                            | Unavailable reason ->
                                                result <- answer owner definition Verdict.Unknown None reason
                                            | Passed
                                            | Discarded ->
                                                result <-
                                                    answer
                                                        owner
                                                        definition
                                                        Verdict.Unknown
                                                        None
                                                        "prover bug: symbolic counterexample did not reproduce in compiled code"
                                        | ChecksZ3.Incomplete(name, site, reason) ->
                                            let at =
                                                match Map.tryFind name.Module modules with
                                                | Some found -> found
                                                | None -> owner

                                            result <-
                                                { answer owner definition Verdict.Unknown None reason with
                                                    Diagnostic =
                                                        diagnostic at site definition.Name.Name Verdict.Unknown reason }
                                    | ChecksSymbolic.Incomplete(name, site, reason) ->
                                        let at =
                                            match Map.tryFind name.Module modules with
                                            | Some found -> found
                                            | None -> owner

                                        result <-
                                            { answer owner definition Verdict.Unknown None reason with
                                                Diagnostic =
                                                    diagnostic at site definition.Name.Name Verdict.Unknown reason }

                            match found with
                            | Some(values, _) ->
                                let smaller = shrink plan attemptOpt values samplingExpired
                                result <- confirmTrial attempt owner definition plan smaller

                                if result.Verdict = Verdict.Refuted then
                                    replayed <- replayed + 1
                            | None -> ()

                            let result = { result with Samples = trial }

                            let result =
                                { result with
                                    Diagnostic =
                                        { result.Diagnostic with
                                            Found = result.Diagnostic.Found + coverage plan trial accepted } }

                            save (homes reached) result
                with error ->
                    unavailable ("compiled check unavailable: " + error.Message)

        for key in cache.Keys |> Array.ofSeq do
            if not (answers.ContainsKey key) then
                cache.Remove key |> ignore

        let complete result =
            if
                result.Verdict <> Verdict.Unknown
                || result.Diagnostic.Found.Contains "generated cases ran"
            then
                result
            else
                match make inputTypes (fst (arrows definitions[result.Property].Body.Type)) with
                | Error reason when reason.Contains "recursive input" ->
                    { result with
                        Diagnostic =
                            { result.Diagnostic with
                                Found =
                                    result.Diagnostic.Found
                                    + "; 0 generated cases ran; none met the assumptions; size reached 0" } }
                | _ -> result

        let induct result =
            if quick || result.Verdict <> Verdict.Unknown || result.Samples = 0 then
                result
            else
                let definition = definitions[result.Property]

                match
                    ChecksInduction.prove
                        z3
                        trusted
                        reviewed
                        opaque
                        inputTypes
                        definitions
                        (Map.tryFind result.Property assumptions)
                        definition
                with
                | Some basis ->
                    { result with
                        Verdict = Verdict.Proved
                        Bound = None
                        Diagnostic =
                            diagnostic
                                modules[result.Property.Module]
                                definition.Body.Site
                                result.Property.Name
                                Verdict.Proved
                                basis }
                | None -> result

        { Answers =
            answers.Values
            |> Seq.map complete
            |> Seq.map induct
            |> Seq.map finish
            |> List.ofSeq
          Replayed = replayed
          Reused = reused
          Notice = ChecksZ3.missingNotice () }

    member private this.RunRules
        (modules: Map<ModuleId, Module>, forced: Set<GlobalName>, preconditions: Map<GlobalName, Expr>, ?quick: bool)
        : Report =
        let prepared = ChecksRules.prepareWith forced preconditions modules
        // Replay the real implementation even for contract callers: a failing provider is most useful
        // at the caller's own inputs. Conditional contract answers are resolved afresh below.
        let inputRules =
            prepared.Rules
            |> List.groupBy _.Target
            |> List.map (fun (kind, rs) ->
                kind,
                rs
                |> List.map (fun r ->
                    { Type = r.Definition.Body.Type
                      Site = r.Definition.Body.Site
                      Form = Core.Form.Global(r.Definition.Name, []) }))
            |> Map.ofList

        let report =
            this.RunCore(prepared.Modules, prepared.Forced + forced, prepared.Assumptions, inputRules, ?quick = quick)

        let definitions =
            prepared.Modules
            |> Map.values
            |> Seq.collect Definitions.ofModule
            |> Seq.map (fun d -> d.Name, d)
            |> Map.ofSeq

        let consistency =
            report.Answers
            |> List.choose (fun a ->
                prepared.Consistency
                |> Map.tryFind a.Property
                |> Option.map (fun target ->
                    let a =
                        if
                            a.Verdict = Verdict.Refuted
                            && not (a.Diagnostic.Found.Contains "returned False in compiled code")
                        then
                            { a with Verdict = Verdict.Unknown }
                        else
                            a

                    target, a))
            |> Map.ofList

        let types =
            modules
            |> Map.values
            |> Seq.collect _.Types
            |> Seq.map (fun d -> d.Name, d)
            |> Map.ofSeq

        let rec involves (targets: Set<Type>) active kind =
            if Set.contains kind targets then
                true
            elif Set.contains kind active then
                false
            else
                let active = Set.add kind active

                match kind with
                | Type.Function(a, b) -> involves targets active a || involves targets active b
                | Type.Tuple items -> items |> List.exists (involves targets active)
                | Type.Record(fields, _) -> fields |> Map.exists (fun _ t -> involves targets active t)
                | Type.Named(name, given) ->
                    match Map.tryFind name types with
                    | Some d ->
                        d.Cases
                        |> List.exists (fun (_, fields) ->
                            fields
                            |> List.exists (Types.instantiate d.Parameters given >> involves targets active))
                    | None -> given |> List.exists (involves targets active)
                | _ -> false

        let contradictory =
            consistency
            |> Map.toList
            |> List.choose (fun (target, a) -> if a.Verdict = Verdict.Proved then Some target else None)
            |> Set.ofList

        let uncertain =
            consistency
            |> Map.toList
            |> List.choose (fun (target, a) -> if a.Verdict = Verdict.Unknown then Some target else None)
            |> Set.ofList

        let normalize result =
            if prepared.Consistency.ContainsKey result.Property then
                None
            else
                match Map.tryFind result.Property prepared.Obligations with
                | Some(target, bounded) ->
                    match Map.tryFind target consistency with
                    | Some status when status.Verdict <> Verdict.Refuted ->
                        let reason =
                            if status.Verdict = Verdict.Proved then
                                "the type has no values: its rules are contradictory"
                            else
                                "rule consistency is unknown: " + status.Diagnostic.Found

                        Some
                            { result with
                                Verdict = Verdict.Unknown
                                Counterexample = None
                                Diagnostic =
                                    { result.Diagnostic with
                                        Code = "Q003"
                                        Found = "unknown: " + reason + "; " + result.Diagnostic.Found
                                        Hint = "Make the rules jointly satisfiable before relying on them." } }
                    | _ when bounded && result.Verdict = Verdict.Proved ->
                        Some
                            { result with
                                Verdict = Verdict.Unknown
                                Diagnostic =
                                    { result.Diagnostic with
                                        Code = "Q003"
                                        Found =
                                            "unknown: contract coverage contains bounded lists, recursion or function-valued escapes; no complete result contract is established"
                                        Hint =
                                            "Use a closed nonrecursive data result, or check a bounded step property." } }
                    | _ -> Some result
                | None ->
                    match Map.tryFind result.Property definitions with
                    | Some definition when
                        not contradictory.IsEmpty
                        && (fst (arrows definition.Body.Type)
                            |> List.exists (involves contradictory Set.empty))
                        ->
                        Some
                            { result with
                                Verdict = Verdict.Unknown
                                Counterexample = None
                                Diagnostic =
                                    { result.Diagnostic with
                                        Code = "Q003"
                                        Found = "unknown: an argument type has no values (its rules are contradictory)"
                                        Hint = "Make the rules jointly satisfiable before relying on them." } }
                    | Some definition when
                        not uncertain.IsEmpty
                        && (fst (arrows definition.Body.Type) |> List.exists (involves uncertain Set.empty))
                        ->
                        Some
                            { result with
                                Verdict = Verdict.Unknown
                                Counterexample = None
                                Diagnostic =
                                    { result.Diagnostic with
                                        Code = "Q003"
                                        Found =
                                            "unknown: argument type rule consistency has no safe compiled witness; "
                                            + result.Diagnostic.Found
                                        Hint =
                                            "Make the type rules jointly satisfiable without faulting before relying on their assumptions." } }
                    | _ -> Some result

        let current =
            report.Answers
            |> List.choose normalize
            |> List.map (fun a -> a.Property, a)
            |> Map.ofList

        let resolved =
            Dictionary<GlobalName, Answer * (GlobalName * string * Verdict) option>()

        let qualified (name: GlobalName) =
            String.concat "." (name.Module.Name @ [ name.Name ])

        let unknown (result: Answer) reason =
            { result with
                Verdict = Verdict.Unknown
                Counterexample = None
                Diagnostic =
                    diagnostic
                        prepared.Modules[result.Property.Module]
                        definitions[result.Property].Body.Site
                        result.Property.Name
                        Verdict.Unknown
                        (reason + "; " + result.Diagnostic.Found) }

        let guarded =
            prepared.Rules
            |> List.choose (fun r ->
                match r.Target with
                | Type.Named(name, _) -> Some name
                | _ -> None)
            |> Set.ofList

        let forwarding (property: GlobalName) providers =
            let original =
                { property with
                    Name = property.Name.Split('/')[0] }

            let functionType =
                function
                | Type.Function _ -> true
                | _ -> false

            let rec safe locals (value: Expr) =
                let all items = List.forall (safe locals) items

                match value.Form with
                | Core.Form.Local(local, _) -> Set.contains local locals && not (functionType value.Type)
                | Core.Form.Constant _ -> true
                | Core.Form.Global(name, _) -> providers |> Set.contains name && not (functionType value.Type)
                | Core.Form.Constructor(c, _) -> c.Arity = 0 && not (Set.contains c.Type guarded)
                | Core.Form.Apply({ Form = Core.Form.Global(name, _) }, args) ->
                    providers |> Set.contains name && not (functionType value.Type) && all args
                | Core.Form.Apply({ Form = Core.Form.Constructor(c, _) }, args) ->
                    c.Arity = args.Length && not (Set.contains c.Type guarded) && all args
                | Core.Form.Tuple items
                | Core.Form.List items -> all items
                | Core.Form.Record fields -> fields |> List.map snd |> all
                | Core.Form.If(condition, yes, no) -> all [ condition; yes; no ]
                | _ -> false

            match Map.tryFind original definitions with
            | Some { Quantified = []
                     Body = { Form = Core.Form.Lambda(parameters, body) } } ->
                safe (parameters |> List.map _.Local |> Set.ofList) body
            | Some { Quantified = []; Body = body } -> safe Set.empty body
            | _ -> false

        let rec resolve active property =
            match resolved.TryGetValue property with
            | true, result -> result
            | _ ->
                let actual = current[property]

                let result =
                    if Set.contains property active then
                        unknown actual "cyclic result contracts have no established proof", None
                    elif not (prepared.CrossCalls.Contains property) then
                        actual, None
                    else
                        let active = Set.add property active

                        let providers =
                            prepared.Delegates |> Map.tryFind property |> Option.defaultValue Set.empty

                        let prerequisites =
                            [ for provider in providers do
                                  let obligations =
                                      current
                                      |> Map.keys
                                      |> Seq.filter (fun name ->
                                          name.Module = provider.Module
                                          && name.Name.StartsWith(provider.Name + "/", StringComparison.Ordinal))
                                      |> Seq.toList

                                  if obligations.IsEmpty then
                                      yield provider, property.Name.Split('/') |> Array.last, Verdict.Unknown
                                  else
                                      for obligation in obligations do
                                          let status, cause = resolve active obligation

                                          if status.Verdict <> Verdict.Proved then
                                              yield
                                                  cause
                                                  |> Option.defaultValue (
                                                      provider,
                                                      obligation.Name.Split('/') |> Array.last,
                                                      status.Verdict
                                                  ) ]

                        let blocker =
                            prerequisites
                            |> List.sortBy (fun (_, _, verdict) -> if verdict = Verdict.Refuted then 0 else 1)
                            |> List.tryHead

                        match blocker with
                        | Some(provider, rule, verdict) ->
                            if actual.Verdict = Verdict.Refuted then
                                actual, blocker
                            else
                                let reason =
                                    if verdict = Verdict.Refuted then
                                        $"relies on {qualified provider}, which fails rule {rule}: fix that first"
                                    else
                                        $"holds if {qualified provider} keeps rule {rule}, which is unknown"

                                unknown actual reason, blocker
                        | None when actual.Verdict = Verdict.Unknown && forwarding property providers ->
                            // Only pure forwarding composes contracts without inspecting implementations. In
                            // particular, arbitrary scalar computations and guarded constructors are not forwarding.
                            let definition = definitions[property]
                            let names = providers |> Seq.map qualified |> String.concat ", "

                            let candidate =
                                { answer
                                      prepared.Modules[property.Module]
                                      definition
                                      Verdict.Proved
                                      None
                                      $"the forwarding expression keeps the type rules by the proved contracts of {names}" with
                                    Samples = actual.Samples }

                            let candidate = normalize candidate |> Option.defaultValue actual

                            (if candidate.Verdict = Verdict.Proved then
                                 candidate
                             else
                                 actual),
                            None
                        | None -> actual, None

                resolved[property] <- result
                result

        let answers =
            current
            |> Map.keys
            |> Seq.map (fun property -> resolve Set.empty property |> fst)
            |> Seq.toList

        let contradictions =
            [ for target in contradictory do
                  match prepared.Rules |> List.filter (fun r -> r.Target = target) with
                  | [] -> ()
                  | first :: rest ->
                      let names =
                          (first :: rest)
                          |> List.map (fun r -> r.Definition.Name.Name)
                          |> String.concat ", "

                      let owner = modules[first.Definition.Name.Module]

                      let result =
                          answer
                              owner
                              first.Definition
                              Verdict.Unknown
                              None
                              $"contradictory rules: {names} cannot all hold for one value"

                      yield
                          { result with
                              Diagnostic =
                                  { result.Diagnostic with
                                      Hint = "Make the rules jointly satisfiable before relying on them." } } ]

        let errors =
            prepared.Problems
            |> List.map (fun problem ->
                let owner = modules[problem.Definition.Name.Module]
                let result = answer owner problem.Definition Verdict.Unknown None problem.Reason

                { result with
                    Diagnostic =
                        { result.Diagnostic with
                            Hint = problem.Hint } })

        { report with
            Answers =
                (contradictions @ errors @ answers)
                |> List.map (finish >> quoteCondition modules) }

    member this.Run(modules: Map<ModuleId, Module>, ?quick: bool) : Report =
        if ChecksContracts.hasContracts modules then
            let prepared = ChecksContracts.prepare modules

            let report =
                this.RunRules(prepared.Modules, prepared.Forced, prepared.Premises, ?quick = quick)

            let errors =
                prepared.Problems
                |> List.map (fun problem ->
                    let result =
                        answer
                            modules[problem.Definition.Name.Module]
                            problem.Definition
                            Verdict.Unknown
                            None
                            problem.Reason

                    { result with
                        Diagnostic =
                            { result.Diagnostic with
                                Hint = problem.Hint } })

            let statuses = report.Answers |> List.map (fun a -> a.Property, a) |> Map.ofList

            let blocked =
                [ for KeyValue(property, target) in prepared.Consistency do
                      match Map.tryFind property statuses with
                      | Some status when status.Verdict = Verdict.Refuted -> ()
                      | Some status ->
                          yield
                              target,
                              (if status.Verdict = Verdict.Proved then
                                   "requires are not jointly satisfiable"
                               else
                                   "requires satisfiability is not established: " + status.Diagnostic.Found)
                      | None -> yield target, "requires satisfiability was not checked"
                  for KeyValue(property, target) in prepared.Safety do
                      match Map.tryFind property statuses with
                      | Some status when status.Verdict = Verdict.Proved -> ()
                      | Some status ->
                          yield target, "requires condition may fault or is not proved safe: " + status.Diagnostic.Found
                      | None -> yield target, "requires safety was not checked" ]
                |> Map.ofList

            let answers =
                report.Answers
                |> List.choose (fun result ->
                    if
                        prepared.Consistency.ContainsKey result.Property
                        || prepared.Safety.ContainsKey result.Property
                    then
                        None
                    else
                        let blocker =
                            prepared.Depends
                            |> Map.tryFind result.Property
                            |> Option.defaultValue Set.empty
                            |> Seq.tryPick (fun name ->
                                Map.tryFind name blocked |> Option.map (fun reason -> name, reason))

                        match blocker with
                        | None -> Some result
                        | Some(_, reason) when result.Verdict = Verdict.Refuted ->
                            Some
                                { result with
                                    Diagnostic =
                                        { result.Diagnostic with
                                            Found = result.Diagnostic.Found + "; " + reason } }
                        | Some(target, reason) ->
                            Some
                                { result with
                                    Verdict = Verdict.Unknown
                                    Counterexample = None
                                    Diagnostic =
                                        { result.Diagnostic with
                                            Code = "Q003"
                                            Found =
                                                "unknown: "
                                                + String.concat "." (target.Module.Name @ [ target.Name ])
                                                + ": "
                                                + reason
                                            Hint =
                                                "Make requires jointly satisfiable and safe for every type-valid argument before relying on the contract." } })

            let qualified (name: GlobalName) =
                String.concat "." (name.Module.Name @ [ name.Name ])

            let definitions =
                prepared.Modules
                |> Map.values
                |> Seq.collect Definitions.ofModule
                |> Seq.map (fun d -> d.Name, d)
                |> Map.ofSeq

            let answersByName = answers |> List.map (fun a -> a.Property, a) |> Map.ofList
            let closures = Dictionary<GlobalName, Set<GlobalName>>()

            let reached name =
                match closures.TryGetValue name with
                | true, found -> found
                | _ ->
                    let rec walk seen pending =
                        if Set.isEmpty pending then
                            seen
                        else
                            let current = Set.minElement pending
                            let pending = pending.Remove current

                            if seen |> Set.contains current then
                                walk seen pending
                            else
                                let next =
                                    definitions
                                    |> Map.tryFind current
                                    |> Option.map (fun d -> ChecksContracts.references d.Body)
                                    |> Option.defaultValue Set.empty

                                let seen = seen.Add current
                                walk seen (pending + (next - seen))

                    let found = walk Set.empty (Set.singleton name)
                    closures[name] <- found
                    found

            let postconditions =
                prepared.Contracts
                |> List.map (fun contract -> contract.Declaration.Name, contract.Function.Name)
                |> Map.ofList

            let callChecks (name: GlobalName) =
                answers
                |> List.filter (fun a ->
                    a.Property.Module = name.Module
                    && a.Property.Name.StartsWith(name.Name + "/requires", StringComparison.Ordinal))

            let state = Dictionary<GlobalName, string option>()

            let rec prerequisite active target =
                match state.TryGetValue target with
                | true, found -> found
                | _ when active |> Set.contains target ->
                    Some($"cyclic contracts for {qualified target} have no established proof")
                | _ ->
                    let active = active.Add target

                    let posts =
                        postconditions |> Map.toList |> List.filter (snd >> (=) target) |> List.map fst

                    let dependencies = (target :: posts) |> List.map reached |> Set.unionMany

                    let own =
                        posts
                        |> List.tryPick (fun property ->
                            match Map.tryFind property answersByName with
                            | Some a when a.Verdict = Verdict.Proved -> None
                            | Some a ->
                                Some(
                                    $"{qualified target} contract {property.Name.Split('/') |> Array.last} is {a.Verdict.ToString().ToLowerInvariant()}: fix that first"
                                )
                            | None -> Some($"{qualified target} contract {property.Name} was not checked"))

                    let result =
                        match Map.tryFind target blocked, own with
                        | Some reason, _ -> Some(qualified target + ": " + reason)
                        | _, Some reason -> Some reason
                        | _ ->
                            match
                                (dependencies
                                 |> Seq.collect callChecks
                                 |> Seq.tryFind (fun a -> a.Verdict <> Verdict.Proved))
                            with
                            | Some a ->
                                Some($"{qualified target} must first meet {a.Property.Name}: {a.Diagnostic.Found}")
                            | None ->
                                let ruleFailure =
                                    answers
                                    |> List.tryFind (fun a ->
                                        a.Property.Module = target.Module
                                        && a.Property.Name.StartsWith(target.Name + "/", StringComparison.Ordinal)
                                        && not (a.Property.Name.Contains "/requires")
                                        && a.Verdict <> Verdict.Proved)

                                match ruleFailure with
                                | Some a ->
                                    Some($"{qualified target} must first keep {a.Property.Name}: {a.Diagnostic.Found}")
                                | None ->
                                    dependencies
                                    |> Set.remove target
                                    |> Seq.filter prepared.Premises.ContainsKey
                                    |> Seq.tryPick (prerequisite active)

                    state[target] <- result
                    result

            let summaries =
                prepared.Contracts
                |> List.groupBy (fun c -> c.Function.Name)
                |> List.choose (fun (name, cs) ->
                    if prerequisite Set.empty name |> Option.isNone then
                        Some(name, cs |> List.map (fun c -> c.Requires, c.Ensures))
                    else
                        None)
                |> Map.ofList

            let modular =
                lazy
                    (let rules =
                        ChecksRules.prepareWith prepared.Forced prepared.Premises prepared.Modules

                     rules.Modules
                     |> Map.values
                     |> Seq.collect Definitions.ofModule
                     |> Seq.map (fun d -> d.Name, d)
                     |> Map.ofSeq)

            let inputTypes =
                prepared.Modules
                |> Map.values
                |> Seq.collect _.Types
                |> Seq.filter (fun t -> not (foreignTypes.Contains t.Name))
                |> Seq.map (fun t -> t.Name, t)
                |> Map.ofSeq

            let opaque =
                prepared.Modules
                |> Map.values
                |> Seq.collect (fun m ->
                    m.Types
                    |> List.choose (fun kind ->
                        let primitive =
                            Language.primitive kind.Name |> Option.exists ((<>) Primitive.List)
                            || (Language.isCorePackage kind.Name.Module.Package
                                && kind.Name.Module.Name = [ "Basics" ]
                                && kind.Name.Name = "Never")

                        if
                            not primitive
                            && not kind.Cases.IsEmpty
                            && kind.Cases |> List.forall (fun (c, _) -> not (m.Exports.Contains c.Name))
                        then
                            Some kind.Name
                        else
                            None))
                |> Set.ofSeq
                |> Set.union foreignTypes

            let answers =
                answers
                |> List.map (fun result ->
                    if result.Verdict = Verdict.Refuted then
                        result
                    else
                        let original =
                            { result.Property with
                                Name = result.Property.Name.Split('/')[0] }

                        let seed =
                            if definitions.ContainsKey result.Property then
                                result.Property
                            else
                                original

                        let dependencies = reached seed
                        let ownPost = Map.tryFind result.Property postconditions

                        let needed =
                            dependencies
                            |> Set.filter prepared.Premises.ContainsKey
                            |> Set.filter (fun name -> Some name <> ownPost)

                        let blocker =
                            let entry =
                                if prepared.Premises.ContainsKey original then
                                    Map.tryFind original blocked
                                else
                                    None

                            match entry with
                            | Some reason -> Some(qualified original + ": " + reason)
                            | None ->
                                match needed |> Seq.tryPick (prerequisite Set.empty) with
                                | Some reason -> Some reason
                                | None ->
                                    dependencies
                                    |> Seq.collect callChecks
                                    |> Seq.tryFind (fun a -> a.Verdict <> Verdict.Proved)
                                    |> Option.map (fun a -> $"first meet {qualified a.Property}: {a.Diagnostic.Found}")

                        match blocker with
                        | None when not (defaultArg quick false) && not summaries.IsEmpty ->
                            let known = summaries |> Map.filter (fun name _ -> Some name <> ownPost)

                            if Set.intersect (known |> Map.keys |> Set.ofSeq) dependencies |> Set.isEmpty then
                                result
                            else
                                match Map.tryFind result.Property modular.Value with
                                | Some definition ->
                                    match ChecksInput.make inputTypes (fst (arrows definition.Body.Type)) with
                                    | Ok plan when not plan.Bounded ->
                                        match
                                            ChecksZ3.solveWith
                                                Map.empty
                                                known
                                                inputTypes
                                                { Path = ChecksZ3.findZ3 ()
                                                  Timeout = 2000 }
                                                trusted
                                                reviewed
                                                opaque
                                                modular.Value
                                                definition
                                                plan
                                        with
                                        | ChecksZ3.Valid ->
                                            { result with
                                                Verdict = Verdict.Proved
                                                Counterexample = None
                                                Diagnostic =
                                                    { result.Diagnostic with
                                                        Code = "Q001"
                                                        Found =
                                                            "proved: signed 64-bit inputs and checked overflow; caller uses proved contracts without expanding their bodies" } }
                                        // Abstract outputs need not be reachable. Only compiled replay of the real
                                        // program can turn a candidate into a failure; this pass only adds proofs.
                                        | _ -> result
                                    | _ -> result
                                | None -> result
                        | None -> result
                        | Some reason ->
                            { result with
                                Verdict = Verdict.Unknown
                                Counterexample = None
                                Diagnostic =
                                    { result.Diagnostic with
                                        Code = "Q003"
                                        Found = "unknown: " + reason
                                        Hint = "Fix the prerequisite contract or call before relying on its promises." } })

            let quoteCall (answer: Answer) =
                match Map.tryFind answer.Property prepared.Locations with
                | None -> answer
                | Some conditions ->
                    let quoted =
                        conditions
                        |> List.map (fun condition ->
                            let owner = modules[condition.Function.Module]

                            "`"
                            + condition.Text
                            + "` at "
                            + owner.Path
                            + ":"
                            + string condition.Range.Start.Line)
                        |> String.concat "; "

                    { answer with
                        Diagnostic =
                            { answer.Diagnostic with
                                Found = answer.Diagnostic.Found + "; condition " + quoted } }

            { report with
                Answers =
                    (errors @ answers)
                    |> List.filter (fun answer ->
                        not (answer.Property.Name.EndsWith("/$entry", StringComparison.Ordinal)))
                    |> List.map (finish >> quoteCondition modules >> quoteCall) }
            |> withNotices modules
        elif ChecksRules.hasRules modules then
            this.RunRules(modules, Set.empty, Map.empty, ?quick = quick)
            |> withNotices modules
        else
            this.RunCore(modules, Set.empty, Map.empty, Map.empty, ?quick = quick)
            |> withNotices modules

let text (report: Report) =
    let notice =
        report.Notice |> Option.map (fun n -> n + "\n") |> Option.defaultValue ""

    notice + (report.Answers |> List.map _.Diagnostic |> Diagnostics.text)

let json lineAt (report: Report) =
    let notice =
        report.Notice
        |> Option.map (fun n -> ",\"notice\":" + System.Text.Json.JsonSerializer.Serialize n)
        |> Option.defaultValue ""

    $"{{\"version\":1{notice},\"diagnostics\":{Diagnostics.jsonArray lineAt (report.Answers |> List.map _.Diagnostic)}}}\n"
