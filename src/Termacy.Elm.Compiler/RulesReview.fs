/// Review is a proposal, never an approval. Hosts keep the signing key outside the agent's authority.
module Termacy.Elm.Compiler.RulesReview

open System
open System.Collections.Generic
open System.Diagnostics
open System.Security.Cryptography
open System.Text
open System.Text.Json
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

[<CLIMutable>]
type Entry =
    { Name: string
      Kind: string
      Type: string
      Elm: string
      Hash: string
      Status: string
      Touches: string array }

type Touch =
    { Function: string
      Message: string
      Fields: string array
      Values: string array
      Conservative: bool }

type Background =
    { Findings: string array
      Attempts: int
      TimedOut: bool }

let private name (n: GlobalName) =
    String.concat "." (n.Module.Name @ [ n.Name ])

let private hash (text: string) =
    SHA256.HashData(Encoding.UTF8.GetBytes text) |> Convert.ToHexString

let payload (entries: Entry array) =
    JsonSerializer.Serialize(entries |> Array.sortBy _.Name)

/// Rules found in lowered core modules, before any checking: the declaration, the opaque type it guards, and its Elm text.
let rules (modules: Map<ModuleId, Module>) : Entry array =
    (ChecksRules.prepare modules).Rules
    |> List.map (fun rule ->
        // A rule guards a type declared beside it, so the type's own name is enough for look; the review lock keeps the
        // qualified form through snapshot.
        let guarded =
            match rule.Target with
            | Type.Named(target, []) -> target.Name
            | Type.Named(target, given) -> String.Join(" ", target.Name :: List.map CoreText.typeText given)
            | _ -> CoreText.typeText rule.Target

        { Name = name rule.Definition.Name
          Kind = "rule"
          Type = guarded
          Elm = rule.Text
          Hash = hash rule.Text
          Status = "annotation"
          Touches = [||] })
    |> List.sortBy _.Name
    |> List.toArray

/// Rules found in a checked snapshot, without running the checker. Only application modules can hold rules; the pinned
/// libraries are never lowered for a look.
let annotatedRules
    (catalog: Bootstrap.Catalog)
    (snapshot: Session.Snapshot)
    (interfaces: Map<ModuleId, Interface>)
    : Entry array =
    Session.modules snapshot
    |> Map.filter (fun id _ -> id.Package = "app")
    |> Map.map (fun _ item -> Lower.run (Bootstrap.meanings catalog) interfaces item)
    |> rules

/// The verifier accepts only a caller-pinned public key; neither project files nor proposals choose one.
let readApproved (publicKey: string) (text: string) (signature: string) : Result<Entry array, string> =
    try
        use verifier = ECDsa.Create()
        verifier.ImportFromPem publicKey

        if
            not (
                verifier.VerifyData(
                    Encoding.UTF8.GetBytes text,
                    Convert.FromBase64String signature,
                    HashAlgorithmName.SHA256
                )
            )
        then
            Error "Rule lock has no valid human approval signature."
        else
            let entries = JsonSerializer.Deserialize<Entry array> text

            if isNull entries || entries |> Array.exists (fun e -> e.Hash <> hash e.Elm) then
                Error "Rule lock text does not match its hashes."
            else
                Ok entries
    with _ ->
        Error "Rule lock has no valid human approval signature."

let propose (before: Entry array) (after: Entry array) =
    let old = before |> Array.map (fun e -> e.Name, e) |> Map.ofArray
    let fresh = after |> Array.map (fun e -> e.Name, e) |> Map.ofArray
    let changes = ResizeArray<int * string * string>()

    let add priority title (a: Entry option) (b: Entry option) =
        let entry = b |> Option.orElse a |> Option.get

        let text value =
            value |> Option.map _.Elm |> Option.defaultValue "(absent)"

        changes.Add(
            priority,
            entry.Name,
            $"## {title}: {entry.Name} ({entry.Type})\nBefore:\n```elm\n{text a}\n```\nAfter:\n```elm\n{text b}\n```\n"
        )

    for KeyValue(key, entry) in old do
        match Map.tryFind key fresh with
        | None when entry.Kind = "rule" -> add 0 "removed rule" (Some entry) None
        | Some other when entry.Kind = "rule" && entry.Hash <> other.Hash ->
            add 0 "potentially weakened rule" (Some entry) (Some other)
        | Some other when entry.Status = "proved" && other.Status <> "proved" ->
            add 0 "rule no longer proved" (Some entry) (Some other)
        | Some other when entry.Status <> "unknown" && other.Status = "unknown" ->
            add 1 "new unknown" (Some entry) (Some other)
        | _ -> ()

    for KeyValue(key, entry) in fresh do
        if not (old.ContainsKey key) then
            if entry.Kind = "rule" then
                add 2 "new rule" None (Some entry)
            elif entry.Status = "unknown" then
                add 1 "new unknown" None (Some entry)

    let body =
        changes
        |> Seq.sortBy (fun (priority, key, _) -> priority, key)
        |> Seq.map (fun (_, _, text) -> text)
        |> String.concat "\n"

    let touched entries =
        entries |> Array.collect _.Touches |> Set.ofArray

    let added =
        Set.difference (touched after) (touched before)
        |> Seq.map (fun item ->
            let parts = item.Split '|'

            if parts.Length = 3 then
                $"- {parts[1]} can now also change or request `{parts[2]}` ({parts[0]})"
            else
                "- " + item)
        |> String.concat "\n"

    "# Rule review — proposal only\n\n"
    + body
    + "\n## What steps may touch\n"
    + added
    + "\n\n## Current rules\n"
    + (after
       |> Array.filter (fun e -> e.Kind = "rule")
       |> Array.map (fun e -> $"- {e.Type}: {e.Name} — {e.Status}")
       |> String.concat "\n")
    + "\n"

let private arrows = Arrows.split

let touches (modules: Map<ModuleId, Module>) =
    let definitions =
        modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq

    let output = ResizeArray<Touch>()
    let result = Arrows.split >> snd
    let primitive (t: GlobalName) = Language.primitive t |> Option.isSome

    let rec opaque =
        function
        | Type.Tuple items -> items |> List.exists opaque
        | Type.Record(fields, _) -> fields |> Map.exists (fun _ kind -> opaque kind)
        | Type.Named(t, _) when not (primitive t) ->
            match Map.tryFind t.Module modules with
            | Some home ->
                home.Types
                |> List.exists (fun d ->
                    d.Name = t
                    && d.Cases |> List.forall (fun (c, _) -> not (home.Exports.Contains c.Name)))
            | None -> true
        | _ -> false

    for KeyValue(_, home) in modules do
        if home.Id.Package = "app" then
            for _, members in home.Definitions do
                for definition in members do
                    let args, answer = arrows definition.Body.Type

                    match definition.Body.Form, args, answer with
                    | Form.Lambda(parameters, body), message :: _, Type.Tuple(Type.Record(fields, None) :: otherResults) when
                        fields.Count > 0
                        ->
                        let allFields = fields |> Map.keys |> Set.ofSeq
                        let values = HashSet<string>()
                        let mutable conservative = false

                        let rec producers active (expr: Expr) =
                            match expr.Form with
                            | Form.Global(g, _) when not (Set.contains g active) ->
                                if opaque (result expr.Type) then
                                    values.Add(name g) |> ignore

                                match Map.tryFind g definitions with
                                | Some d -> producers (active.Add g) d.Body
                                | None ->
                                    conservative <- true
                                    values.Add "*" |> ignore
                            | Form.External(view, _) when opaque (result expr.Type) -> values.Add view |> ignore
                            | Form.Constructor(ctor, _) when
                                otherResults
                                |> List.exists (function
                                    | Type.Named(t, _) -> t = ctor.Type
                                    | _ -> false)
                                ->
                                values.Add(name ctor.Type + "." + ctor.Name) |> ignore
                            | Form.Apply({ Form = Form.Local _ }, _) ->
                                conservative <- true
                                values.Add "*" |> ignore
                            | _ -> ()

                            Exprs.children expr.Form |> List.iter (producers active)

                        let rec changed active env (expr: Expr) =
                            let self = changed active env

                            match expr.Form with
                            | Form.Tuple(first :: _) -> self first
                            | Form.Local(id, _) ->
                                Map.tryFind id env
                                |> Option.defaultWith (fun () ->
                                    conservative <- true
                                    allFields)
                            | Form.Update(target, replacements) ->
                                Set.union (self target) (replacements |> List.map fst |> Set.ofList)
                            | Form.Record replacements ->
                                replacements
                                |> List.choose (fun (label, value) ->
                                    match value.Form with
                                    | Form.Part({ Form = Form.Local(id, _) }, Step.Label original) when
                                        label = original && Map.tryFind id env = Some Set.empty
                                        ->
                                        None
                                    | _ -> Some label)
                                |> Set.ofList
                            | Form.If(_, yes, no) -> Set.union (self yes) (self no)
                            | Form.Match(_, _, branches) -> branches |> List.map (fun b -> self b.Body) |> Set.unionMany
                            | Form.Let(g, body) ->
                                let own =
                                    g.Bindings
                                    |> List.fold (fun e b -> e |> Map.add b.Local (changed active e b.Body)) env

                                changed active own body
                            | Form.Apply({ Form = Form.Global(g, _) }, arguments) when not (Set.contains g active) ->
                                match Map.tryFind g definitions with
                                | Some { Body = { Form = Form.Lambda(ps, inner) } } when ps.Length = arguments.Length ->
                                    let own =
                                        List.zip ps arguments
                                        |> List.fold (fun env (p, value) -> env |> Map.add p.Local (self value)) env

                                    changed (active.Add g) own inner
                                | _ ->
                                    conservative <- true
                                    allFields
                            | _ ->
                                conservative <- true
                                allFields

                        let baseEnv =
                            parameters
                            |> List.skip 1
                            |> List.truncate 1
                            |> List.filter (fun p -> p.Type = Type.Record(fields, None))
                            |> List.map (fun p -> p.Local, Set.empty)
                            |> Map.ofList

                        let cases =
                            match body.Form, message with
                            | Form.Match({ Form = Form.Local(id, _) }, tree, branches), _ when
                                id = parameters.Head.Local
                                ->
                                let rec leaves label =
                                    function
                                    | Tree.Leaf(i, _) -> [ label, branches[i].Body ]
                                    | Tree.Switch(_, tests, otherwise) ->
                                        (tests
                                         |> List.collect (fun (test, next) ->
                                             leaves
                                                 (match test with
                                                  | Test.Case c when label = "*" -> c.Name
                                                  | _ -> label)
                                                 next))
                                        @ (otherwise |> Option.map (leaves "*") |> Option.defaultValue [])

                                leaves "*" tree
                            | _ ->
                                match message with
                                | Type.Named(kind, _) ->
                                    match
                                        Map.tryFind kind.Module modules
                                        |> Option.bind (fun m -> m.Types |> List.tryFind (fun t -> t.Name = kind))
                                    with
                                    | Some t when not t.Cases.IsEmpty ->
                                        t.Cases |> List.map (fun (ctor, _) -> ctor.Name, body)
                                    | _ -> [ "*", body ]
                                | _ -> [ "*", body ]

                        for message, branch in cases do
                            values.Clear()
                            conservative <- message = "*"
                            producers Set.empty branch
                            let changed = changed Set.empty baseEnv branch

                            output.Add
                                { Function = name definition.Name
                                  Message = message
                                  Fields = Set.toArray changed
                                  Values = values |> Seq.sort |> Seq.toArray
                                  Conservative = conservative }
                    | Form.Lambda _, Type.Named(message, _) :: arguments, Type.Tuple(model :: _) when
                        arguments |> List.contains model
                        ->
                        let cases =
                            Map.tryFind message.Module modules
                            |> Option.bind (fun m -> m.Types |> List.tryFind (fun t -> t.Name = message))
                            |> Option.map (fun t -> t.Cases |> List.map (fun (c, _) -> c.Name))
                            |> Option.defaultValue [ "*" ]

                        for case in cases do
                            output.Add
                                { Function = name definition.Name
                                  Message = case
                                  Fields = [| "*" |]
                                  Values = [| "*" |]
                                  Conservative = true }
                    | _ -> ()

    output |> Seq.sortBy (fun t -> t.Function, t.Message) |> Seq.toArray

let snapshot modules (report: Checks.Report) =
    let prepared = ChecksRules.prepare modules

    let touched =
        touches modules
        |> Array.collect (fun t ->
            Array.append t.Fields t.Values
            |> Array.map (fun field -> $"{t.Function}|{t.Message}|{field}"))

    let rules =
        prepared.Rules
        |> List.map (fun rule ->
            let relevant =
                report.Answers
                |> List.filter (fun a -> a.Property.Name.EndsWith("/" + rule.Label, StringComparison.Ordinal))

            let status =
                if relevant.IsEmpty then
                    "unknown: no exposed producer"
                elif relevant |> List.exists (fun a -> a.Verdict = Checks.Verdict.Refuted) then
                    "refuted"
                elif relevant |> List.exists (fun a -> a.Verdict = Checks.Verdict.Unknown) then
                    "unknown"
                else
                    "proved"

            { Name = name rule.Definition.Name
              Kind = "rule"
              Type = CoreText.typeText rule.Target
              Elm = rule.Text
              Hash = hash rule.Text
              Status = status
              Touches = touched })

    let conditions =
        [ for owner in modules |> Map.values do
              for condition in owner.Conditions do
                  let label =
                      (if condition.Kind = Requires then "requires" else "ensures")
                      + string condition.Number

                  let subject =
                      { condition.Function with
                          Name = condition.Function.Name + "/" + label }

                  let text =
                      owner.SourceText.Substring(
                          condition.Range.Start.Offset,
                          condition.Range.End.Offset - condition.Range.Start.Offset
                      )

                  let status =
                      report.Answers
                      |> List.tryFind (fun answer -> answer.Property = subject)
                      |> Option.map (fun answer -> answer.Verdict.ToString().ToLowerInvariant())
                      |> Option.defaultValue "premise"

                  yield
                      { Name = name subject
                        Kind = (if condition.Kind = Requires then "requires" else "ensures")
                        Type = CoreText.typeText condition.Predicate.Type
                        Elm = text
                        Hash = hash text
                        Status = status
                        Touches = touched } ]

    let conditionNames = conditions |> List.map _.Name |> Set.ofList

    let obligations =
        report.Answers
        |> List.filter (fun answer -> not (conditionNames.Contains(name answer.Property)))
        |> List.choose (fun answer ->
            let owner = modules[answer.Property.Module]

            let original =
                { answer.Property with
                    Name = answer.Property.Name.Split('/')[0] }

            let definition = Definitions.tryFind owner original

            definition
            |> Option.map (fun definition ->
                let range = owner.Sites[definition.Body.Site]

                let start =
                    owner.Annotations
                    |> Map.tryFind original
                    |> Option.map (fun a -> a.Range.Start.Offset)
                    |> Option.defaultValue range.Start.Offset

                let start = owner.SourceText.LastIndexOf('\n', max 0 (start - 1)) + 1
                let text = owner.SourceText.Substring(start, max 0 (range.End.Offset - start))

                { Name = name answer.Property
                  Kind = "obligation"
                  Type = CoreText.typeText definition.Body.Type
                  Elm = text
                  Hash = hash text
                  Status =
                    (if answer.Bound.IsSome then
                         "bounded"
                     else
                         answer.Verdict.ToString().ToLowerInvariant())
                  Touches = touched }))

    rules @ conditions @ obligations |> List.sortBy _.Name |> List.toArray

let background (checker: Checks.Checker) (modules: Map<ModuleId, Module>) milliseconds maximum =
    let timer = Stopwatch.StartNew()
    let findings = ResizeArray<string>()
    let prepared = ChecksRules.prepare modules
    let mutable attempts = 0
    let baseline = checker.Run modules

    for answer in baseline.Answers do
        if answer.Diagnostic.Found.Contains "contradictory" then
            findings.Add answer.Diagnostic.Found

    let rec always =
        function
        | { Form = Form.Constant(Constant.Bool true) } -> true
        | { Form = Form.Lambda(_, body) } -> always body
        | { Form = Form.Match({ Form = Form.Local _ }, _, branches) } ->
            branches |> List.forall (fun b -> always b.Body)
        | _ -> false
    // Isolate rule truth over arbitrary values from the producer obligations.
    let tautologies =
        modules
        |> Map.map (fun _ m ->
            let names =
                prepared.Rules
                |> List.filter (fun r -> r.Definition.Name.Module = m.Id)
                |> List.map (fun r -> r.Definition.Name.Name)
                |> Set.ofList

            { m with
                Annotations = Map.empty
                Path = (if names.IsEmpty then m.Path else "checks/" + m.Path)
                Exports = names })

    if timer.ElapsedMilliseconds < int64 milliseconds then
        let report = checker.Run(tautologies, quick = true)

        for answer in report.Answers do
            if answer.Verdict = Checks.Verdict.Proved then
                let unconditional =
                    prepared.Rules
                    |> List.exists (fun r -> r.Definition.Name = answer.Property && always r.Definition.Body)

                findings.Add(
                    $"{name answer.Property} accepts every encoded value"
                    + (if unconditional then
                           " and is true for any implementation"
                       else
                           "; it may give false comfort")
                )

    let definitions =
        modules
        |> Map.values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq

    let comparisons = ChecksPrimitives.comparisonMutations

    let externalName view =
        definitions
        |> Map.toSeq
        |> Seq.tryPick (fun (name, d) ->
            match d.Body.Form with
            | Form.External(v, _) when v = view -> Some name
            | _ -> None)

    let rec mutations (home: Module) (expr: Expr) =
        seq {
            let text (expr: Expr) =
                let range = home.Sites[expr.Site]
                home.SourceText.Substring(range.Start.Offset, range.End.Offset - range.Start.Offset)

            match expr.Form with
            | Form.Constant(Constant.Number(Integer n)) ->
                if n < bigint Int64.MaxValue then
                    yield
                        { expr with
                            Form = Form.Constant(Constant.Number(Integer(n + 1I))) },
                        expr.Site,
                        text expr,
                        string (n + 1I)
            | Form.Global(globalName, given) ->
                for original, replacement, before, after in comparisons do
                    match externalName original, externalName replacement with
                    | Some current, Some alternate when current = globalName ->
                        yield
                            { expr with
                                Form = Form.Global(alternate, given) },
                            expr.Site,
                            before,
                            after
                    | _ -> ()
            | Form.If(condition, yes, no) when yes <> no ->
                yield
                    { expr with
                        Form = Form.If(condition, no, yes) },
                    expr.Site,
                    text expr,
                    $"if {text condition} then {text no} else {text yes}"
            | _ -> ()

            let rebuild old make =
                mutations home old
                |> Seq.map (fun (fresh, site, before, after) -> { expr with Form = make fresh }, site, before, after)

            match expr.Form with
            | Form.Lambda(ps, body) -> yield! rebuild body (fun b -> Form.Lambda(ps, b))
            | Form.Apply(head, args) ->
                yield! rebuild head (fun fresh -> Form.Apply(fresh, args))

                for i in 0 .. args.Length - 1 do
                    yield! rebuild args[i] (fun a -> Form.Apply(head, List.updateAt i a args))
            | Form.Tuple items ->
                for i in 0 .. items.Length - 1 do
                    yield! rebuild items[i] (fun a -> Form.Tuple(List.updateAt i a items))
            | Form.List items ->
                for i in 0 .. items.Length - 1 do
                    yield! rebuild items[i] (fun a -> Form.List(List.updateAt i a items))
            | Form.Record fields ->
                for i in 0 .. fields.Length - 1 do
                    yield! rebuild (snd fields[i]) (fun a -> Form.Record(List.updateAt i (fst fields[i], a) fields))
            | Form.Update(target, fields) ->
                if
                    fields
                    |> List.exists (fun (label, value) -> value.Form <> Form.Part(target, Step.Label label))
                then
                    yield { expr with Form = target.Form }, expr.Site, text expr, text target

                for i in 0 .. fields.Length - 1 do
                    yield!
                        rebuild (snd fields[i]) (fun a ->
                            Form.Update(target, List.updateAt i (fst fields[i], a) fields))
            | Form.If(c, y, n) ->
                yield! rebuild c (fun a -> Form.If(a, y, n))
                yield! rebuild y (fun a -> Form.If(c, a, n))
                yield! rebuild n (fun a -> Form.If(c, y, a))
            | Form.Match(s, t, bs) ->
                yield! rebuild s (fun a -> Form.Match(a, t, bs))

                for i in 0 .. bs.Length - 1 do
                    yield! rebuild bs[i].Body (fun a -> Form.Match(s, t, List.updateAt i { bs[i] with Body = a } bs))
            | Form.Part(target, step) -> yield! rebuild target (fun a -> Form.Part(a, step))
            | Form.Negate target -> yield! rebuild target Form.Negate
            | Form.Let(group, body) ->
                yield! rebuild body (fun a -> Form.Let(group, a))

                for i in 0 .. group.Bindings.Length - 1 do
                    yield!
                        rebuild group.Bindings[i].Body (fun a ->
                            Form.Let(
                                { group with
                                    Bindings = List.updateAt i { group.Bindings[i] with Body = a } group.Bindings },
                                body
                            ))
            | Form.Constant _
            | Form.Local _
            | Form.Global _
            | Form.External _
            | Form.Constructor _ -> ()
        }

    let candidates =
        seq {
            for KeyValue(_, home) in modules do
                if home.Id.Package = "app" then
                    for _, members in home.Definitions do
                        for definition in members do
                            let proved =
                                baseline.Answers
                                |> List.exists (fun a ->
                                    a.Property.Module = home.Id
                                    && a.Property.Name.StartsWith(definition.Name.Name + "/", StringComparison.Ordinal)
                                    && a.Verdict = Checks.Verdict.Proved)

                            if
                                proved
                                && not (prepared.Rules |> List.exists (fun r -> r.Definition.Name = definition.Name))
                            then
                                for mutation in mutations home definition.Body do
                                    yield home, definition, mutation
        }

    for home, definition, (replacement, site, before, after) in candidates |> Seq.truncate maximum do
        if timer.ElapsedMilliseconds < int64 milliseconds then
            attempts <- attempts + 1

            let modified =
                { home with
                    Definitions =
                        home.Definitions
                        |> List.map (fun (recursive, members) ->
                            recursive,
                            members
                            |> List.map (fun d ->
                                if d.Name = definition.Name then
                                    { d with Body = replacement }
                                else
                                    d)) }

            let report = checker.Run(modules.Add(home.Id, modified), quick = true)

            if not (report.Answers |> List.exists (fun a -> a.Verdict = Checks.Verdict.Refuted)) then
                let range = home.Sites[site]
                findings.Add($"no rule notices if `{before}` becomes `{after}` at {home.Path}:{range.Start.Line}")

    { Findings = findings.ToArray()
      Attempts = attempts
      TimedOut = timer.ElapsedMilliseconds >= int64 milliseconds }
