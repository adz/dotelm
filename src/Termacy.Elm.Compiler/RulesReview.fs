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
type Entry = {
    Name: string
    Kind: string
    Type: string
    Elm: string
    Hash: string
    Status: string
    Touches: string array
}
type Touch = { Function: string; Message: string; Fields: string array; Values: string array; Conservative: bool }
type Background = { Findings: string array; Attempts: int; TimedOut: bool }

let private name (globalName: GlobalName) = String.concat "." (globalName.Module.Name @ [ globalName.Name ])
let private hash (text: string) = SHA256.HashData(Encoding.UTF8.GetBytes text) |> Convert.ToHexString
let private indexDefinitions (modules: Map<ModuleId, Module>) =
    modules
    |> Map.values
    |> Seq.collect Definitions.ofModule
    |> Seq.map (fun definition -> definition.Name, definition)
    |> Map.ofSeq

let payload (entries: Entry array) = JsonSerializer.Serialize(entries |> Array.sortBy _.Name)

/// Rules found in lowered core modules, before any checking: the declaration, the opaque type it guards, and its Elm text.
let rules (modules: Map<ModuleId, Module>) : Entry array =
    (ChecksRules.prepare modules).Rules
    |> List.map (fun rule ->
        // The local type name is enough for look; the review lock keeps the qualified form through snapshot.
        let guarded =
            match rule.Target with
            | Type.Named(target, []) -> target.Name
            | Type.Named(target, given) -> String.Join(" ", target.Name :: List.map CoreText.typeText given)
            | _ -> CoreText.typeText rule.Target
        {
            Name = name rule.Definition.Name
            Kind = "rule"
            Type = guarded
            Elm = rule.Text
            Hash = hash rule.Text
            Status = "annotation"
            Touches = [||]
        })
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
    |> Map.filter (fun moduleId _ -> moduleId.Package = "app")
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
            if isNull entries || entries |> Array.exists (fun entry -> entry.Hash <> hash entry.Elm) then
                Error "Rule lock text does not match its hashes."
            else
                Ok entries
    with _ ->
        Error "Rule lock has no valid human approval signature."

type private TouchLocation = { Function: string; Message: string; Target: string }
let private formatTouch (location: TouchLocation) = $"{location.Function}|{location.Message}|{location.Target}"
let private parseTouch (text: string) =
    match text.Split '|' with
    | [| functionName; message; target |] -> Some { Function = functionName; Message = message; Target = target }
    | _ -> None

let propose (before: Entry array) (after: Entry array) =
    let previous = before |> Array.map (fun entry -> entry.Name, entry) |> Map.ofArray
    let current = after |> Array.map (fun entry -> entry.Name, entry) |> Map.ofArray
    let changes = ResizeArray<int * string * string>()
    let add priority title (beforeEntry: Entry option) (afterEntry: Entry option) =
        let entry = afterEntry |> Option.orElse beforeEntry |> Option.get
        let text value = value |> Option.map _.Elm |> Option.defaultValue "(absent)"
        let beforeBlock = $"## {title}: {entry.Name} ({entry.Type})\nBefore:\n```elm\n{text beforeEntry}\n```\n"
        let afterBlock = $"After:\n```elm\n{text afterEntry}\n```\n"
        changes.Add(priority, entry.Name, beforeBlock + afterBlock)
    for KeyValue(key, entry) in previous do
        match Map.tryFind key current with
        | None when entry.Kind = "rule" -> add 0 "removed rule" (Some entry) None
        | Some other when entry.Kind = "rule" && entry.Hash <> other.Hash ->
            add 0 "potentially weakened rule" (Some entry) (Some other)
        | Some other when entry.Status = "proved" && other.Status <> "proved" ->
            add 0 "rule no longer proved" (Some entry) (Some other)
        | Some other when entry.Status <> "unknown" && other.Status = "unknown" ->
            add 1 "new unknown" (Some entry) (Some other)
        | _ -> ()
    for KeyValue(key, entry) in current do
        if not (previous.ContainsKey key) then
            match entry.Kind, entry.Status with
            | "rule", _ -> add 2 "new rule" None (Some entry)
            | _, "unknown" -> add 1 "new unknown" None (Some entry)
            | _ -> ()
    let body =
        changes
        |> Seq.sortBy (fun (priority, key, _) -> priority, key)
        |> Seq.map (fun (_, _, text) -> text)
        |> String.concat "\n"
    let touched entries = entries |> Array.collect _.Touches |> Set.ofArray
    let added =
        Set.difference (touched after) (touched before)
        |> Seq.map (fun item ->
            match parseTouch item with
            | Some location ->
                $"- {location.Message} can now also change or request `{location.Target}` ({location.Function})"
            | None -> "- " + item)
        |> String.concat "\n"
    "# Rule review — proposal only\n\n"
    + body
    + "\n## What steps may touch\n"
    + added
    + "\n\n## Current rules\n"
    + (after
       |> Array.filter (fun entry -> entry.Kind = "rule")
       |> Array.map (fun entry -> $"- {entry.Type}: {entry.Name} — {entry.Status}")
       |> String.concat "\n")
    + "\n"

let rec private isOpaque (modules: Map<ModuleId, Module>) =
    function
    | Type.Tuple items -> items |> List.exists (isOpaque modules)
    | Type.Record(fields, _) -> fields |> Map.exists (fun _ kind -> isOpaque modules kind)
    | Type.Named(typeName, _) when Language.primitive typeName |> Option.isNone ->
        match Map.tryFind typeName.Module modules with
        | Some owner ->
            owner.Types
            |> List.exists (fun definition ->
                definition.Name = typeName
                && definition.Cases
                   |> List.forall (fun (constructor, _) -> not (owner.Exports.Contains constructor.Name)))
        | None -> true
    | _ -> false

type private TouchContext = {
    Modules: Map<ModuleId, Module>
    Definitions: Map<GlobalName, Definition>
    AllFields: Set<string>
    RecordFields: Map<string, Type>
    OtherResults: Type list
}
type private ValueTouches = { Values: Set<string>; Conservative: bool }
type private FieldTouches = { Fields: Set<string>; Conservative: bool }

let private mergeValues left right = {
    Values = Set.union left.Values right.Values
    Conservative = left.Conservative || right.Conservative
}
let rec private producedValues context active (expression: Expr) : ValueTouches =
    let known values = { Values = Set.ofList values; Conservative = false }
    let own =
        match expression.Form with
        | Form.Global(globalName, _) when not (Set.contains globalName active) ->
            let values =
                if isOpaque context.Modules (snd (Arrows.split expression.Type)) then
                    known [ name globalName ]
                else
                    known []
            let dependency =
                match Map.tryFind globalName context.Definitions with
                | Some definition -> producedValues context (Set.add globalName active) definition.Body
                | None -> { Values = Set.singleton "*"; Conservative = true }
            mergeValues values dependency
        | Form.External(view, _) when isOpaque context.Modules (snd (Arrows.split expression.Type)) -> known [ view ]
        | Form.Constructor(constructor, _) when
            context.OtherResults
            |> List.exists (function
                | Type.Named(typeName, _) -> typeName = constructor.Type
                | _ -> false)
            ->
            known [ name constructor.Type + "." + constructor.Name ]
        | Form.Apply({ Form = Form.Local _ }, _) -> { Values = Set.singleton "*"; Conservative = true }
        | _ -> known []
    Exprs.children expression.Form |> List.map (producedValues context active) |> List.fold mergeValues own

let private mergeFields left right = {
    Fields = Set.union left.Fields right.Fields
    Conservative = left.Conservative || right.Conservative
}
let rec private changedFields context active environment (expression: Expr) : FieldTouches =
    let changed = changedFields context active environment
    let known fields = { Fields = fields; Conservative = false }
    let unknown () = { Fields = context.AllFields; Conservative = true }
    match expression.Form with
    | Form.Tuple(first :: _) -> changed first
    | Form.Local(local, _) -> Map.tryFind local environment |> Option.map known |> Option.defaultWith unknown
    | Form.Update(target, replacements) ->
        mergeFields (changed target) (known (replacements |> List.map fst |> Set.ofList))
    | Form.Record replacements ->
        replacements
        |> List.choose (fun (label, value) ->
            match value.Form with
            | Form.Part({ Form = Form.Local(local, _) }, Step.Label original) when
                label = original && Map.tryFind local environment = Some Set.empty
                ->
                None
            | _ -> Some label)
        |> Set.ofList
        |> known
    | Form.If(_, whenTrue, whenFalse) -> mergeFields (changed whenTrue) (changed whenFalse)
    | Form.Match(_, _, branches) ->
        branches |> List.map (fun branch -> changed branch.Body) |> List.fold mergeFields (known Set.empty)
    | Form.Let(group, body) ->
        let scope, conservative =
            ((environment, false), group.Bindings)
            ||> List.fold (fun (scope, conservative) binding ->
                let result = changedFields context active scope binding.Body
                Map.add binding.Local result.Fields scope, conservative || result.Conservative)
        let result = changedFields context active scope body
        { result with Conservative = conservative || result.Conservative }
    | Form.Apply({ Form = Form.Global(globalName, _) }, arguments) when not (Set.contains globalName active) ->
        match Map.tryFind globalName context.Definitions with
        | Some { Body = { Form = Form.Lambda(parameters, body) } } when parameters.Length = arguments.Length ->
            let scope, conservative =
                ((environment, false), List.zip parameters arguments)
                ||> List.fold (fun (scope, conservative) (parameter, value) ->
                    let result = changed value
                    Map.add parameter.Local result.Fields scope, conservative || result.Conservative)
            let result = changedFields context (Set.add globalName active) scope body
            { result with Conservative = conservative || result.Conservative }
        | _ -> unknown ()
    | _ -> unknown ()

let private typeCases modules (typeName: GlobalName) =
    Map.tryFind typeName.Module modules
    |> Option.bind (fun owner -> owner.Types |> List.tryFind (fun definition -> definition.Name = typeName))
    |> Option.map _.Cases

let private messageBranches modules (parameters: Parameter list) (body: Expr) message =
    match body.Form with
    | Form.Match({ Form = Form.Local(local, _) }, tree, branches) when local = parameters.Head.Local ->
        let rec leaves label =
            function
            | Tree.Leaf(index, _) -> [ label, branches[index].Body ]
            | Tree.Switch(_, tests, otherwise) ->
                (tests
                 |> List.collect (fun (test, next) ->
                     let label =
                         match test with
                         | Test.Case constructor when label = "*" -> constructor.Name
                         | _ -> label
                     leaves label next))
                @ (otherwise |> Option.map (leaves "*") |> Option.defaultValue [])
        leaves "*" tree
    | _ ->
        match message with
        | Type.Named(typeName, _) ->
            match typeCases modules typeName with
            | Some cases when not cases.IsEmpty -> cases |> List.map (fun (constructor, _) -> constructor.Name, body)
            | _ -> [ "*", body ]
        | _ -> [ "*", body ]

let private recordTouches context (definition: Definition) (parameters: Parameter list) body message =
    let environment =
        parameters
        |> List.skip 1
        |> List.truncate 1
        |> List.filter (fun parameter -> parameter.Type = Type.Record(context.RecordFields, None))
        |> List.map (fun parameter -> parameter.Local, Set.empty)
        |> Map.ofList
    [
        for message, branch in messageBranches context.Modules parameters body message do
            let values = producedValues context Set.empty branch
            let changed = changedFields context Set.empty environment branch
            yield {
                Function = name definition.Name
                Message = message
                Fields = Set.toArray changed.Fields
                Values = Set.toArray values.Values
                Conservative = message = "*" || values.Conservative || changed.Conservative
            }
    ]

let private definitionTouches modules definitions (definition: Definition) =
    let arguments, result = Arrows.split definition.Body.Type
    match definition.Body.Form, arguments, result with
    | Form.Lambda(parameters, body), message :: _, Type.Tuple(Type.Record(fields, None) :: otherResults) when
        fields.Count > 0
        ->
        let context = {
            Modules = modules
            Definitions = definitions
            AllFields = fields |> Map.keys |> Set.ofSeq
            RecordFields = fields
            OtherResults = otherResults
        }
        recordTouches context definition parameters body message
    | Form.Lambda _, Type.Named(message, _) :: arguments, Type.Tuple(model :: _) when List.contains model arguments ->
        let cases = typeCases modules message |> Option.map (List.map (fst >> _.Name)) |> Option.defaultValue [ "*" ]
        cases
        |> List.map (fun message -> {
            Function = name definition.Name
            Message = message
            Fields = [| "*" |]
            Values = [| "*" |]
            Conservative = true
        })
    | _ -> []

let touches (modules: Map<ModuleId, Module>) =
    let definitions = indexDefinitions modules
    modules
    |> Map.values
    |> Seq.filter (fun owner -> owner.Id.Package = "app")
    |> Seq.collect Definitions.ofModule
    |> Seq.collect (definitionTouches modules definitions)
    |> Seq.sortBy (fun touch -> touch.Function, touch.Message)
    |> Seq.toArray

let private ruleEntries touched (report: Checks.Report) rules =
    rules
    |> List.map (fun (rule: ChecksRules.Rule) ->
        let relevant =
            report.Answers
            |> List.filter (fun answer -> answer.Property.Name.EndsWith("/" + rule.Label, StringComparison.Ordinal))
        let status =
            match relevant with
            | [] -> "unknown: no exposed producer"
            | answers when answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Refuted) -> "refuted"
            | answers when answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Unknown) -> "unknown"
            | _ -> "proved"
        {
            Name = name rule.Definition.Name
            Kind = "rule"
            Type = CoreText.typeText rule.Target
            Elm = rule.Text
            Hash = hash rule.Text
            Status = status
            Touches = touched
        })

let private conditionEntries touched (report: Checks.Report) (modules: Map<ModuleId, Module>) = [
    for owner in modules |> Map.values do
        for condition in owner.Conditions do
            let kind = if condition.Kind = Requires then "requires" else "ensures"
            let subject = {
                condition.Function with
                    Name = condition.Function.Name + "/" + kind + string condition.Number
            }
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
            yield {
                Name = name subject
                Kind = kind
                Type = CoreText.typeText condition.Predicate.Type
                Elm = text
                Hash = hash text
                Status = status
                Touches = touched
            }
]

let private obligationEntry (modules: Map<ModuleId, Module>) touched (answer: Checks.Answer) =
    let owner = modules[answer.Property.Module]
    let original = { answer.Property with Name = answer.Property.Name.Split('/')[0] }
    Definitions.tryFind owner original
    |> Option.map (fun definition ->
        let range = owner.Sites[definition.Body.Site]
        let start =
            owner.Annotations
            |> Map.tryFind original
            |> Option.map (fun annotation -> annotation.Range.Start.Offset)
            |> Option.defaultValue range.Start.Offset
        let start = owner.SourceText.LastIndexOf('\n', max 0 (start - 1)) + 1
        let text = owner.SourceText.Substring(start, max 0 (range.End.Offset - start))
        {
            Name = name answer.Property
            Kind = "obligation"
            Type = CoreText.typeText definition.Body.Type
            Elm = text
            Hash = hash text
            Status = (if answer.Bound.IsSome then "bounded" else answer.Verdict.ToString().ToLowerInvariant())
            Touches = touched
        })

let snapshot modules (report: Checks.Report) =
    let prepared = ChecksRules.prepare modules
    let touched =
        touches modules
        |> Array.collect (fun touch ->
            Array.append touch.Fields touch.Values
            |> Array.map (fun target ->
                formatTouch { Function = touch.Function; Message = touch.Message; Target = target }))
    let rules = ruleEntries touched report prepared.Rules
    let conditions = conditionEntries touched report modules
    let conditionNames = conditions |> List.map _.Name |> Set.ofList
    let obligations =
        report.Answers
        |> List.filter (fun answer -> not (conditionNames.Contains(name answer.Property)))
        |> List.choose (obligationEntry modules touched)
    rules @ conditions @ obligations |> List.sortBy _.Name |> List.toArray

let rec private isAlwaysTrue =
    function
    | { Form = Form.Constant(Constant.Bool true) } -> true
    | { Form = Form.Lambda(_, body) } -> isAlwaysTrue body
    | { Form = Form.Match({ Form = Form.Local _ }, _, branches) } ->
        branches |> List.forall (fun branch -> isAlwaysTrue branch.Body)
    | _ -> false

let private tautologyModules rules (modules: Map<ModuleId, Module>) =
    // Isolate rule truth over arbitrary values from the producer obligations.
    modules
    |> Map.map (fun _ owner ->
        let names =
            rules
            |> List.filter (fun (rule: ChecksRules.Rule) -> rule.Definition.Name.Module = owner.Id)
            |> List.map (fun rule -> rule.Definition.Name.Name)
            |> Set.ofList
        {
            owner with
                Annotations = Map.empty
                Path = (if names.IsEmpty then owner.Path else "checks/" + owner.Path)
                Exports = names
        })

let private tautologyFindings rules (report: Checks.Report) = [
    for answer in report.Answers do
        if answer.Verdict = Checks.Verdict.Proved then
            let unconditional =
                rules
                |> List.exists (fun (rule: ChecksRules.Rule) ->
                    rule.Definition.Name = answer.Property && isAlwaysTrue rule.Definition.Body)
            yield
                $"{name answer.Property} accepts every encoded value"
                + (if unconditional then " and is true for any implementation" else "; it may give false comfort")
]

type private Mutation = { Body: Expr; Site: Site; Before: string; After: string }
type private Candidate = { Owner: Module; Definition: Definition; Mutation: Mutation }

let private sourceText (owner: Module) (expression: Expr) =
    let range = owner.Sites[expression.Site]
    owner.SourceText.Substring(range.Start.Offset, range.End.Offset - range.Start.Offset)

let private externalName definitions view =
    definitions
    |> Map.toSeq
    |> Seq.tryPick (fun (name, definition: Definition) ->
        match definition.Body.Form with
        | Form.External(candidate, _) when candidate = view -> Some name
        | _ -> None)

let private localMutations definitions owner (expression: Expr) = seq {
    let changed form before after = {
        Body = { expression with Form = form }
        Site = expression.Site
        Before = before
        After = after
    }
    let text = sourceText owner
    match expression.Form with
    | Form.Constant(Constant.Number(Integer number)) when number < bigint Int64.MaxValue ->
        yield changed (Form.Constant(Constant.Number(Integer(number + 1I)))) (text expression) (string (number + 1I))
    | Form.Global(globalName, given) ->
        for original, replacement, before, after in ChecksPrimitives.comparisonMutations do
            match externalName definitions original, externalName definitions replacement with
            | Some current, Some alternate when current = globalName ->
                yield changed (Form.Global(alternate, given)) before after
            | _ -> ()
    | Form.If(condition, whenTrue, whenFalse) when whenTrue <> whenFalse ->
        yield
            changed
                (Form.If(condition, whenFalse, whenTrue))
                (text expression)
                $"if {text condition} then {text whenFalse} else {text whenTrue}"
    | Form.Update(target, fields) when
        fields |> List.exists (fun (label, value) -> value.Form <> Form.Part(target, Step.Label label))
        ->
        yield changed target.Form (text expression) (text target)
    | _ -> ()
}

let private mutationChildren (expression: Expr) = seq {
    match expression.Form with
    | Form.Lambda(parameters, body) -> yield body, fun replacement -> Form.Lambda(parameters, replacement)
    | Form.Apply(head, arguments) ->
        yield head, fun replacement -> Form.Apply(replacement, arguments)
        for index in 0 .. arguments.Length - 1 do
            yield arguments[index], fun replacement -> Form.Apply(head, List.updateAt index replacement arguments)
    | Form.Tuple items ->
        for index in 0 .. items.Length - 1 do
            yield items[index], fun replacement -> Form.Tuple(List.updateAt index replacement items)
    | Form.List items ->
        for index in 0 .. items.Length - 1 do
            yield items[index], fun replacement -> Form.List(List.updateAt index replacement items)
    | Form.Record fields ->
        for index in 0 .. fields.Length - 1 do
            yield
                snd fields[index],
                fun replacement -> Form.Record(List.updateAt index (fst fields[index], replacement) fields)
    | Form.Update(target, fields) ->
        for index in 0 .. fields.Length - 1 do
            yield
                snd fields[index],
                fun replacement -> Form.Update(target, List.updateAt index (fst fields[index], replacement) fields)
    | Form.If(condition, whenTrue, whenFalse) ->
        yield condition, fun replacement -> Form.If(replacement, whenTrue, whenFalse)
        yield whenTrue, fun replacement -> Form.If(condition, replacement, whenFalse)
        yield whenFalse, fun replacement -> Form.If(condition, whenTrue, replacement)
    | Form.Match(subject, tree, branches) ->
        yield subject, fun replacement -> Form.Match(replacement, tree, branches)
        for index in 0 .. branches.Length - 1 do
            yield
                branches[index].Body,
                fun replacement ->
                    Form.Match(subject, tree, List.updateAt index { branches[index] with Body = replacement } branches)
    | Form.Part(target, step) -> yield target, fun replacement -> Form.Part(replacement, step)
    | Form.Negate target -> yield target, Form.Negate
    | Form.Let(group, body) ->
        yield body, fun replacement -> Form.Let(group, replacement)
        for index in 0 .. group.Bindings.Length - 1 do
            yield
                group.Bindings[index].Body,
                fun replacement ->
                    Form.Let(
                        {
                            group with
                                Bindings =
                                    List.updateAt index { group.Bindings[index] with Body = replacement } group.Bindings
                        },
                        body
                    )
    | Form.Constant _
    | Form.Local _
    | Form.Global _
    | Form.External _
    | Form.Constructor _ -> ()
}

let rec private mutations definitions owner expression = seq {
    yield! localMutations definitions owner expression
    for child, rebuild in mutationChildren expression do
        for mutation in mutations definitions owner child do
            yield { mutation with Body = { expression with Form = rebuild mutation.Body } }
}

let private mutationCandidates modules definitions (baseline: Checks.Report) rules = seq {
    for KeyValue(_, owner) in modules do
        if owner.Id.Package = "app" then
            for definition in Definitions.ofModule owner do
                let proved =
                    baseline.Answers
                    |> List.exists (fun answer ->
                        answer.Property.Module = owner.Id
                        && answer.Property.Name.StartsWith(definition.Name.Name + "/", StringComparison.Ordinal)
                        && answer.Verdict = Checks.Verdict.Proved)
                if
                    proved
                    && not (
                        rules |> List.exists (fun (rule: ChecksRules.Rule) -> rule.Definition.Name = definition.Name)
                    )
                then
                    for mutation in mutations definitions owner definition.Body do
                        yield { Owner = owner; Definition = definition; Mutation = mutation }
}

let private applyMutation candidate =
    let definitions =
        candidate.Owner.Definitions
        |> List.map (fun (recursive, members) ->
            recursive,
            members
            |> List.map (fun definition ->
                if definition.Name = candidate.Definition.Name then
                    { definition with Body = candidate.Mutation.Body }
                else
                    definition))
    { candidate.Owner with Definitions = definitions }

let background (checker: Checks.Checker) (modules: Map<ModuleId, Module>) budgetMilliseconds maximumMutations =
    let timer = Stopwatch.StartNew()
    let findings = ResizeArray<string>()
    let prepared = ChecksRules.prepare modules
    let mutable attempts = 0
    let baseline = checker.Run modules
    for answer in baseline.Answers do
        if answer.Diagnostic.Found.Contains "contradictory" then findings.Add answer.Diagnostic.Found
    let tautologies = tautologyModules prepared.Rules modules
    if timer.ElapsedMilliseconds < int64 budgetMilliseconds then
        checker.Run(tautologies, quick = true) |> tautologyFindings prepared.Rules |> findings.AddRange
    let definitions = indexDefinitions modules
    let candidates = mutationCandidates modules definitions baseline prepared.Rules
    for candidate in candidates |> Seq.truncate maximumMutations do
        if timer.ElapsedMilliseconds < int64 budgetMilliseconds then
            attempts <- attempts + 1
            let modified = applyMutation candidate
            let report = checker.Run(modules.Add(modified.Id, modified), quick = true)
            if not (report.Answers |> List.exists (fun answer -> answer.Verdict = Checks.Verdict.Refuted)) then
                let mutation = candidate.Mutation
                let range = candidate.Owner.Sites[mutation.Site]
                let location = $"{candidate.Owner.Path}:{range.Start.Line}"
                findings.Add($"no rule notices if `{mutation.Before}` becomes `{mutation.After}` at {location}")
    {
        Findings = findings.ToArray()
        Attempts = attempts
        TimedOut = timer.ElapsedMilliseconds >= int64 budgetMilliseconds
    }
