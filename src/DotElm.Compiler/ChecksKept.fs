/// Which proofs still hold after a change: those of rules that rest on exactly the same things as before.
module internal DotElm.Compiler.ChecksKept

open System.Collections.Generic
open System.Runtime.CompilerServices
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// What all rules of one run have in common.
type Surroundings = { Rules: Map<Type, Expr list>; Types: Map<GlobalName, TypeDefinition>; Opaque: Set<GlobalName> }

/// Everything that a proof looked at or could have looked at, but not where it is written.
type Basis = {
    Around: Surroundings
    Premise: Expr option
    Plan: ChecksInput.Plan
    /// The rule and every function that it can reach.
    Definitions: Map<GlobalName, Definition>
}

/// The same expression wherever it stands: places are left out, and variables are numbered from the start of it.
let private bare (root: Expr) : Expr =
    let numbers = Dictionary<Local, Local>()
    let number local =
        match numbers.TryGetValue local with
        | true, known -> known
        | _ ->
            numbers[local] <- numbers.Count
            numbers[local]
    let rec go (item: Expr) =
        let form =
            match item.Form with
            | Form.Local(local, types) -> Form.Local(number local, types)
            | Form.Lambda(parameters, body) -> Form.Lambda(List.map parameter parameters, body)
            | Form.Let(group, body) ->
                let bindings = group.Bindings |> List.map (fun it -> { it with Binding.Local = number it.Local })
                Form.Let({ group with Bindings = bindings }, body)
            | Form.Match(subject, tree, branches) ->
                let branches =
                    branches |> List.map (fun it -> { it with Branch.Parameters = List.map parameter it.Parameters })
                Form.Match(subject, tree, branches)
            | form -> form
        { item with Site = 0; Form = Exprs.withChildren form (Exprs.children form |> List.map go) }
    and parameter (it: Parameter) = { it with Local = number it.Local }
    go root

let private known = ConditionalWeakTable<Definition, Definition>()
let private bareDefinition (definition: Definition) =
    known.GetValue(definition, fun definition -> { definition with Body = bare definition.Body })

/// `roots` are the rule and whatever its generated inputs call.
let basis
    (around: Surroundings)
    (definitions: Map<GlobalName, Definition>)
    premise
    plan
    (roots: GlobalName seq)
    : Basis =
    let found = Dictionary<GlobalName, Definition>()
    let rec reach name =
        if not (found.ContainsKey name) then
            match Map.tryFind name definitions with
            | Some definition ->
                found[name] <- bareDefinition definition
                within definition.Body
            | None -> ()
    and within (item: Expr) =
        match item.Form with
        | Form.Global(name, _) -> reach name
        | form -> Exprs.children form |> List.iter within
    Seq.iter reach roots
    Option.iter within premise
    for KeyValue(_, rules) in around.Rules do
        List.iter within rules
    {
        Around = around
        Premise = Option.map bare premise
        Plan = plan
        Definitions = found |> Seq.map (|KeyValue|) |> Map.ofSeq
    }

let private sameAround (a: Surroundings) (b: Surroundings) =
    let rules (it: Surroundings) = it.Rules |> Map.map (fun _ rules -> List.map bare rules)
    obj.ReferenceEquals(a, b) || (a.Types = b.Types && a.Opaque = b.Opaque && rules a = rules b)

/// Says whether things that one run has in common are what they were, and remembers it.
type Comparison(now: Surroundings) =
    let answers = Dictionary<Surroundings, bool>(HashIdentity.Reference)
    member _.Same(before: Basis, after: Basis) =
        let around =
            match answers.TryGetValue before.Around with
            | true, answer -> answer
            | _ ->
                let answer = sameAround before.Around now
                answers[before.Around] <- answer
                answer
        around
        && before.Premise = after.Premise
        && before.Plan = after.Plan
        && before.Definitions.Count = after.Definitions.Count
        && before.Definitions
           |> Map.forall (fun name definition ->
               match Map.tryFind name after.Definitions with
               | Some other -> obj.ReferenceEquals(definition, other) || definition = other
               | None -> false)
