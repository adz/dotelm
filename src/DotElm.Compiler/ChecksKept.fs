/// Which proofs still hold after a change: those of rules that rest on exactly the same things as before.
module internal DotElm.Compiler.ChecksKept

open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Core.Fingerprints

/// What all rules of one run have in common.
type Surroundings = {
    Rules: Map<Type, Expr list>
    Types: Map<GlobalName, TypeDefinition>
    Opaque: Set<GlobalName>
    Functions: Functions.Graph
}

let private shape (writer: Writer) (plan: ChecksInput.Plan) =
    let kind number = writer.Number number
    let rec write (item: ChecksInput.Shape) =
        writer.Type item.Type
        match item.Form with
        | ChecksInput.Whole slot ->
            kind 0
            writer.Number slot
        | ChecksInput.Text slot ->
            kind 1
            writer.Number slot
        | ChecksInput.Bit slot ->
            kind 2
            writer.Number slot
        | ChecksInput.Unit -> kind 3
        | ChecksInput.Tuple items ->
            kind 4
            writer.Many write items
        | ChecksInput.Record fields ->
            kind 5
            fields
            |> writer.Many(fun (name, item) ->
                writer.Text name
                write item)
        | ChecksInput.Case(constructor, types, items) ->
            kind 6
            writer.Constructor constructor
            writer.Many writer.Type types
            writer.Many write items
        | ChecksInput.Nil -> kind 7
        | ChecksInput.Cons(first, second) ->
            kind 8
            write first
            write second
        | ChecksInput.Select(slot, first, second) ->
            kind 9
            writer.Number slot
            write first
            write second
        | ChecksInput.Pick(slot, items) ->
            kind 10
            writer.Number slot
            writer.Many write items
        | ChecksInput.Call(name, items) ->
            kind 11
            writer.Name name
            writer.Many write items
        | ChecksInput.Function(keys, result, other) ->
            kind 12
            writer.Many write keys
            write result
            write other
    writer.Many write plan.Arguments
    writer.Many writer.Flag (List.ofArray plan.Bits)
    writer.Flag plan.Bounded
    writer.Many writer.Number (List.ofArray plan.Sizes)

let private used = Functions.usedIn >> fst

/// The part that is the same for all rules of a run. Every type counts, whether or not a rule gets to it.
let private common (around: Surroundings) =
    make (fun writer ->
        writer.Many (snd >> writer.TypeDefinition) (Map.toList around.Types)
        writer.Many writer.Name (Set.toList around.Opaque)
        around.Rules
        |> Map.toList
        |> writer.Many(fun (kind, rules) ->
            writer.Fingerprint(make (fun writer -> writer.Type kind))
            for rule in rules do
                writer.Fingerprint(make (fun writer -> writer.Expression rule))
            writer.Number rules.Length)
        let roots = around.Rules |> Map.toSeq |> Seq.collect (snd >> Seq.collect used)
        writer.Fingerprint(around.Functions.Fingerprint roots))

/// Of everything that proofs of one run look at or could look at, but not of where it is written.
type Bases(around: Surroundings) =
    let common = lazy (common around)
    /// `roots` are the rule and whatever its generated inputs call.
    member _.Of (premise: Expr option) (plan: ChecksInput.Plan) (roots: GlobalName seq) : Fingerprint =
        make (fun writer ->
            writer.Fingerprint common.Value
            writer.Many writer.Expression (Option.toList premise)
            shape writer plan
            let roots = Seq.append roots (premise |> Option.toList |> Seq.collect used)
            writer.Fingerprint(around.Functions.Fingerprint roots))
