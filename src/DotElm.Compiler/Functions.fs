/// Which function uses which. This is worked out from the code each time and never read from a file, so it cannot be
/// out of date. Only functions that changed are looked at again.
module DotElm.Compiler.Core.Functions

open System.Collections.Generic
open System.Runtime.CompilerServices
open DotElm.Compiler.Checking
open DotElm.Compiler.Core.Fingerprints

/// What a function says by itself, whatever the functions it uses do.
type Facts = {
    /// The functions and values it names, called or not, each once and in the order they are met.
    Uses: GlobalName list
    /// What it needs from outside Elm.
    Externals: string list
    /// Of its own code and type.
    Own: Fingerprint
}

/// Every function that an expression names, called or not.
let usedIn (item: Expr) : GlobalName list * string list =
    let names, views = List<GlobalName>(), List<string>()
    let seen, seenViews = HashSet<GlobalName>(), HashSet<string>()
    let rec walk (item: Expr) =
        match item.Form with
        | Form.Global(name, _) -> if seen.Add name then names.Add name
        | Form.External(view, _) -> if seenViews.Add view then views.Add view
        | form -> Exprs.children form |> List.iter walk
    walk item
    List.ofSeq names, List.ofSeq views

let private known = ConditionalWeakTable<Definition, Facts>()

let facts (definition: Definition) : Facts =
    known.GetValue(
        definition,
        fun definition ->
            let uses, views = usedIn definition.Body
            { Uses = uses; Externals = views; Own = ofDefinition definition }
    )

/// The functions of one version of a program.
type Graph(definitions: Map<GlobalName, Definition>) =
    let callers =
        lazy
            (let found = Dictionary<GlobalName, List<GlobalName>>()
             for KeyValue(name, definition) in definitions do
                 for used in (facts definition).Uses do
                     match found.TryGetValue used with
                     | true, others -> others.Add name
                     | _ -> found[used] <- List [ name ]
             found)
    let closure (next: GlobalName -> GlobalName seq) (roots: GlobalName seq) =
        let seen = HashSet<GlobalName>()
        let waiting = Stack<GlobalName>(Seq.filter definitions.ContainsKey roots)
        while waiting.Count > 0 do
            let name = waiting.Pop()
            if seen.Add name then
                for other in next name do
                    if definitions.ContainsKey other then waiting.Push other
        seen |> Seq.sort |> List.ofSeq
    let uses name =
        match Map.tryFind name definitions with
        | Some definition -> (facts definition).Uses
        | None -> []
    let usedBy name : GlobalName list =
        match callers.Value.TryGetValue name with
        | true, others -> List.ofSeq others
        | _ -> []
    member _.Definitions = definitions
    member _.Uses name : GlobalName list = uses name
    /// The functions that name this one themselves.
    member _.UsedBy name : GlobalName list = usedBy name
    /// The roots, and all that they can get to, in order of name.
    member _.Reached(roots: GlobalName seq) : GlobalName list = closure (uses >> Seq.ofList) roots
    /// The roots, and all that can get to them: what a change of the roots can change.
    member _.Reaching(roots: GlobalName seq) : GlobalName list = closure (usedBy >> Seq.ofList) roots
    /// Of the code of the roots and of everything they can get to.
    member this.Fingerprint(roots: GlobalName seq) : Fingerprint =
        let reached = this.Reached roots
        make (fun writer -> reached |> writer.Many(fun name -> writer.Fingerprint (facts definitions[name]).Own))
