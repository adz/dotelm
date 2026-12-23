/// The one version of a program that a running compiler has, and how it is brought in line with the project's files.
/// The checker, the editor, the AI tools and `serve` all follow a project through this.
module DotElm.Cli.Held

open DotElm.Compiler
open DotElm.Compiler.Checking

type Held = {
    Catalog: Bootstrap.Catalog
    Snapshot: Session.Snapshot
    Version: int64
    Sources: Map<ModuleId, SourceFile>
}

let empty catalog = { Catalog = catalog; Snapshot = Session.empty catalog; Version = 0L; Sources = Map.empty }

/// With the libraries already checked, for a compiler that waits to be asked.
let withLibraries catalog : Result<Held * Session.Reply, Diagnostic list> =
    let held = empty catalog
    let snapshot, reply = Session.update held.Version [] held.Snapshot
    if reply.Diagnostics.IsEmpty then Ok({ held with Snapshot = snapshot }, reply) else Error reply.Diagnostics

/// What has to change for the compiler to have exactly these sources.
let edits (sources: SourceFile list) (held: Held) : Session.Edit list =
    let wanted = sources |> List.map _.Id |> Set.ofList
    [
        for id in held.Sources.Keys do
            if not (wanted.Contains id) then Session.Remove id
        for source in sources do
            if Map.tryFind source.Id held.Sources <> Some source then Session.Replace source
    ]

/// One version further.
let step (edits: Session.Edit list) (held: Held) : Held * Session.Reply =
    let version = held.Version + 1L
    let snapshot, reply = Session.update version edits held.Snapshot
    let next = { held with Snapshot = snapshot; Version = version }
    let apply (held: Held) edit =
        match edit with
        | Session.Replace source -> { held with Sources = held.Sources.Add(source.Id, source) }
        | Session.Remove id -> { held with Sources = held.Sources.Remove id }
        | Session.Reconfigure catalog -> { held with Catalog = catalog }
    List.fold apply next edits, reply

/// Exactly these sources with exactly these libraries. What was checked before counts, also with fewer libraries.
let follow (catalog: Bootstrap.Catalog) (sources: SourceFile list) (held: Held) : Held * Session.Reply =
    let edits = edits sources held
    if obj.ReferenceEquals(catalog, held.Catalog) then
        step edits held
    else
        step (Session.Reconfigure catalog :: edits) held
