/// The pinned package boundary lives here, never in parsing, inference, lowering or emission.
module DotElm.Cli.TestAdapter

open System
open System.Collections.Concurrent
open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate

[<Literal>]
let Package = "elm-explorations/test@1.2.1"

type Root = { Name: GlobalName; Id: string; Path: string; Range: SourceRange }
/// What is known of a root whose tests all passed.
type Passed = { Results: Verification.Finding list; Slowest: int64 }
type Prepared = {
    Modules: Map<ModuleId, Core.Module>
    Roots: Root list
    /// Tests that are written but that no root runs.
    Unused: Root list
    Entry: GlobalName
    Placeholder: GlobalName
    Library: Library.Library
    Catalog: Bootstrap.Catalog
    References: string list
    /// Of everything that a root's tests can get to, so that they say the same as long as it stays the same.
    Basis: Root -> Fingerprints.Fingerprint
    /// The roots that passed, by their basis.
    Passed: ConcurrentDictionary<Fingerprints.Fingerprint, Passed>
}

let private named parts name = { Module = { Package = Package; Name = parts }; Name = name }
let private testType = Type.Named(named [ "Test"; "Internal" ] "Test", [])
let private bridge = { Package = Package; Name = [ "DotElmRunnerBridge" ] }
let private qualified (name: GlobalName) = String.concat "." (name.Module.Name @ [ name.Name ])

let private bridgeSource () =
    use stream = typeof<Verification.Options>.Assembly.GetManifestResourceStream("DotElm.TestBridge.elm")
    use reader = new StreamReader(stream)
    { Id = bridge; Path = "verification/DotElmRunnerBridge.elm"; Text = reader.ReadToEnd() }

let private written (modules: Map<ModuleId, Core.Module>) = [
    for owner in modules.Values do
        if
            owner.Id.Package = Project.package
            && owner.Path.Replace('\\', '/').StartsWith("tests/", StringComparison.Ordinal)
        then
            for definition in Definitions.ofModule owner do
                yield owner, definition
]

let private rootOf ((owner: Core.Module), (definition: Definition)) = {
    Name = definition.Name
    Id = qualified definition.Name
    Path = owner.Path
    Range = owner.Sites[definition.Body.Site]
}

let private roots modules =
    written modules
    |> List.filter (fun (owner, definition) ->
        owner.Exports.Contains definition.Name.Name && definition.Body.Type = testType)
    |> List.map rootOf

/// Whether a value of this type holds tests. A function only makes them, so it may stay unused.
let rec private holdsTests kind =
    match kind with
    | Type.Named(_, arguments) -> kind = testType || List.exists holdsTests arguments
    | Type.Tuple items -> List.exists holdsTests items
    | Type.Record(fields, _) -> fields.Values |> Seq.exists holdsTests
    | Type.Function _
    | Type.Variable _
    | Type.Unit
    | Type.Poison _ -> false

let private unused modules (roots: Root list) =
    let written = written modules
    let bodies = written |> List.map (fun (_, definition) -> definition.Name, definition.Body) |> Map.ofList
    let reached = System.Collections.Generic.HashSet<GlobalName>()
    let rec visit (item: Expr) =
        match item.Form with
        | Form.Global(name, _) -> reach name
        | _ -> ()
        Exprs.children item.Form |> List.iter visit
    and reach name = if reached.Add name then bodies |> Map.tryFind name |> Option.iter visit
    roots |> List.iter (fun root -> reach root.Name)
    written
    |> List.filter (fun (_, definition) -> not (reached.Contains definition.Name) && holdsTests definition.Body.Type)
    |> List.map rootOf

let private validate (modules: Map<ModuleId, Core.Module>) =
    let owner = modules[{ Package = Package; Name = [ "Test"; "Internal" ] }]
    let definition = owner.Types |> List.find (fun item -> item.Name.Name = "Test")
    let cases = definition.Cases |> List.map (fun (constructor, fields) -> constructor.Name, fields.Length)
    let expected = [ "UnitTest", 1; "FuzzTest", 1; "Labeled", 2; "Skipped", 1; "Only", 1; "Batch", 1 ]
    if cases <> expected || not definition.Parameters.IsEmpty then
        invalidOp "The pinned Test.Internal.Test representation does not match bridge version 1."

let private externals stringType maybeName =
    let variable = { Id = 0; Constraint = Constraint.Any; RecordOnly = false }
    let maybe = Type.Named(maybeName, [ Type.Variable 0 ])
    [
        "Elm.Kernel.Test.phase", { Variables = []; Body = Type.Function(stringType, Type.Unit) }
        "Elm.Kernel.Test.sample", { Variables = [ variable ]; Body = Type.Function(Type.Variable 0, Type.Unit) }
        "Elm.Kernel.Test.shrinkStep", { Variables = [ variable ]; Body = Type.Function(maybe, maybe) }
    ]
    |> Map.ofList

let private freshLocals definitions =
    let mutable identifier = 0
    let rec reserve (item: Expr) =
        let reserveLocal local = identifier <- max identifier (local + 1)
        match item.Form with
        | Form.Local(local, _) -> reserveLocal local
        | Form.Lambda(parameters, _) -> parameters |> List.iter (fun parameter -> reserveLocal parameter.Local)
        | Form.Let(group, _) -> group.Bindings |> List.iter (fun binding -> reserveLocal binding.Local)
        | Form.Match(_, _, branches) ->
            branches |> List.collect _.Parameters |> List.iter (fun parameter -> reserveLocal parameter.Local)
        | _ -> ()
        Exprs.children item.Form |> List.iter reserve
    definitions |> List.iter (fun (definition: Definition) -> reserve definition.Body)
    fun () ->
        let current = identifier in
        identifier <- identifier + 1
        current

/// Ends shrinking by hiding the next value to try, where the loop asks for it.
let rec private bounded (inner: Expr) =
    match inner.Form with
    | Form.Match({ Type = Type.Named({ Name = "Maybe" }, arguments) } as subject, tree, branches) ->
        let call = {
            subject with
                Type = Type.Function(subject.Type, subject.Type)
                Form = Form.External("Elm.Kernel.Test.shrinkStep", arguments)
        }
        let subject = { subject with Form = Form.Apply(call, [ subject ]) }
        { inner with Form = Form.Match(subject, tree, branches) }
    | Form.Let(group, body) -> { inner with Form = Form.Let(group, bounded body) }
    | Form.Match(subject, tree, [ branch ]) -> {
        inner with
            Form = Form.Match(subject, tree, [ { branch with Body = bounded branch.Body } ])
      }
    | _ -> invalidOp "The pinned shrinking loop does not match bridge version 1."

let private instrument allocate stringType (definition: Definition) =
    let effect view arguments (argument: Expr) (body: Expr) =
        let call = {
            argument with
                Type = Type.Function(argument.Type, Type.Unit)
                Form = Form.External(view, arguments)
        }
        let binding = {
            Local = allocate ()
            Name = "verificationCheckpoint"
            Quantified = []
            Body = { argument with Type = Type.Unit; Form = Form.Apply(call, [ argument ]) }
        }
        { body with Form = Form.Let({ Recursive = false; Bindings = [ binding ] }, body) }
    let phase name body =
        effect
            "Elm.Kernel.Test.phase"
            []
            { body with Type = stringType; Form = Form.Constant(Constant.String name) }
            body
    let rec rewrite (item: Expr) =
        let item = { item with Form = Exprs.withChildren item.Form (Exprs.children item.Form |> List.map rewrite) }
        match item.Form with
        | Form.Let(group, body) when definition.Name.Name = "shrinkAndAdd" ->
            let bindings =
                group.Bindings
                |> List.map (fun binding ->
                    match binding.Name, binding.Body.Form with
                    | "shrink", Form.Lambda(parameters, inner) -> {
                        binding with
                            Body = { binding.Body with Form = Form.Lambda(parameters, bounded inner) }
                      }
                    | _ -> binding)
            { item with Form = Form.Let({ group with Bindings = bindings }, body) }
        | _ -> item
    match (rewrite definition.Body).Form with
    | Form.Lambda(parameters, body) when definition.Name.Name = "findNewFailure" && parameters.Length = 5 ->
        let parameter = List.last parameters
        let value = { body with Type = parameter.Type; Form = Form.Local(parameter.Local, []) }
        let guarded = effect "Elm.Kernel.Test.sample" [ parameter.Type ] value body
        { definition with Body = { definition.Body with Form = Form.Lambda(parameters, guarded) } }
    | Form.Lambda(parameters, body) when definition.Name.Name = "shrinkAndAdd" && parameters.Length = 4 ->
        let saved = { Local = allocate (); Name = "verificationResult"; Quantified = []; Body = body }
        let result = { body with Form = Form.Local(saved.Local, []) } |> phase "generation"
        let body =
            { body with Form = Form.Let({ Recursive = false; Bindings = [ saved ] }, result) } |> phase "shrinking"
        { definition with Body = { definition.Body with Form = Form.Lambda(parameters, body) } }
    | _ -> invalidOp $"The pinned signature of {qualified definition.Name} does not match bridge version 1."

let private instrumentation (modules: Map<ModuleId, Core.Module>) =
    let stringModule = modules |> Map.toSeq |> Seq.find (fun (identifier, _) -> identifier.Name = [ "String" ]) |> snd
    let stringType =
        (Definitions.tryFind stringModule { Module = stringModule.Id; Name = "fromInt" }).Value.Body.Type
        |> Arrows.split
        |> snd
    let maybeName =
        modules.Keys
        |> Seq.find (fun identifier -> identifier.Name = [ "Maybe" ])
        |> fun identifier -> { Module = identifier; Name = "Maybe" }
    let identifier = { Package = Package; Name = [ "Test"; "Fuzz" ] }
    let owner = modules[identifier]
    let allocate = freshLocals (Definitions.ofModule owner)
    let definitions =
        owner.Definitions
        |> List.map (fun (recursive, definitions) ->
            recursive,
            definitions
            |> List.map (fun definition ->
                if List.contains definition.Name.Name [ "findNewFailure"; "shrinkAndAdd" ] then
                    instrument allocate stringType definition
                else
                    definition))
    let views =
        (owner.Externals, externals stringType maybeName)
        ||> Map.fold (fun found view signature -> found.Add(view, signature))
    modules.Add(identifier, { owner with Definitions = definitions; Externals = views })

let private basis (modules: Map<ModuleId, Core.Module>) =
    let definitions =
        modules.Values
        |> Seq.collect Definitions.ofModule
        |> Seq.map (fun definition -> definition.Name, definition)
        |> Map.ofSeq
    let functions = Functions.Graph definitions
    // A value shows its type's names, and a match counts its cases. Few changes are to a type, so all count for all.
    let types =
        lazy
            (Fingerprints.make (fun writer ->
                modules.Values |> Seq.collect _.Types |> List.ofSeq |> writer.Many writer.TypeDefinition))
    fun (root: Root) ->
        Fingerprints.make (fun writer ->
            writer.Text root.Id
            writer.Text root.Path
            // Its findings say where it is.
            [ root.Range.Start; root.Range.End ]
            |> writer.Many(fun place -> writer.Many writer.Number [ place.Offset; place.Line; place.Column ])
            writer.Fingerprint types.Value
            writer.Fingerprint(functions.Fingerprint [ root.Name; { Module = bridge; Name = "entry" } ]))

/// A file that uses the test package, by its imports.
let isSuite (source: SourceFile) =
    source.Path.Replace('\\', '/').StartsWith("tests/", StringComparison.Ordinal)
    && (match Parser.parseModule source.Text with
        | Ok tree ->
            tree.Imports
            |> List.exists (fun item -> List.contains item.Value.Name.Value [ [ "Test" ]; [ "Expect" ]; [ "Fuzz" ] ])
        | Error _ -> false)

/// Makes programs that run a project's tests. It keeps what it knows of the last sources, so that the next ones only
/// cost what is different in them. `start` gives a program that is checked already, to begin with.
type Adapter(catalog: Bootstrap.Catalog, assemblies: Reflection.Assembly list, ?start: unit -> Held.Held) =
    let wider =
        lazy (Bootstrap.generated [ bridgeSource () ] catalog |> Result.defaultWith (Diagnostics.text >> invalidOp))
    let library = lazy (Library.load assemblies)
    let mutable known: (Held.Held * Build.Cache) option = None
    let passed = ConcurrentDictionary<Fingerprints.Fingerprint, Passed>()
    /// The bases of the roots as they were prepared last.
    let mutable current: Fingerprints.Fingerprint list = []
    let begun = defaultArg start (fun () -> Held.empty wider.Value)
    let make sources =
        let held, cache = known |> Option.defaultWith (fun () -> begun (), Build.empty)
        let held, reply = Held.follow wider.Value sources held
        if not reply.Diagnostics.IsEmpty then
            (held, cache), Error reply.Diagnostics
        else
            let cache, modules, _ = Build.prepare wider.Value held.Snapshot reply.Interfaces cache
            validate modules
            let found = roots modules
            let ready = instrumentation modules
            (held, cache),
            Ok {
                Modules = ready
                Basis = basis ready
                Passed = passed
                Roots = found
                Unused = unused modules found
                Entry = { Module = bridge; Name = "entry" }
                Placeholder = { Module = bridge; Name = "root" }
                Library = library.Value
                Catalog = wider.Value
                References =
                    assemblies
                    |> List.filter (fun assembly -> assembly <> typeof<DotElm.Core.Order>.Assembly)
                    |> List.map _.Location
            }
    member _.Prepare(sources: SourceFile list) : Result<Prepared, Diagnostic list> =
        let next, answer = make sources
        known <- Some next
        current <- answer |> Result.map (fun it -> List.map it.Basis it.Roots) |> Result.defaultValue current
        answer
    /// The roots of the prepared project that passed. What was only tried is not among them.
    member _.Passed: (Fingerprints.Fingerprint * Passed) list =
        current
        |> List.choose (fun basis ->
            match passed.TryGetValue basis with
            | true, found -> Some(basis, found)
            | _ -> None)
    /// What passed in an earlier run of the tool.
    member _.Remember(before: (Fingerprints.Fingerprint * Passed) list) =
        for basis, found in before do
            passed[basis] <- found
    /// For sources that are only tried. Several can be tried at once, as long as nothing is prepared meanwhile.
    member _.Try(sources: SourceFile list) : Result<Prepared, Diagnostic list> = snd (make sources)

let prepare catalog assemblies sources = Adapter(catalog, assemblies).Prepare sources

let image prepared (root: Root) =
    let owner = prepared.Modules[bridge]
    let definitions =
        owner.Definitions
        |> List.map (fun (recursive, definitions) ->
            recursive,
            definitions
            |> List.map (fun definition ->
                if definition.Name = prepared.Placeholder then
                    { definition with Body = { definition.Body with Form = Form.Global(root.Name, []) } }
                else
                    definition))
    let modules = prepared.Modules.Add(bridge, { owner with Definitions = definitions })
    Build.value "VerificationAdapter" prepared.Library prepared.Catalog modules prepared.Entry
