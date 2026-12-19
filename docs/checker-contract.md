# Checker contracts

Normative for task 04. These are F# signatures, not pseudocode. Put the shared definitions in
`CheckingTypes.fs`, after `Syntax.fs`, under `Termacy.Elm.Compiler.Checking`. The public surface is `Checker`, `Session`,
`Bootstrap.load`/`Catalog`, text/diagnostic renderers and immutable results. Other stage entry points are internal (tests have
friend-assembly access). No stage exposes a solver cell.

## Parser recovery input

Add these immutable types in the existing syntax namespace, not the checking namespace, in 04a. Implement the extra parser
entry in 04h; keep `parseModule`'s existing all-or-error behaviour. Error indexes refer to `ParseReport.Errors`.

```fsharp
namespace Termacy.Elm.Compiler

type ParseDamage =
    { Range: SourceRange; ErrorIndex: int
      Values: Set<string>; Types: Set<string>; Operators: Set<string>
      UnknownBindings: bool; Imports: bool }
type ParseReport = { Tree: Module option; Errors: Error list; Damage: ParseDamage list }
module Parser =
    val parseModule : string -> Result<Module, Error list>
    val parsePartial : string -> ParseReport
```

A partial module contains only fully parsed declarations/imports and the real successfully parsed header. Damage records
account for omitted declarations, with only **proven** binder names recovered from their heads. A missing/damaged header
can leave `Tree = None`. Neither expression holes nor guessed syntax are introduced. A damaged import marks its incomplete
import scope, not every unrelated local declaration. Checkers treat uncertain lookups as blocked, not as new name errors.

## Shared values

```fsharp
[<StructuralEquality; StructuralComparison>]
type ModuleId = { Package: string; Name: string list }
[<StructuralEquality; StructuralComparison>]
type GlobalName = { Module: ModuleId; Name: string }
[<RequireQualifiedAccess>]
type OriginKey = Value of GlobalName | Type of GlobalName | Operator of GlobalName
type DiagnosticId = string
type NodeId = int
type BindingId = int

type SourceFile = { Id: ModuleId; Path: string; Text: string }
type Related =
    { Path: string; Range: SourceRange; Message: string; Origin: OriginKey option }
type Diagnostic =
    { Id: DiagnosticId; Code: string; Path: string; Range: SourceRange
      Expected: string; Found: string; Hint: string; Related: Related list }
type StageResult<'a> = { Value: 'a; Diagnostics: Diagnostic list }

[<RequireQualifiedAccess>]
type Constraint = Any | Number | Comparable | Appendable | CompAppend
type TypeVariable = { Id: int; Constraint: Constraint; RecordOnly: bool }
[<RequireQualifiedAccess>]
type Type =
    | Variable of int
    | Named of GlobalName * Type list
    | Function of Type * Type
    | Unit
    | Tuple of Type list
    | Record of Map<string, Type> * tail: int option
    | Poison of DiagnosticId list

type Scheme = { Variables: TypeVariable list; Body: Type }
type ConstructorInfo =
    { Name: GlobalName; Index: int; Arguments: Type list; Scheme: Scheme }
[<RequireQualifiedAccess>]
type TypeShape =
    | Union of ConstructorInfo list
    | Alias of Type
    | Opaque
    | Intrinsic

type TypeInfo = { Name: GlobalName; Parameters: TypeVariable list; Shape: TypeShape }
[<RequireQualifiedAccess>]
type ValueKind =
    | Definition
    | Constructor of typeName: GlobalName * index: int
    | RecordConstructor of fieldsInSourceOrder: string list
    | External of viewId: string

type ValueInfo = { Name: GlobalName; Scheme: Scheme; Kind: ValueKind }
type OperatorInfo =
    { Name: GlobalName; Function: ValueInfo; Precedence: int; Associativity: Associativity }
type Interface =
    { Module: ModuleId
      Values: Map<string, ValueInfo>; Types: Map<string, TypeInfo>
      Operators: Map<string, OperatorInfo>
      ReferencedTypes: Map<GlobalName, TypeInfo> }
type Surface =
    { Module: ModuleId; Values: Set<string>; Types: Map<string, int>; Operators: Set<string> }
[<RequireQualifiedAccess>]
type Dependency =
    | Ready of Interface
    | Blocked of ModuleId * Surface option * DiagnosticId list

[<RequireQualifiedAccess>]
type Primitive = Int | Float | Bool | Char | String | List

type PortRule = { Shape: Scheme; PayloadVariable: int; MessageVariable: int }
type PayloadPolicy =
    { Atoms: Set<GlobalName>; Containers: Set<GlobalName>
      Unit: bool; Tuples: bool; Records: bool }

type ModuleContext =
    { Source: SourceFile; Problems: Diagnostic list
      Damage: (ParseDamage * DiagnosticId list) list
      // Real module names visible through package dependencies, never aliases.
      VisibleModules: Map<string list, ModuleId>
      Dependencies: Map<ModuleId, Dependency>
      // Where each imported module declares things.
      Origins: Map<ModuleId, Map<OriginKey, Related>>
      Primitives: Map<Primitive, GlobalName>
      PrimitiveScope: Map<string, GlobalName>
      Defaults: Import list
      // Trusted declarations and nominal headers, not unchecked ordinary definitions.
      AddedValues: Map<string, ValueInfo>
      TypeHeaders: Map<GlobalName, TypeInfo>
      // Enclosing top-level declaration -> qualified kernel spelling -> fixed view.
      KernelViews: Map<string, Map<string list, ValueInfo>>
      AllowOperators: bool; AllowKernel: bool; AllowPorts: bool
      PortRules: PortRule list; PortPayload: PayloadPolicy }
```

Types and values have separate tables; constructors share the value namespace, operators have their own table.
`GlobalName` is used in the table appropriate to its namespace. `Package` is `author/name@version`, or the stable
application identity; never a directory, timestamp or process-generated number. `Path` is project-relative with `/` separators.

`Type.Record` is flattened, fields sorted ordinally; its tail is absent or a variable. `RecordOnly` constrains that variable
to a record remainder; a bare occurrence of the same variable denotes that remainder as a record type, not a higher kind.
Instantiation preserves this restriction. Variable IDs are local to a scheme, or to the explicit variable scope in a typed
module; never interpreted without that scope. `Poison` is recovery-only, cannot occur in an interface or a checked result.

## Resolved and typed trees

One shape, with `unit` before inference and `Type` afterwards. This is checked surface syntax, not core: patterns, currying,
record constructors, negation, `if`, `let`, lists and infix applications remain. No flat operator chains remain.

```fsharp
[<RequireQualifiedAccess>]
type Reference = Local of BindingId | Global of ValueInfo | Broken of DiagnosticId list

type ResolvedOperator =
    { Name: GlobalName; Function: Reference; Precedence: int; Associativity: Associativity }
type Binder = { Id: BindingId; Name: string; Range: SourceRange; Global: GlobalName option }
[<RequireQualifiedAccess>]
type Literal = Number of NumericLiteral | String of string | Character of System.Text.Rune

type Pattern<'t> = { Id: NodeId; Range: SourceRange; Type: 't; Form: PatternForm<'t> }
and [<RequireQualifiedAccess>] PatternForm<'t> =
    | Bind of Binder
    | Wildcard
    | Literal of Literal
    | Constructor of ValueInfo * Pattern<'t> list
    | Unit
    | Tuple of Pattern<'t> list
    | Nil
    | Cons of Pattern<'t> * Pattern<'t>
    | Record of (string * Binder) list
    | Alias of Pattern<'t> * Binder
    | Broken of DiagnosticId list

type Expr<'t> = { Id: NodeId; Range: SourceRange; Type: 't; Form: ExprForm<'t> }
and [<RequireQualifiedAccess>] ExprForm<'t> =
    | Value of Reference
    | Literal of Literal
    | Unit
    | Tuple of Expr<'t> list
    | List of Expr<'t> list
    | Record of (Identifier * Expr<'t>) list
    | Update of Reference * (Identifier * Expr<'t>) list
    | Access of Expr<'t> * Identifier
    | Accessor of Identifier
    | Apply of Expr<'t> * Expr<'t> list
    | Infix of ResolvedOperator * Expr<'t> * Expr<'t>
    | Negate of Expr<'t>
    | If of Expr<'t> * Expr<'t> * Expr<'t>
    | Lambda of Pattern<'t> list * Expr<'t>
    | Let of BindingGroup<'t> list * Expr<'t>
    | Case of Expr<'t> * (Pattern<'t> * Expr<'t>) list
and [<RequireQualifiedAccess>] BindingHead<'t> =
    | Function of Binder * Pattern<'t> list
    | Destructure of Pattern<'t>
and Binding<'t> =
    { Id: BindingId; Range: SourceRange; Head: BindingHead<'t>; Body: Expr<'t>
      Annotation: Scheme option; AnnotationProblems: DiagnosticId list }
and BindingGroup<'t> = { Recursive: bool; Bindings: Binding<'t> list }

type ExportSelection =
    { Values: Set<string>; Types: Map<string, bool>; Operators: Set<string> }
type ResolvedModule =
    { Context: ModuleContext; Surface: Surface; Exports: ExportSelection
      Types: Map<GlobalName, TypeInfo>; Operators: Map<string, ResolvedOperator>
      // Local union/record constructors, authorised additions and ports; functions are in Groups.
      StaticValues: Map<string, ValueInfo>; Origins: Map<OriginKey, Related>
      Groups: BindingGroup<unit> list }
type Candidate =
    { Resolved: ResolvedModule; Groups: BindingGroup<Type> list
      Variables: IReadOnlyDictionary<int, TypeVariable>; Schemes: IReadOnlyDictionary<BindingId, Scheme>
      Quantifiers: IReadOnlyDictionary<BindingId, int list>
      // Instantiated arguments, in the referenced scheme's variable order.
      Instantiations: IReadOnlyDictionary<NodeId, Type list>
      // Every error that leaves something here without a type, including errors in other modules.
      Unknowns: Set<DiagnosticId> }
type CheckedModule =
    internal { Source: SourceFile; Primitives: Map<Primitive, GlobalName>; Groups: BindingGroup<Type> list
               Variables: IReadOnlyDictionary<int, TypeVariable>; Schemes: IReadOnlyDictionary<BindingId, Scheme>
               Quantifiers: IReadOnlyDictionary<BindingId, int list>; Instantiations: IReadOnlyDictionary<NodeId, Type list>; Interface: Interface
               Types: Map<GlobalName, TypeInfo> }
type CheckResult =
    { Checked: CheckedModule option; Dependency: Dependency; Diagnostics: Diagnostic list
      Origins: Map<OriginKey, Related> }
```

`Resolve` assigns IDs: preorder of the resolved tree, source order, zero-based; synthetic infix roots precede their left
and right children, and list patterns become right-nested cons/nil. Bindings, including pattern binders, have a separate
counter in source order, except that a group's own binders are numbered before anything inside its bodies. Inference and coverage preserve these IDs, never renumber them. Their isolated
tests construct resolved records with explicit IDs. Repeated ranges are legal; ranges are **not** node keys. Constructor
instantiations use the pattern node's ID. All table types describe post-alias-expansion semantics; alias spelling is optional
presentation, not a second source of type equality. `ConstructorInfo.Arguments` uses its enclosing `TypeInfo.Parameters` scope;
`ConstructorInfo.Scheme` has its own scope and relates those arguments to the nominal result in declared parameter order.
`StaticValues` preserves a closed record alias constructor's original argument order even if no body references it.

`Candidate.Variables` also binds residual, non-exported type variables in node types. These are explicit abstract parameters
with constraints, not outstanding unification work. Generalized schemes quantify only variables reachable from their body.
`Quantifiers` links a binding scheme's variable order to its module-scoped IDs, including destructured bindings. That order is
where each first appears in the type, a record's remainder before its fields, here and in interfaces alike.
Core retains these scopes and constraints; choosing concrete representations, including defaulting a residual numeric operation
that has no generalised numeric parameter to `Int`, is lowering, not a change to a public scheme.

## Entry points (exact)

Signatures below omit only `namespace` / `open` lines. `Catalog` and `Snapshot` have private, immutable implementations;
consumers obtain them from their constructors, never construct records matching an imagined representation.

```fsharp
module TypeText =
    val scheme : Scheme -> string
    val mono : Map<int, TypeVariable> -> Type -> string
    // One set of names for all of them. The two sides of an error use this, or `a` could mean two variables.
    val monoAll : Map<int, TypeVariable> -> Type list -> string list
module Diagnostics =
    // `index` counts earlier diagnostics with this code at this start. The code decides the hint.
    val internal create : code: string -> path: string -> SourceRange -> index: int -> expected: string -> found: string -> Related list -> Diagnostic
    val text : Diagnostic list -> string
    val json : Diagnostic list -> string
module internal Resolve =
    val surface : ModuleId -> Module -> Surface
    val run : ModuleContext -> Module -> StageResult<ResolvedModule>
module internal Solve =
    // Implementation component of inference, NOT a separately cached stage.
    type Arena
    type Mark
    [<RequireQualifiedAccess>]
    type Rigidity = Flexible | Rigid
    [<RequireQualifiedAccess>]
    type FailureKind = Mismatch of Type * Type | Infinite of int * Type
    type Failure = { Kind: FailureKind; Variables: Map<int, TypeVariable> }
    type Generalisation = { Scheme: Scheme; Parameters: Type list }
    val create : unit -> Arena
    val fresh : level: int -> Constraint -> recordOnly: bool -> Rigidity -> Arena -> Type
    val checkpoint : Arena -> Mark
    val rollback : Mark -> Arena -> unit
    val unify : expected: Type -> actual: Type -> Arena -> Result<unit, Failure>
    val instantiate : level: int -> Scheme -> Arena -> Type * Type list
    val skolemise : level: int -> Scheme -> Arena -> Type * Type list
    val generalise : outerLevel: int -> Type -> Arena -> Generalisation
    val freeze : Type -> Arena -> Type
    val variables : Arena -> Map<int, TypeVariable>
module internal Infer =
    val run : ResolvedModule -> StageResult<Candidate>
module internal Coverage =
    val check : Candidate -> Diagnostic list
module internal Interfaces =
    val create : Candidate -> Interface
    val canonical : Interface -> byte array
module Checker =
    val checkModule : ModuleContext -> Module -> CheckResult
module Bootstrap =
    type Catalog
    val load : projectRoot: string -> Result<Catalog, Diagnostic list>
    // A pure loader over file contents by path; `load` reads the files and calls it.
    val internal create : Map<string, string> -> Result<Catalog, Diagnostic list>
    val internal trees : Catalog -> (SourceFile * Module) list
    val internal sources : Catalog -> SourceFile list
    val internal dependencies : Catalog -> Set<ModuleId> -> SourceFile -> Module -> StageResult<ModuleId list>
    val internal context : Catalog -> Set<ModuleId> -> SourceFile -> Module -> Map<ModuleId, Dependency> -> Map<ModuleId, Map<OriginKey, Related>> -> StageResult<ModuleContext>
    val internal policyKey : Catalog -> ModuleId -> byte array
module Session =
    type Snapshot
    type Edit = Replace of SourceFile | Remove of ModuleId | Reconfigure of Bootstrap.Catalog
    type Statistics =
        { Parsed: ModuleId list; Resolved: ModuleId list; Inferred: ModuleId list; Coverage: ModuleId list }
    type Reply =
        { Version: int64; Diagnostics: Diagnostic list
          Interfaces: Map<ModuleId, Interface>; Statistics: Statistics }
    val empty : Bootstrap.Catalog -> Snapshot
    val update : version: int64 -> Edit list -> Snapshot -> Snapshot * Reply
    val check : SourceFile list -> Bootstrap.Catalog -> Reply
```

`dependencies` returns known source edges even beside a bad import. `context` includes its diagnostics in `Value.Problems`;
`Resolve.run` starts with those, deduplicating by ID. Missing or failed imports get blocked inputs; a context error must not
prevent checking unrelated declarations. The context builder receives the current origin index explicitly and uses parsed
syntax, never reparses `SourceFile.Text`. `policyKey` canonically describes a module's configuration/trust inputs, so a
`Reconfigure` can compare old/new catalogs without hidden reads or mutable identity tests; it returns a fresh buffer.

`Bootstrap.sources` returns the catalog's immutable pinned package source inputs, not inferred interfaces. Session operations
combine these with the supplied application files; clients need not rediscover package files. `empty` has no checked-result
cache: its pending pinned inputs are checked on the first update. Production edits cannot remove/replace a pinned source;
`Reconfigure` explicitly replaces that source set and its typing policy. Catalog mutation fixtures use a separate test catalog.

`Session.check` is the cold reference (`Version = 0L`), with no disk cache or process-global registry. `update` returns a new
snapshot and an immutable reply; it never mutates the argument. Statistics describe work actually performed, ordered by module
identity. The service owns one current snapshot and publishes it atomically. Module contexts contain only inputs, not handles
to the service. Solver mutation inside `Infer.run` is allowed, never shared or retained. `Interfaces.create` has the precondition
that all diagnostics, coverage included, are empty; `Checker` is its production caller. `canonical` returns a fresh buffer.
A `Solve.Failure` freezes its types/equation **and their variable metadata before returning**; reporting it after rollback
cannot dereference discarded fresh cells. Successful solver types remain arena-scoped until `freeze`. Generalisation's
precondition is a healthy type, never poison; inference marks failed bindings instead of attempting to generalise them.

`Related.Origin` is an internal relocation key, omitted by both renderers: before replying, the session refreshes that related
range from the current origin index without rerunning inference. `CheckResult.Origins` contains only this module's origins.
