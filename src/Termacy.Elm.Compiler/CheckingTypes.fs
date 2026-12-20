namespace Termacy.Elm.Compiler.Checking

open System.Collections.Generic
open Termacy.Elm.Compiler

/// The values one Int literal may have: what the target's signed 64-bit Int holds.
module IntRange =
    let min: bigint = bigint System.Int64.MinValue
    let max: bigint = bigint System.Int64.MaxValue

[<StructuralEquality; StructuralComparison>]
type ModuleId = { Package: string; Name: string list }

[<StructuralEquality; StructuralComparison>]
type GlobalName = { Module: ModuleId; Name: string }

[<RequireQualifiedAccess>]
type OriginKey =
    | Value of GlobalName
    | Type of GlobalName
    | Operator of GlobalName

type DiagnosticId = string
type NodeId = int
type BindingId = int

/// What a name in the source stands for.
[<RequireQualifiedAccess>]
type Meaning =
    | Local of BindingId
    | Global of OriginKey
    | Home of ModuleId

/// A place in the source with a name whose meaning is known. `Range` is the name alone, without the module before it.
/// `IsField` is a pattern like `{ name }`, where one word is both a field and a new name.
[<Struct>]
type Mention =
    { Range: SourceRange
      Meaning: Meaning
      Declares: bool
      IsField: bool }

type SourceFile =
    { Id: ModuleId
      Path: string
      Text: string }

type Related =
    { Path: string
      Range: SourceRange
      Message: string
      Origin: OriginKey option }

type Diagnostic =
    { Id: DiagnosticId
      Code: string
      Path: string
      Range: SourceRange
      Expected: string
      Found: string
      Hint: string
      Related: Related list }

type StageResult<'a> =
    { Value: 'a
      Diagnostics: Diagnostic list }

[<RequireQualifiedAccess>]
type Constraint =
    | Any
    | Number
    | Comparable
    | Appendable
    | CompAppend

type TypeVariable =
    { Id: int
      Constraint: Constraint
      RecordOnly: bool }

[<RequireQualifiedAccess>]
type Type =
    | Variable of int
    | Named of GlobalName * Type list
    | Function of Type * Type
    | Unit
    | Tuple of Type list
    | Record of Map<string, Type> * tail: int option
    | Poison of DiagnosticId list

/// How a function type relates to a list of arguments and a result. These two are the only places that split or join one.
module Arrows =
    /// Splits a function type into its arguments and what it returns. A non-function has no arguments.
    let rec split (kind: Type) : Type list * Type =
        match kind with
        | Type.Function(argument, rest) ->
            let arguments, result = split rest
            argument :: arguments, result
        | _ -> [], kind

    /// Joins arguments and a result into a function type, right-associated as Elm writes it.
    let make (arguments: Type list) (result: Type) : Type =
        List.foldBack (fun argument rest -> Type.Function(argument, rest)) arguments result

type Scheme =
    { Variables: TypeVariable list
      Body: Type }

type ConstructorInfo =
    { Name: GlobalName
      Index: int
      Arguments: Type list
      Scheme: Scheme }

[<RequireQualifiedAccess>]
type TypeShape =
    | Union of ConstructorInfo list
    | Alias of Type
    | Opaque
    | Intrinsic

type TypeInfo =
    { Name: GlobalName
      Parameters: TypeVariable list
      Shape: TypeShape }

[<RequireQualifiedAccess>]
type ValueKind =
    | Definition
    | Constructor of typeName: GlobalName * index: int
    | RecordConstructor of fieldsInSourceOrder: string list
    | External of viewId: string

type ValueInfo =
    { Name: GlobalName
      Scheme: Scheme
      Kind: ValueKind }

type OperatorInfo =
    { Name: GlobalName
      Function: ValueInfo
      Precedence: int
      Associativity: Associativity }

type Interface =
    { Module: ModuleId
      Values: Map<string, ValueInfo>
      Types: Map<string, TypeInfo>
      Operators: Map<string, OperatorInfo>
      ReferencedTypes: Map<GlobalName, TypeInfo> }

type Surface =
    { Module: ModuleId
      Values: Set<string>
      Types: Map<string, int>
      Operators: Set<string> }

[<RequireQualifiedAccess>]
type Dependency =
    | Ready of Interface
    | Blocked of ModuleId * Surface option * DiagnosticId list

[<RequireQualifiedAccess>]
type Primitive =
    | Int
    | Float
    | Bool
    | Char
    | String
    | List

/// The language's own types, which the compiler knows without any library. They all live in elm/core, whose pinned
/// version is said by library-signatures/elm-core.txt.
module Language =
    /// The package that declares the language's own types.
    let corePackage = "elm/core"

    /// Whether a package id names elm/core, whatever pinned version follows.
    let isCorePackage (package: string) =
        package.StartsWith(corePackage + "@", System.StringComparison.Ordinal)

    /// Each primitive, the module of elm/core that declares it, and its name there.
    let primitives: (Primitive * string list * string) list =
        [ Primitive.Int, [ "Basics" ], "Int"
          Primitive.Float, [ "Basics" ], "Float"
          Primitive.Bool, [ "Basics" ], "Bool"
          Primitive.Char, [ "Char" ], "Char"
          Primitive.String, [ "String" ], "String"
          Primitive.List, [ "List" ], "List" ]

    /// The primitive a name is, when it is one of elm/core's own types.
    let primitive (name: GlobalName) : Primitive option =
        if isCorePackage name.Module.Package then
            primitives
            |> List.tryPick (fun (primitive, moduleName, typeName) ->
                if name.Module.Name = moduleName && name.Name = typeName then
                    Some primitive
                else
                    None)
        else
            None

type PortRule =
    { Shape: Scheme
      PayloadVariable: int
      MessageVariable: int }

type PayloadPolicy =
    { Atoms: Set<GlobalName>
      Containers: Set<GlobalName>
      Unit: bool
      Tuples: bool
      Records: bool }

/// What an infix use of an operator's function means, where that is more than a call.
[<RequireQualifiedAccess>]
type OperatorMeaning =
    | StopsAt of bool
    | AppliesLeft
    | AppliesRight

/// An external that is also given functions or constructors, before its own arguments. A constructor with a record in it
/// takes the fields instead, in the order of their names, because libraries cannot make records.
type Gift =
    {
        /// With the gifts, where the external's own type has none.
        Scheme: Scheme
        /// Of the module that uses it, or of another.
        Functions: (ModuleId option * string) list
        /// Whether the module's name comes first of all.
        Named: bool
    }

/// What the library catalog says about meaning, for making core.
type Meanings =
    {
        Operators: Map<GlobalName, OperatorMeaning>
        /// By the external's name.
        Gifts: Map<string, Gift>
    }

type ModuleContext =
    { Source: SourceFile
      Problems: Diagnostic list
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
      AllowOperators: bool
      AllowKernel: bool
      AllowPorts: bool
      AllowForeign: bool
      PortRules: PortRule list
      PortPayload: PayloadPolicy }

[<RequireQualifiedAccess>]
type Reference =
    | Local of BindingId
    | Global of ValueInfo
    | Broken of DiagnosticId list

type ResolvedOperator =
    { Name: GlobalName
      Function: Reference
      Precedence: int
      Associativity: Associativity }

type Binder =
    { Id: BindingId
      Name: string
      Range: SourceRange
      Global: GlobalName option }

[<RequireQualifiedAccess>]
type Literal =
    | Number of NumericLiteral
    | String of string
    | Character of System.Text.Rune

type Pattern<'t> =
    { Id: NodeId
      Range: SourceRange
      Type: 't
      Form: PatternForm<'t> }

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

type Expr<'t> =
    { Id: NodeId
      Range: SourceRange
      Type: 't
      Form: ExprForm<'t> }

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
    { Id: BindingId
      Range: SourceRange
      Head: BindingHead<'t>
      Body: Expr<'t>
      Annotation: Scheme option
      AnnotationProblems: DiagnosticId list
      SourceAnnotation: Located<TypeSyntax> option
      Conditions: BindingCondition<'t> list }

and BindingCondition<'t> =
    { Kind: ConditionKind
      Range: SourceRange
      Body: Expr<'t>
      Result: Binder option }

and BindingGroup<'t> =
    { Recursive: bool
      Bindings: Binding<'t> list }

type ExportSelection =
    { Values: Set<string>
      Types: Map<string, bool>
      Operators: Set<string> }

type ResolvedModule =
    { Context: ModuleContext
      Surface: Surface
      Exports: ExportSelection
      Types: Map<GlobalName, TypeInfo>
      Operators: Map<string, ResolvedOperator>
      // Local union/record constructors, authorised additions and ports; functions are in Groups.
      StaticValues: Map<string, ValueInfo>
      Origins: Map<OriginKey, Related>
      Groups: BindingGroup<unit> list
      Mentions: Mention array }

type Candidate =
    { Resolved: ResolvedModule
      Groups: BindingGroup<Type> list
      Variables: IReadOnlyDictionary<int, TypeVariable>
      Schemes: IReadOnlyDictionary<BindingId, Scheme>
      Quantifiers: IReadOnlyDictionary<BindingId, int list>
      // Instantiated arguments, in the referenced scheme's variable order.
      Instantiations: IReadOnlyDictionary<NodeId, Type list>
      // Every error that leaves something here without a type, including errors in other modules.
      Unknowns: Set<DiagnosticId> }

type CheckedModule =
    internal
        { Source: SourceFile
          Primitives: Map<Primitive, GlobalName>
          Groups: BindingGroup<Type> list
          Variables: IReadOnlyDictionary<int, TypeVariable>
          Schemes: IReadOnlyDictionary<BindingId, Scheme>
          Quantifiers: IReadOnlyDictionary<BindingId, int list>
          Instantiations: IReadOnlyDictionary<NodeId, Type list>
          Interface: Interface
          Types: Map<GlobalName, TypeInfo> }

type CheckResult =
    { Checked: CheckedModule option
      Dependency: Dependency
      Diagnostics: Diagnostic list
      Origins: Map<OriginKey, Related> }
