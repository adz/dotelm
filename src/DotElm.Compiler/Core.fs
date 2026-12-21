/// A checked program with nothing of its syntax left: what it computes, in what order, with every type written down.
/// It knows nothing about .NET.
namespace DotElm.Compiler.Core

open DotElm.Compiler
open DotElm.Compiler.Checking

/// A variable inside one module. Each is bound once.
type Local = int
/// Where something came from: an index into the module's `Sites`.
type Site = int

type Constructor = { Type: GlobalName; Index: int; Name: string; Arity: int }

[<RequireQualifiedAccess>]
type Constant =
    /// An `Int`, a `Float` or still a `number`, as its type says.
    | Number of NumericLiteral
    | Bool of bool
    | Char of System.Text.Rune
    | String of string
    | Unit

/// One part of a value that is known to have it.
[<RequireQualifiedAccess>]
type Step =
    | Item of index: int
    | Head
    | Tail
    | Argument of Constructor * index: int
    | Label of string

/// The subject of a match, or a part of it.
[<RequireQualifiedAccess>]
type Place =
    | Subject
    | Part of Place * Step * Type

[<RequireQualifiedAccess>]
type Test =
    | Case of Constructor
    | Nil
    | Cons
    | Constant of Constant

/// Which branch a subject belongs to. A place is looked at only below the tests that prove it is there.
[<RequireQualifiedAccess>]
type Tree =
    /// The branch's parameters are these places, in order. Several leaves can lead to one branch.
    | Leaf of branch: int * Place list
    /// Without a default, the checker has shown that one of the tests succeeds.
    | Switch of Place * (Test * Tree) list * otherwise: Tree option

type Parameter = { Local: Local; Name: string; Type: Type }

type Expr = { Type: Type; Site: Site; Form: Form }
and [<RequireQualifiedAccess>] Form =
    | Constant of Constant
    /// Types are given for the definition's own variables, in their order.
    | Local of Local * Type list
    | Global of GlobalName * Type list
    /// Something implemented outside Elm, by the name of its one signature.
    | External of view: string * Type list
    /// As a function of its arguments, or the value itself when it has none.
    | Constructor of Constructor * Type list
    | Tuple of Expr list
    | List of Expr list
    /// Evaluated in the order written here.
    | Record of (string * Expr) list
    /// The record first, then the new values in order.
    | Update of Expr * (string * Expr) list
    | Part of Expr * Step
    | Lambda of Parameter list * Expr
    /// The function, then each argument from the left, then the call. It may have fewer or more than the function takes.
    | Apply of Expr * Expr list
    | Negate of Expr
    | If of Expr * Expr * Expr
    | Let of Group * Expr
    /// The subject is evaluated once.
    | Match of Expr * Tree * Branch list
and Branch = { Parameters: Parameter list; Body: Expr }
and Binding = { Local: Local; Name: string; Quantified: TypeVariable list; Body: Expr }
/// The members of a recursive group inside a definition are all lambdas.
and Group = { Recursive: bool; Bindings: Binding list }

type Definition = { Name: GlobalName; Quantified: TypeVariable list; Body: Expr }
type TypeDefinition = { Name: GlobalName; Parameters: TypeVariable list; Cases: (Constructor * Type list) list }
type Condition = {
    Function: GlobalName
    Kind: ConditionKind
    Number: int
    Predicate: Expr
    Text: string
    Range: SourceRange
}
type Invariant = { Definition: Definition; Target: Type; Text: string }

type Module = {
    Id: ModuleId
    Path: string
    SourceText: string
    Annotations: Map<GlobalName, Located<TypeSyntax>>
    Conditions: Condition list
    Invariants: Invariant list
    /// SHA-256 of the UTF-8 source, retained without rereading a possibly edited file.
    SourceHash: byte array
    /// Where a debugger finds the source. The same as Path, unless the files are known to stay where they are.
    Document: string
    Types: TypeDefinition list
    /// Each group after those it needs. Only functions and what waits inside them can need a later one.
    Definitions: (bool * Definition list) list
    Exports: Set<string>
    /// What the module needs from outside Elm.
    Externals: Map<string, Scheme>
    Sites: SourceRange array
}

/// The expressions a form is directly made of, in the order they are evaluated where there is one. This names every form,
/// so a new one must say its children here before the build can pass.
module Exprs =
    let children (form: Form) : Expr list =
        match form with
        | Form.Constant _
        | Form.Local _
        | Form.Global _
        | Form.External _
        | Form.Constructor _ -> []
        | Form.Tuple items
        | Form.List items -> items
        | Form.Record fields -> fields |> List.map snd
        | Form.Update(target, fields) -> target :: (fields |> List.map snd)
        | Form.Part(target, _) -> [ target ]
        | Form.Lambda(_, body) -> [ body ]
        | Form.Apply(head, items) -> head :: items
        | Form.Negate item -> [ item ]
        | Form.If(condition, yes, no) -> [ condition; yes; no ]
        | Form.Let(group, body) -> (group.Bindings |> List.map _.Body) @ [ body ]
        | Form.Match(subject, _, branches) -> subject :: (branches |> List.map _.Body)

    /// Rebuilds a form from new children, given in the order `children` lists them.
    let withChildren (form: Form) (items: Expr list) =
        match form, items with
        | (Form.Constant _ | Form.Local _ | Form.Global _ | Form.External _ | Form.Constructor _), _ -> form
        | Form.Tuple _, _ -> Form.Tuple items
        | Form.List _, _ -> Form.List items
        | Form.Record fields, _ -> Form.Record(List.map2 (fun (name, _) item -> name, item) fields items)
        | Form.Update(_, fields), target :: rest ->
            Form.Update(target, List.map2 (fun (name, _) item -> name, item) fields rest)
        | Form.Part(_, step), [ target ] -> Form.Part(target, step)
        | Form.Lambda(parameters, _), [ body ] -> Form.Lambda(parameters, body)
        | Form.Apply _, head :: rest -> Form.Apply(head, rest)
        | Form.Negate _, [ item ] -> Form.Negate item
        | Form.If _, [ condition; yes; no ] -> Form.If(condition, yes, no)
        | Form.Let(group, _), _ ->
            let bodies, body = List.splitAt group.Bindings.Length items
            Form.Let(
                { group with Bindings = List.map2 (fun (b: Binding) e -> { b with Body = e }) group.Bindings bodies },
                List.head body
            )
        | Form.Match(_, tree, branches), subject :: rest ->
            Form.Match(subject, tree, List.map2 (fun (b: Branch) e -> { b with Body = e }) branches rest)
        | _ -> failwith "withChildren: the children do not fit the form"

/// Looking definitions up by name, in one module or across them.
module Definitions =
    /// Every definition of a module, flattened out of its groups.
    let ofModule (item: Module) : Definition list = [
        for _, members in item.Definitions do
            yield! members
    ]

    /// A module's definition by name.
    let tryFind (item: Module) (name: GlobalName) : Definition option =
        item.Definitions
        |> List.tryPick (fun (_, members) -> members |> List.tryFind (fun definition -> definition.Name = name))

    /// A definition by name among modules, with the module it belongs to.
    let tryFindIn (modules: Map<ModuleId, Module>) (name: GlobalName) : (Module * Definition) option =
        match Map.tryFind name.Module modules with
        | Some home -> tryFind home name |> Option.map (fun definition -> home, definition)
        | None -> None

module Types =
    /// Replaces variables. One that stands for a record's remainder is replaced by that record's fields.
    let rec substitute (replace: int -> Type) kind =
        match kind with
        | Type.Variable id -> replace id
        | Type.Named(_, [])
        | Type.Unit
        | Type.Poison _ -> kind
        | Type.Named(name, items) -> Type.Named(name, List.map (substitute replace) items)
        | Type.Function(argument, result) -> Type.Function(substitute replace argument, substitute replace result)
        | Type.Tuple items -> Type.Tuple(List.map (substitute replace) items)
        | Type.Record(fields, tail) ->
            let fields = Map.map (fun _ item -> substitute replace item) fields
            match Option.map replace tail with
            | None -> Type.Record(fields, None)
            | Some(Type.Variable id) -> if fields.IsEmpty then Type.Variable id else Type.Record(fields, Some id)
            | Some(Type.Record(more, tail)) ->
                Type.Record(Map.fold (fun all name item -> Map.add name item all) more fields, tail)
            | Some other -> invalidOp $"a record's remainder became {other}"

    let instantiate (variables: TypeVariable list) (arguments: Type list) kind =
        if variables.IsEmpty then
            kind
        else
            let found = List.map2 (fun (variable: TypeVariable) argument -> variable.Id, argument) variables arguments
            substitute
                (fun id ->
                    match List.tryFind (fst >> (=) id) found with
                    | Some(_, kind) -> kind
                    | None -> Type.Variable id)
                kind

    let rec mentioned kind =
        match kind with
        | Type.Variable id -> Set.singleton id
        | Type.Named(_, items)
        | Type.Tuple items -> items |> List.map mentioned |> Set.unionMany
        | Type.Function(argument, result) -> Set.union (mentioned argument) (mentioned result)
        | Type.Record(fields, tail) ->
            let inside = fields |> Map.toList |> List.map (snd >> mentioned) |> Set.unionMany
            match tail with
            | Some id -> inside.Add id
            | None -> inside
        | Type.Unit
        | Type.Poison _ -> Set.empty

/// Runs work that follows a program's nesting. Source can be nested far deeper than an ordinary stack allows.
module Deep =
    let run (work: unit -> 'a) : 'a =
        let store = ref Unchecked.defaultof<Result<'a, exn>>
        let thread =
            System.Threading.Thread(
                (fun () ->
                    store.Value <-
                        try
                            Ok(work ())
                        with error ->
                            Error error),
                1 <<< 29
            )
        thread.Start()
        thread.Join()
        match store.Value with
        | Ok value -> value
        | Error error ->
            System.Runtime.ExceptionServices.ExceptionDispatchInfo.Throw error
            Unchecked.defaultof<'a>
