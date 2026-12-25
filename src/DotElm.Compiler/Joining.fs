/// Makes one loop of several list functions in a row. `items |> List.map f |> List.filter p |> List.foldl step start`
/// builds two lists that nothing else sees, and after this it builds none. `List.range` gives no list either then, and
/// `List.sum`, `List.product` and `List.length` count as folds.
///
/// The value stays the same, and so does whether there is a fault. When two of the functions could fail, the other one
/// may be first now, since each item goes through all of them before the next one starts. `Debug.log` in them shows
/// that order. Proofs read the original.
module internal DotElm.Compiler.Joining

open System
open System.Runtime.CompilerServices
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// Folds over whole numbers from one to another: as `foldl`, with those two in the place of the list.
let private foldRange = "Elm.Kernel.List.foldRange"

[<RequireQualifiedAccess>]
type private Stage =
    | Changing of Expr
    | Keeping of Expr

[<RequireQualifiedAccess>]
type private Source =
    | Between of low: Expr * high: Expr
    | Items of Expr

/// The items that a fold gets: where they come from, their type there, and what happens to them, the first one first.
type private Row = { Source: Source; Kind: Type; Stages: Stage list }

let private isList (id: ModuleId) = id.Name = [ "List" ] && id.Package.StartsWith("elm/core@", StringComparison.Ordinal)

/// The name of a function of elm/core's `List` that is called, and what it is given.
let private (|ListCall|_|) (item: Expr) =
    match item.Form with
    | Form.Apply({ Form = Form.Global(called, _) }, given) when isList called.Module -> Some(called.Name, given)
    | _ -> None

let private itemOf kind =
    match kind with
    | Type.Named(_, [ item ]) -> item
    | _ -> kind

let rec private rowOf later (items: Expr) =
    match items with
    | ListCall("map", [ change; before ]) -> rowOf (Stage.Changing change :: later) before
    | ListCall("filter", [ isWanted; before ]) -> rowOf (Stage.Keeping isWanted :: later) before
    | ListCall("range", [ low; high ]) -> {
        Source = Source.Between(low, high)
        Kind = itemOf items.Type
        Stages = later
      }
    | _ -> { Source = Source.Items items; Kind = itemOf items.Type; Stages = later }

let private isWorthJoining row =
    match row.Source with
    | Source.Between _ -> true
    | Source.Items _ -> not row.Stages.IsEmpty

/// For each use whether it may run any number of times, or not at all: in a function, a branch, or after `&&`. A list
/// that is worked out there instead would have its faults there too.
let rec private usesOf local (item: Expr) =
    let sometimes items = items |> List.collect (usesOf local) |> List.map (fun _ -> true)
    match item.Form with
    | Form.Local(id, _) -> if id = local then [ false ] else []
    | Form.Lambda(_, body) -> sometimes [ body ]
    | Form.If(condition, yes, no) -> usesOf local condition @ sometimes [ yes; no ]
    | Form.Match(subject, _, branches) -> usesOf local subject @ sometimes (branches |> List.map _.Body)
    | Form.Apply({ Form = Form.Global(called, _) }, [ first; second ]) when
        called.Module.Name = [ "Basics" ] && (called.Name = "and" || called.Name = "or")
        ->
        usesOf local first @ sometimes [ second ]
    | form -> Exprs.children form |> List.collect (usesOf local)

let rec private replaced local value (item: Expr) =
    match item.Form with
    | Form.Local(id, _) when id = local -> value
    | form -> { item with Form = Exprs.withChildren form (Exprs.children form |> List.map (replaced local value)) }

/// A list with a name that is used once, right where it is, needs no name.
let rec private withSingleUse form =
    match form with
    | Form.Let({ Recursive = false; Bindings = [ { Local = local; Quantified = []; Body = value } ] }, body) ->
        match value with
        | ListCall(("map" | "filter" | "range"), _) when usesOf local body = [ false ] ->
            withSingleUse (replaced local value body).Form
        | _ -> form
    | _ -> form

/// A call of a function that is written once, so that its body can go where the call is.
let private applied kind (func: Expr) (given: Expr list) =
    match func.Form with
    | Form.Lambda(parameters, body) when parameters.Length <= given.Length -> Inlining.called kind parameters body given
    | Form.Apply(head, before) -> { func with Type = kind; Form = Form.Apply(head, before @ given) }
    | _ -> { func with Type = kind; Form = Form.Apply(func, given) }

let private resultOf (item: Expr) =
    match item.Type with
    | Type.Function(_, result) -> result
    | kind -> kind

/// Rewrites the definitions of one module. `folds` has the functions of `List` that are one fold of the list they are
/// given last.
type private Writer(home: Module, folds: Map<string, Definition>) =
    let mutable last = Definitions.ofModule home |> List.fold (fun most item -> max most (Inlining.highest item.Body)) 0
    let fresh () =
        last <- last + 1
        last

    let mutable written = 0

    let held (item: Expr) =
        if Inlining.isTrivial item then
            item, None
        else
            let local = fresh ()
            { item with Form = Form.Local(local, []) }, Some({ Local = local; Name = "held"; Type = item.Type }, item)

    /// A function that costs nothing to name in every round of a loop, with what has to be worked out before the loop.
    let rec readied (func: Expr) =
        match func.Form with
        | Form.Lambda _
        | Form.Global _
        | Form.External _
        | Form.Constructor _
        | Form.Local _ -> func, []
        | Form.Apply(head, given) ->
            let ready, before = readied head
            let items = List.map held given
            { func with Form = Form.Apply(ready, List.map fst items) }, before @ List.choose snd items
        | _ ->
            let item, before = held func
            item, Option.toList before

    /// What one round gives: the state after an item has gone through what is left.
    let rec round step (state: Expr) stages item =
        match stages with
        | [] -> applied state.Type step [ item; state ]
        | Stage.Changing change :: rest ->
            let parameter = { Local = fresh (); Name = "changed"; Type = resultOf change }
            let body =
                round step state rest { state with Type = parameter.Type; Form = Form.Local(parameter.Local, []) }
            Inlining.bind parameter (applied parameter.Type change [ item ]) body
        | Stage.Keeping isWanted :: rest ->
            let body = round step state rest item
            { state with Form = Form.If(applied (resultOf isWanted) isWanted [ item ], body, state) }

    let readiedStage stage =
        match stage with
        | Stage.Changing change ->
            let ready, before = readied change
            Stage.Changing ready, before
        | Stage.Keeping isWanted ->
            let ready, before = readied isWanted
            Stage.Keeping ready, before

    /// A fold over the source itself. `folded` is the fold as it was written.
    let joined (folded: Expr) (item: Expr) step start row =
        written <- written + 1
        let kind = item.Type
        let ready, beforeStep = readied step
        let stages = List.map readiedStage row.Stages
        let one = { Local = fresh (); Name = "item"; Type = row.Kind }
        let state = { Local = fresh (); Name = "state"; Type = kind }
        let use' (parameter: Parameter) = { item with Type = parameter.Type; Form = Form.Local(parameter.Local, []) }
        let body = round ready (use' state) (List.map fst stages) (use' one)
        let stepKind = Type.Function(row.Kind, Type.Function(kind, kind))
        let func = { item with Type = stepKind; Form = Form.Lambda([ one; state ], body) }
        let call headForm (sources: Expr list) =
            let sourceKind = (sources, kind) ||> List.foldBack (fun source result -> Type.Function(source.Type, result))
            let head = { item with Type = Type.Function(stepKind, Type.Function(kind, sourceKind)); Form = headForm }
            { item with Form = Form.Apply(head, func :: start :: sources) }
        let whole =
            match row.Source, folded.Form with
            | Source.Between(low, high), _ -> call (Form.External(foldRange, [ kind ])) [ low; high ]
            | Source.Items items, Form.Global(name, _) -> call (Form.Global(name, [ row.Kind; kind ])) [ items ]
            | _ -> failwith "a fold that is no function of List"
        List.foldBack
            (fun (parameter, value) body -> Inlining.bind parameter value body)
            (beforeStep @ List.collect snd stages)
            whole

    member _.Written = written

    member this.Rewrite(item: Expr) : Expr =
        let written = withSingleUse item.Form
        let form = Exprs.withChildren written (Exprs.children written |> List.map this.Rewrite)
        let item = { item with Form = form }
        match item.Form with
        | Form.Apply({ Form = Form.Global(name, types) } as head, given) when isList name.Module ->
            match name.Name, given, Map.tryFind name.Name folds with
            | "foldl", [ step; start; items ], _ when isWorthJoining (rowOf [] items) ->
                joined head item step start (rowOf [] items)
            // A function such as `sum`, whose body folds its only parameter, with the list in the place of that.
            | _, [ items ], Some definition when isWorthJoining (rowOf [] items) ->
                match (Inlining.writtenOut fresh item.Site definition types).Form with
                | Form.Lambda([ _ ], { Form = Form.Apply(head, [ step; start; _ ]) }) ->
                    joined head item step start (rowOf [] items)
                | _ -> item
            | _ -> item
        | _ -> item

/// The type of `foldRange`, from that of `foldl`.
let private rangeScheme (foldl: Definition) number =
    match foldl.Body.Type with
    | Type.Function(Type.Function(_, step), Type.Function(state, Type.Function(_, result))) -> {
        Variables = foldl.Quantified |> List.filter (fun variable -> Type.Variable variable.Id = state)
        Body =
            Type.Function(
                Type.Function(number, step),
                Type.Function(state, Type.Function(number, Type.Function(number, result)))
            )
      }
    | kind -> { Variables = foldl.Quantified; Body = kind }

let rec private rangeUse (item: Expr) =
    match item.Form with
    | Form.Apply({ Form = Form.External(view, _) }, [ _; _; low; _ ]) when view = foldRange -> Some low.Type
    | form -> Exprs.children form |> List.tryPick rangeUse

/// What was made of each module, so that an unchanged module stays the same object and its image is reused.
let private made = ConditionalWeakTable<Module, Module>()

let private apply (foldl: Definition) folds (item: Module) =
    let writer = Writer(item, folds)
    let definitions =
        item.Definitions
        |> List.map (fun (recursive, members) ->
            recursive, members |> List.map (fun it -> { it with Body = writer.Rewrite it.Body }))
    let next = { item with Definitions = definitions }
    match Definitions.ofModule next |> List.tryPick (fun it -> rangeUse it.Body) with
    | Some number -> { next with Externals = next.Externals.Add(foldRange, rangeScheme foldl number) }
    | None -> next

/// The modules to compile, when the libraries have the fold over numbers.
let run (library: Generate.Library.Library) (modules: Map<ModuleId, Module>) : Map<ModuleId, Module> =
    let find name =
        modules
        |> Map.tryFindKey (fun id _ -> isList id)
        |> Option.bind (fun home -> Definitions.tryFindIn modules { Module = home; Name = name })
        |> Option.map snd
    match find "foldl" with
    | Some foldl when library.Functions.ContainsKey foldRange ->
        let folds =
            [ "length"; "product"; "sum" ]
            |> List.choose (fun name -> find name |> Option.map (fun definition -> name, definition))
            |> Map.ofList
        modules
        |> Map.map (fun id item -> if isList id then item else made.GetValue(item, fun item -> apply foldl folds item))
    | _ -> modules
