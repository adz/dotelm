/// Writes a small function out where it is given a function, as in `parsed |> andThen (\value -> ...)`. Compiled code
/// then makes no function value and has no call through one. The value, the faults and the order of calls stay the
/// same. Proofs read the original.
module internal DotElm.Compiler.Inlining

open System.Collections.Generic
open System.Runtime.CompilerServices
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

let private largest = 40

/// What a parameter stands for in the copy of a function's body.
[<RequireQualifiedAccess>]
type private Meaning =
    | Renamed of Local
    | Lambda of Parameter list * Expr
    /// A function that still waits for arguments, and those that it has. These cost nothing to work out again.
    | Waiting of head: Expr * held: Expr list

/// The number of parts, or more than the most when it has something that is not copied.
let rec private size (item: Expr) =
    match item.Form with
    | Form.Lambda _
    | Form.External _
    | Form.Negate _
    | Form.Update _ -> largest + 1
    | Form.Let(group, _) when group.Recursive || group.Bindings |> List.exists (fun b -> not b.Quantified.IsEmpty) ->
        largest + 1
    | form -> 1 + (Exprs.children form |> List.sumBy size)

let rec private names (item: Expr) : GlobalName list =
    match item.Form with
    | Form.Global(name, _) -> [ name ]
    | form -> Exprs.children form |> List.collect names

/// How often a function is used, and with how many arguments it is called where it is called.
let rec private uses (local: Local) (item: Expr) : int list =
    match item.Form with
    | Form.Local(id, _) when id = local -> [ 0 ]
    | Form.Apply({ Form = Form.Local(id, _) }, given) when id = local ->
        given.Length :: (given |> List.collect (uses local))
    | form -> Exprs.children form |> List.collect (uses local)

let rec highest (item: Expr) : Local =
    let bound =
        match item.Form with
        | Form.Lambda(parameters, _) -> parameters |> List.map _.Local
        | Form.Let(group, _) -> group.Bindings |> List.map _.Local
        | Form.Match(_, _, branches) -> branches |> List.collect (fun branch -> branch.Parameters |> List.map _.Local)
        | _ -> []
    (0, bound @ (Exprs.children item.Form |> List.map highest)) ||> List.fold max

let isTrivial (item: Expr) =
    match item.Form with
    | Form.Local(_, [])
    | Form.Constant _ -> true
    | _ -> false

let private isFunction (item: Expr) =
    match item.Type with
    | Type.Function _ -> true
    | _ -> false

let rec private retypedPlace kinds place =
    match place with
    | Place.Subject -> Place.Subject
    | Place.Part(parent, step, kind) -> Place.Part(retypedPlace kinds parent, step, kinds kind)

/// A decision tree with the types of a call.
let rec private retyped kinds tree =
    match tree with
    | Tree.Leaf(branch, places) -> Tree.Leaf(branch, List.map (retypedPlace kinds) places)
    | Tree.Switch(place, cases, otherwise) ->
        let cases = cases |> List.map (fun (test, tree) -> test, retyped kinds tree)
        Tree.Switch(retypedPlace kinds place, cases, Option.map (retyped kinds) otherwise)

/// What callers need to know of a function. Two are equal when a caller would be compiled the same.
type private Known = {
    Arity: int
    /// Its definition, when it is small enough to write out, without places in the source and with names of its own.
    Small: Definition option
    /// Whether another module can reach all that it uses.
    IsOpen: bool
}

/// The definition with local names and type variables counted from one, so that an edit around it changes nothing.
let private plain (definition: Definition) =
    let ids = definition.Quantified |> List.mapi (fun index variable -> variable.Id, index + 1) |> Map.ofList
    let kinds = Types.substitute (fun id -> Type.Variable(Map.tryFind id ids |> Option.defaultValue id))
    let locals = Dictionary<Local, Local>()
    let bind local =
        locals[local] <- locals.Count + 1
        locals[local]
    let own (parameters: Parameter list) =
        parameters |> List.map (fun it -> { it with Local = bind it.Local; Type = kinds it.Type })
    let rec go (item: Expr) : Expr =
        let form =
            match item.Form with
            | Form.Local(id, types) -> Form.Local(locals[id], List.map kinds types)
            | Form.Global(name, types) -> Form.Global(name, List.map kinds types)
            | Form.Constructor(constructor, types) -> Form.Constructor(constructor, List.map kinds types)
            | Form.Lambda(parameters, body) ->
                let parameters = own parameters
                Form.Lambda(parameters, go body)
            | Form.Let(group, body) ->
                let bindings =
                    group.Bindings
                    |> List.map (fun it ->
                        let value = go it.Body
                        { it with Local = bind it.Local; Body = value })
                Form.Let({ group with Bindings = bindings }, go body)
            | Form.Match(subject, tree, branches) ->
                let subject = go subject
                let branches =
                    branches
                    |> List.map (fun branch ->
                        let parameters = own branch.Parameters
                        { Parameters = parameters; Body = go branch.Body })
                Form.Match(subject, retyped kinds tree, branches)
            | form -> Exprs.withChildren form (Exprs.children form |> List.map go)
        { Type = kinds item.Type; Site = 0; Form = form }
    {
        definition with
            Quantified = definition.Quantified |> List.map (fun variable -> { variable with Id = ids[variable.Id] })
            Body = go definition.Body
    }

let private known (home: Module) isRecursive (definition: Definition) =
    match definition.Body.Form with
    | Form.Lambda(parameters, body) ->
        let isSmall = not isRecursive && size body <= largest
        let isReachable (used: GlobalName) = used.Module <> home.Id || home.Exports.Contains used.Name
        {
            Arity = parameters.Length
            Small = if isSmall then Some(plain definition) else None
            IsOpen = isSmall && List.forall isReachable (names body)
        }
    | _ -> { Arity = 0; Small = None; IsOpen = false }

let bind (parameter: Parameter) value (body: Expr) =
    let binding = { Local = parameter.Local; Name = parameter.Name; Quantified = []; Body = value }
    { body with Form = Form.Let({ Recursive = false; Bindings = [ binding ] }, body) }

/// Applies what is left of a call, whose arguments cost nothing to work out, to its result.
let rec private onward kind (item: Expr) (rest: Expr list) =
    if rest.IsEmpty then
        item
    else
        match item.Form with
        | Form.Apply(head, given) -> { item with Type = kind; Form = Form.Apply(head, given @ rest) }
        | Form.Let(group, body) ->
            let body = onward kind body rest
            { item with Type = kind; Form = Form.Let(group, body) }
        | Form.Lambda(parameters, body) when parameters.Length <= rest.Length -> called kind parameters body rest
        | _ -> { item with Type = kind; Form = Form.Apply(item, rest) }

/// The body of a function with its arguments bound in their order.
and called kind (parameters: Parameter list) body (given: Expr list) =
    let own, rest = List.splitAt parameters.Length given
    let trivial, others = List.zip parameters own |> List.partition (snd >> isTrivial)
    let locals =
        trivial
        |> List.choose (fun (parameter, value) ->
            match value.Form with
            | Form.Local(id, _) -> Some(parameter.Local, id)
            | _ -> None)
    let constants = trivial |> List.filter (fun (p, _) -> not (List.exists (fst >> (=) p.Local) locals))
    let body = renamed (Map.ofList locals) body
    List.foldBack
        (fun (parameter, value) body -> bind parameter value body)
        (others @ constants)
        (onward kind body rest)

/// The same expression with other names for free variables. A lambda is used once, so what it binds keeps its
/// names.
and private renamed (locals: Map<Local, Local>) (item: Expr) =
    if locals.IsEmpty then
        item
    else
        match item.Form with
        | Form.Local(id, types) when locals.ContainsKey id -> { item with Form = Form.Local(locals[id], types) }
        | form -> { item with Form = Exprs.withChildren form (Exprs.children form |> List.map (renamed locals)) }

/// A copy of a function's body, with new names for what it binds and the types of this call.
let private copy fresh site (kinds: Type -> Type) (meanings: Map<Local, Meaning>) (body: Expr) =
    let rec go (meanings: Map<Local, Meaning>) (item: Expr) : Expr =
        let here form = { Type = kinds item.Type; Site = site; Form = form }
        let bound (parameters: Parameter list) =
            parameters |> List.map (fun it -> { it with Local = fresh (); Type = kinds it.Type })
        match item.Form with
        | Form.Local(id, types) ->
            match meanings[id] with
            | Meaning.Renamed other -> here (Form.Local(other, List.map kinds types))
            | Meaning.Lambda _
            | Meaning.Waiting _ -> failwith "a function is used as a value"
        | Form.Apply({ Form = Form.Local(id, _) } as head, given) ->
            let given = List.map (go meanings) given
            match meanings[id] with
            | Meaning.Renamed _ -> here (Form.Apply(go meanings head, given))
            | Meaning.Lambda(parameters, body) -> called (kinds item.Type) parameters body given
            | Meaning.Waiting(head, held) -> here (Form.Apply(head, held @ given))
        | Form.Global(name, types) -> here (Form.Global(name, List.map kinds types))
        | Form.Constructor(constructor, types) -> here (Form.Constructor(constructor, List.map kinds types))
        | Form.Let(group, body) ->
            let binding = List.exactlyOne group.Bindings
            let local = fresh ()
            let value = go meanings binding.Body
            let group = { group with Bindings = [ { binding with Local = local; Body = value } ] }
            here (Form.Let(group, go (meanings.Add(binding.Local, Meaning.Renamed local)) body))
        | Form.Lambda(parameters, body) ->
            let own = bound parameters
            let inside =
                (meanings, List.zip parameters own)
                ||> List.fold (fun meanings (old, next) -> meanings.Add(old.Local, Meaning.Renamed next.Local))
            here (Form.Lambda(own, go inside body))
        | Form.Match(subject, tree, branches) ->
            let branches =
                branches
                |> List.map (fun branch ->
                    let parameters = bound branch.Parameters
                    let inside =
                        (meanings, List.zip branch.Parameters parameters)
                        ||> List.fold (fun meanings (old, next) -> meanings.Add(old.Local, Meaning.Renamed next.Local))
                    { Parameters = parameters; Body = go inside branch.Body })
            here (Form.Match(go meanings subject, retyped kinds tree, branches))
        | form -> here (Exprs.withChildren form (Exprs.children form |> List.map (go meanings)))
    go meanings body

/// A definition's body at the types of one use, with new names for all that it binds.
let writtenOut (fresh: unit -> Local) site (definition: Definition) types =
    let kinds = Types.instantiate definition.Quantified types
    copy fresh site kinds Map.empty definition.Body

/// Rewrites the definitions of one module. `find` gives a definition anywhere in the program that is not recursive.
type private Writer(home: Module, find: GlobalName -> Known option) =
    let mutable last = Definitions.ofModule home |> List.fold (fun most item -> max most (highest item.Body)) 0
    let fresh () =
        last <- last + 1
        last

    let mutable written = 0

    let arity name = find name |> Option.map _.Arity |> Option.defaultValue 0

    let canCopy (name: GlobalName) =
        match find name with
        | Some { Small = Some({ Body = { Form = Form.Lambda(parameters, body) } } as definition); IsOpen = isOpen } when
            isOpen || name.Module = home.Id
            ->
            Some(definition, parameters, body)
        | _ -> None

    /// What to put in the place of an argument, and what must be worked out before.
    let meaning isUsedOnce (counts: int list) (parameter: Parameter) (value: Expr) =
        let plain () =
            let local = fresh ()
            Meaning.Renamed local, [ { parameter with Local = local; Type = value.Type }, value ]
        let waiting head (given: Expr list) =
            let held = given |> List.map (fun item -> if isTrivial item then item, None else item, Some(fresh ()))
            let locals =
                held
                |> List.map (fun (item, local) ->
                    match local with
                    | None -> item
                    | Some id -> { item with Form = Form.Local(id, []) })
            let before =
                held
                |> List.choose (fun (item, local) ->
                    local |> Option.map (fun id -> { Local = id; Name = parameter.Name; Type = item.Type }, item))
            Meaning.Waiting(head, locals), before
        let head, given =
            match value.Form with
            | Form.Apply(head, given) -> head, given
            | _ -> value, []
        match value.Form, head.Form with
        | _ when not isUsedOnce || counts = [ 0 ] -> plain ()
        | Form.Lambda(parameters, body), _ when parameters.Length <= counts.Head -> Meaning.Lambda(parameters, body), []
        | _, Form.Global(name, _) when given.Length < arity name -> waiting head given
        | _, Form.Constructor(constructor, _) when given.Length < constructor.Arity -> waiting head given
        | _ -> plain ()

    let write (call: Expr) (definition: Definition, parameters: Parameter list, body: Expr) types (given: Expr list) =
        let meanings =
            List.zip parameters given
            |> List.map (fun (parameter, value) ->
                let counts = uses parameter.Local body
                parameter.Local, meaning (counts.Length = 1) counts parameter value)
        let isPlain =
            function
            | _, (Meaning.Renamed _, _) -> true
            | _ -> false
        if List.forall isPlain meanings then
            None
        else
            written <- written + 1
            let kinds = Types.instantiate definition.Quantified types
            let inside = meanings |> List.map (fun (id, (it, _)) -> id, it) |> Map.ofList
            let body = copy fresh call.Site kinds inside body
            let before = meanings |> List.collect (snd >> snd)
            Some(List.foldBack (fun (parameter, value) body -> bind parameter value body) before body)

    /// How many calls were written out.
    member _.Written = written

    member _.Rewrite(item: Expr) : Expr =
        let rec rewrite (item: Expr) =
            let form = Exprs.withChildren item.Form (Exprs.children item.Form |> List.map rewrite)
            let item = { item with Form = form }
            match form with
            | Form.Apply({ Form = Form.Global(name, types) }, given) when List.exists isFunction given ->
                match canCopy name with
                | Some((_, parameters, _) as found) when parameters.Length = given.Length ->
                    write item found types given |> Option.defaultValue item
                | _ -> item
            | _ -> item
        rewrite item

type private Made = { Result: Module; Asked: (GlobalName * Known option) list }

/// What was made of each module, and what it was told of the functions that it calls, so that an unchanged module stays
/// the same object and its image is reused.
let private made = ConditionalWeakTable<Module, Made>()

/// What there is to know of each function of a module, worked out when it is asked for.
let private functions = ConditionalWeakTable<Module, Dictionary<string, Lazy<Known>>>()

let private functionsOf (home: Module) =
    functions.GetValue(
        home,
        fun home ->
            let all = Dictionary<string, Lazy<Known>>()
            for recursive, members in home.Definitions do
                for definition in members do
                    all[definition.Name.Name] <- lazy (known home recursive definition)
            all
    )

let private make find (item: Module) =
    let asked = Dictionary<GlobalName, Known option>()
    let remember name =
        match asked.TryGetValue name with
        | true, found -> found
        | _ ->
            let found = find name
            asked[name] <- found
            found
    let writer = Writer(item, remember)
    let definitions =
        item.Definitions
        |> List.map (fun (recursive, members) ->
            recursive, members |> List.map (fun it -> { it with Body = writer.Rewrite it.Body }))
    {
        Result = if writer.Written = 0 then item else { item with Definitions = definitions }
        Asked = [ for KeyValue(name, found) in asked -> name, found ]
    }

/// The modules to compile.
let run (modules: Map<ModuleId, Module>) : Map<ModuleId, Module> =
    let find (name: GlobalName) =
        match Map.tryFind name.Module modules with
        | Some home ->
            match (functionsOf home).TryGetValue name.Name with
            | true, found -> Some found.Value
            | _ -> None
        | None -> None
    modules
    |> Map.map (fun _ item ->
        match made.TryGetValue item with
        | true, old when old.Asked |> List.forall (fun (name, found) -> found = find name) -> old.Result
        | _ ->
            let next = make find item
            made.AddOrUpdate(item, next)
            next.Result)
