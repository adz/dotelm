/// A program as plain methods: no function inside another, and for each one what it captures and which types it is generic in.
/// Only what the roots reach is here. Nothing in this file knows about .NET's own types.
module internal Termacy.Elm.Compiler.Generate.Flat

open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

/// Types for a callee's own type variables. Any others are those of a function around both, and stay as they are.
type Given = Map<int, Type>

type Code = { Type: Type; Site: Site; Op: Op }

and [<RequireQualifiedAccess>] Op =
    | Constant of Constant
    | Local of Local
    /// A module's value.
    | Value of Method * Given
    /// Captures are passed on by their own names, so only the arguments are here.
    | Call of Method * Given * Code list
    /// The method as a function value, holding its captures.
    | Closure of Method * Given
    /// The method being run, from its beginning with other arguments.
    | Again of Code list
    | External of view: string * Type list * Code list
    | Case of Constructor * Code list
    | Tuple of Code list
    | List of Code list
    | Record of (string * Code) list
    | Update of Code * (string * Code) list
    | Part of Code * Step
    | Apply of Code * Code list
    | Negate of Code
    | If of Code * Code * Code
    | Let of Parameter * Code * Code
    | Match of Code * Tree * (Parameter list * Code) list

and Method(id: int, home: Module, name: string, owner: string, parameters: Parameter list, result: Type) =
    member _.Id = id
    member _.Home = home
    member _.Name = name
    /// The definition it is part of.
    member _.Owner = owner
    member _.Parameters = parameters
    member _.Result = result
    member val Body = Unchecked.defaultof<Code> with get, set
    member val Captures: Parameter list = [] with get, set
    /// The type variables and open records it is generic in.
    member val Keys: Type list = [] with get, set
    /// Set when the method must make sure that there is stack left.
    member val Guarded = false with get, set
    /// A module's own definition, as opposed to a function inside one.
    member val Definition: Definition option = None with get, set
    /// For a module's value: set when it can be needed while it is being worked out.
    member val Delayed = false with get, set
    member _.IsValue = parameters.IsEmpty
    member val Imported = false with get, set

type TypeLayout =
    {
        Info: TypeDefinition
        /// What its class is generic in.
        Keys: Type list
    }

type Program =
    {
        Methods: Method list
        /// Values with one type, each after those it needs.
        Values: Method list
        Types: Dictionary<GlobalName, TypeLayout>
        Contents: Map<GlobalName, Method>
    }

let given (variables: TypeVariable list) (types: Type list) : Given =
    List.zip (variables |> List.map _.Id) types |> Map.ofList

let substitute (given: Given) kind =
    if given.IsEmpty then
        kind
    else
        Types.substitute
            (fun id ->
                match Map.tryFind id given with
                | Some kind -> kind
                | None -> Type.Variable id)
            kind

let rec iterate f code =
    f code
    let all = List.iter (iterate f)

    match code.Op with
    | Op.Constant _
    | Op.Local _
    | Op.Value _
    | Op.Closure _ -> ()
    | Op.Call(_, _, items)
    | Op.Again items
    | Op.External(_, _, items)
    | Op.Case(_, items)
    | Op.Tuple items
    | Op.List items -> all items
    | Op.Record fields -> all (List.map snd fields)
    | Op.Update(target, fields) ->
        iterate f target
        all (List.map snd fields)
    | Op.Part(target, _)
    | Op.Negate target -> iterate f target
    | Op.Apply(head, items) ->
        iterate f head
        all items
    | Op.If(a, b, c) -> all [ a; b; c ]
    | Op.Let(_, value, body) ->
        iterate f value
        iterate f body
    | Op.Match(subject, _, branches) ->
        iterate f subject
        all (List.map snd branches)

/// The type of a function once it has had some arguments.
let rec after count kind =
    match kind with
    | _ when count = 0 -> kind
    | Type.Function(_, result) -> after (count - 1) result
    | _ -> invalidOp "a function has fewer arguments than it is given"

let rec arguments count kind =
    match kind with
    | _ when count = 0 -> []
    | Type.Function(argument, result) -> argument :: arguments (count - 1) result
    | _ -> invalidOp "a function has fewer arguments than it is given"

/// A function inside a definition.
type private Inner =
    {
        Method: Method
        Quantified: TypeVariable list
        /// One value of it, made where it is defined, so that it is the same function wherever it is used.
        Value: Local option
        Used: bool ref
    }

[<RequireQualifiedAccess>]
type private Target =
    | Method of Method
    | Same of Expr
    | Value of Method

let linked
    (imports: Map<GlobalName, Method>)
    (importedTypes: Map<GlobalName, TypeLayout>)
    (modules: Map<ModuleId, Module>)
    (contents: Map<GlobalName, GlobalName>)
    (arity: string -> int)
    (roots: GlobalName list)
    : Program =
    let definitions = Dictionary<GlobalName, struct (Module * Definition)>()
    let typeDefinitions = Dictionary<GlobalName, TypeDefinition>()
    let schemes = Dictionary<string, struct (Module * Scheme)>()

    for KeyValue(_, item) in modules do
        for definition in Definitions.ofModule item do
            definitions[definition.Name] <- struct (item, definition)

        for info in item.Types do
            typeDefinitions[info.Name] <- info

        for KeyValue(view, scheme) in item.Externals do
            schemes[view] <- struct (item, scheme)

    for KeyValue(name, item) in imports do
        definitions[name] <- struct (item.Home, item.Definition.Value)

        for KeyValue(view, scheme) in item.Home.Externals do
            schemes[view] <- struct (item.Home, scheme)

    for KeyValue(name, layout) in importedTypes do
        typeDefinitions[name] <- layout.Info

    let methods = ResizeArray<Method>()
    let pending = Queue<unit -> unit>()
    let fresh = ref 0

    let newLocal () =
        fresh.Value <- fresh.Value - 1
        fresh.Value

    let create home name owner parameters result =
        let made = Method(methods.Count, home, name, owner, parameters, result)
        methods.Add made
        made

    let numbers = Dictionary<struct (ModuleId * string), int>()

    /// A name for a function inside a definition, which no other in the module has.
    let innerName (home: Module) owner (name: string) =
        let full = $"{owner}.{name}"

        let count =
            match numbers.TryGetValue(struct (home.Id, full)) with
            | true, count -> count + 1
            | _ -> 1

        numbers[struct (home.Id, full)] <- count
        if count = 1 then full else $"{full}.{count}"

    let targets = Dictionary<GlobalName, Target>()
    let externals = Dictionary<string, Method>()
    let constructors = Dictionary<GlobalName * int, Method>()
    let code kind site op = { Type = kind; Site = site; Op = op }

    let rec target name : Target =
        match targets.TryGetValue name with
        | true, found -> found
        | _ when
            imports.ContainsKey name
            && (match imports[name].Definition.Value.Body.Form with
                | Form.Global _
                | Form.External _
                | Form.Constructor _ -> true
                | _ -> false)
            ->
            let found = Target.Same imports[name].Definition.Value.Body
            targets[name] <- found
            found
        | _ when imports.ContainsKey name ->
            let original = imports[name]

            let made =
                create original.Home original.Name original.Owner original.Parameters original.Result

            made.Definition <- original.Definition
            made.Keys <- original.Keys
            made.Imported <- true
            made.Body <- code original.Result 0 (Op.Constant Constant.Unit)

            let found =
                if made.IsValue then
                    Target.Value made
                else
                    Target.Method made

            targets[name] <- found
            found
        | _ ->
            let struct (home, definition) = definitions[name]

            let made parameters (body: Expr) =
                let made = create home name.Name name.Name parameters body.Type
                made.Definition <- Some definition
                pending.Enqueue(fun () -> made.Body <- convert home name.Name Map.empty body)
                made

            let found =
                match definition.Body.Form with
                | Form.Lambda(parameters, body) -> Target.Method(made parameters body)
                | Form.Global _
                | Form.External _
                | Form.Constructor _ -> Target.Same definition.Body
                | _ -> Target.Value(made [] definition.Body)

            targets[name] <- found
            found

    /// A use of something, applied to what is there. `kind` is the type of the use itself.
    and useOf home owner (env: Map<Local, Inner>) kind site (form: Form) (items: Code list) : Code =
        let count = items.Length

        let applied made =
            if items.IsEmpty then
                made
            else
                code (after count kind) site (Op.Apply(made, items))

        /// Calls with all the arguments it takes, and applies what that gives to the rest.
        let call takes full (whole: unit -> Code) =
            if count < takes then
                applied (whole ())
            else
                let made items =
                    code (after takes kind) site (full (List.take takes items))

                if count = takes then
                    made items
                else
                    // The call runs the function's body, and every argument comes before that.
                    let isReady (item: Code) =
                        match item.Op with
                        | Op.Local _
                        | Op.Constant _
                        | Op.Closure _ -> true
                        | _ -> false

                    let waiting = items |> List.skip takes |> List.exists (isReady >> not)

                    let kept =
                        items
                        |> List.map (fun item ->
                            if not waiting || isReady item then
                                None
                            else
                                Some
                                    { Local = newLocal ()
                                      Name = "argument"
                                      Type = item.Type })

                    let items' =
                        List.map2
                            (fun item kept ->
                                match kept with
                                | Some(kept: Parameter) -> code item.Type item.Site (Op.Local kept.Local)
                                | None -> item)
                            items
                            kept

                    let result =
                        code (after count kind) site (Op.Apply(made items', List.skip takes items'))

                    (List.zip items kept, result)
                    ||> List.foldBack (fun (item, kept) rest ->
                        match kept with
                        | Some kept -> code rest.Type rest.Site (Op.Let(kept, item, rest))
                        | None -> rest)

        let callMethod (called: Method) given =
            call called.Parameters.Length (fun items -> Op.Call(called, given, items)) (fun () ->
                code kind site (Op.Closure(called, given)))

        match form with
        | Form.Global(name, types) ->
            let struct (_, definition) = definitions[name]
            let given = given definition.Quantified types

            match target name with
            | Target.Method called -> callMethod called given
            | Target.Value value -> applied (code kind site (Op.Value(value, given)))
            | Target.Same body ->
                let form =
                    match body.Form with
                    | Form.Global(name, types) -> Form.Global(name, List.map (substitute given) types)
                    | Form.External(view, types) -> Form.External(view, List.map (substitute given) types)
                    | Form.Constructor(constructor, types) ->
                        Form.Constructor(constructor, List.map (substitute given) types)
                    | other -> other

                useOf home owner env kind site form items
        | Form.External(view, types) ->
            let takes = arity view

            let whole () =
                let struct (_, scheme) = schemes[view]

                let wrapper =
                    match externals.TryGetValue view with
                    | true, found -> found
                    | _ ->
                        let parameters =
                            arguments takes scheme.Body
                            |> List.mapi (fun index kind ->
                                { Local = newLocal ()
                                  Name = $"item{index}"
                                  Type = kind })

                        let made =
                            create home (innerName home owner view) owner parameters (after takes scheme.Body)

                        let own = scheme.Variables |> List.map (fun variable -> Type.Variable variable.Id)

                        made.Body <-
                            code
                                made.Result
                                site
                                (Op.External(
                                    view,
                                    own,
                                    parameters |> List.map (fun item -> code item.Type site (Op.Local item.Local))
                                ))

                        externals[view] <- made
                        made

                code kind site (Op.Closure(wrapper, given scheme.Variables types))

            call takes (fun items -> Op.External(view, types, items)) whole
        | Form.Constructor(constructor, types) ->
            let whole () =
                let info = typeDefinitions[constructor.Type]

                let wrapper =
                    match constructors.TryGetValue((constructor.Type, constructor.Index)) with
                    | true, found -> found
                    | _ ->
                        let parameters =
                            info.Cases
                            |> List.item constructor.Index
                            |> snd
                            |> List.mapi (fun index kind ->
                                { Local = newLocal ()
                                  Name = $"item{index}"
                                  Type = kind })

                        let result =
                            Type.Named(
                                constructor.Type,
                                info.Parameters |> List.map (fun variable -> Type.Variable variable.Id)
                            )

                        let made =
                            create home (innerName home owner constructor.Name) owner parameters result

                        made.Body <-
                            code
                                result
                                site
                                (Op.Case(
                                    constructor,
                                    parameters |> List.map (fun item -> code item.Type site (Op.Local item.Local))
                                ))

                        constructors[(constructor.Type, constructor.Index)] <- made
                        made

                code kind site (Op.Closure(wrapper, given info.Parameters types))

            call constructor.Arity (fun items -> Op.Case(constructor, items)) whole
        | Form.Local(local, types) when env.ContainsKey local ->
            let inner = env[local]

            match inner.Value with
            | Some value when count < inner.Method.Parameters.Length ->
                inner.Used.Value <- true
                applied (code kind site (Op.Local value))
            | _ -> callMethod inner.Method (given inner.Quantified types)
        | Form.Local(local, _) -> applied (code kind site (Op.Local local))
        | _ -> invalidOp "only names are used this way"

    and convert (home: Module) owner (env: Map<Local, Inner>) (expr: Expr) : Code =
        let go = convert home owner env
        let make op = code expr.Type expr.Site op

        match expr.Form with
        | Form.Global _
        | Form.External _
        | Form.Constructor _
        | Form.Local _ -> useOf home owner env expr.Type expr.Site expr.Form []
        | Form.Apply({ Form = Form.Global _ | Form.External _ | Form.Constructor _ | Form.Local _ } as head, items) ->
            useOf home owner env head.Type expr.Site head.Form (List.map go items)
        | Form.Apply(head, items) ->
            let head = go head
            make (Op.Apply(head, List.map go items))
        | Form.Constant value -> make (Op.Constant value)
        | Form.Tuple items -> make (Op.Tuple(List.map go items))
        | Form.List items -> make (Op.List(List.map go items))
        | Form.Record fields -> make (Op.Record(fields |> List.map (fun (name, item) -> name, go item)))
        | Form.Update(target, fields) ->
            let target = go target
            make (Op.Update(target, fields |> List.map (fun (name, item) -> name, go item)))
        | Form.Part(target, step) -> make (Op.Part(go target, step))
        | Form.Negate item -> make (Op.Negate(go item))
        | Form.If(condition, yes, no) ->
            let condition = go condition
            let yes = go yes
            make (Op.If(condition, yes, go no))
        | Form.Lambda(parameters, body) ->
            let made = create home (innerName home owner "function") owner parameters body.Type
            made.Body <- go body
            make (Op.Closure(made, Map.empty))
        | Form.Match(subject, tree, branches) ->
            let subject = go subject
            make (Op.Match(subject, tree, branches |> List.map (fun branch -> branch.Parameters, go branch.Body)))
        | Form.Let(group, body) -> bindings home owner env group body

    and bindings home owner env group body : Code =
        let quantifies (binding: Binding) = not binding.Quantified.IsEmpty

        let method (binding: Binding) =
            match binding.Body.Form with
            | Form.Lambda(parameters, body) ->
                create home (innerName home owner binding.Name) owner parameters body.Type, body
            | _ -> create home (innerName home owner binding.Name) owner [] binding.Body.Type, binding.Body

        let inner (binding: Binding) method value =
            { Method = method
              Quantified = binding.Quantified
              Value = value
              Used = ref false }

        /// Adds the function values that the rest turned out to need.
        let withValues (made: (Binding * Inner) list) rest =
            (made, rest)
            ||> List.foldBack (fun (binding, inner) rest ->
                match inner.Value with
                | Some local when inner.Used.Value ->
                    let kind = binding.Body.Type
                    let closure = code kind binding.Body.Site (Op.Closure(inner.Method, Map.empty))

                    code
                        rest.Type
                        rest.Site
                        (Op.Let(
                            { Local = local
                              Name = binding.Name
                              Type = kind },
                            closure,
                            rest
                        ))
                | _ -> rest)

        let outside binding method =
            inner binding method (if quantifies binding then None else Some(newLocal ()))

        if group.Recursive then
            let made = group.Bindings |> List.map (fun binding -> binding, method binding)

            let within =
                (env, made)
                ||> List.fold (fun env (binding, (method, _)) -> env.Add(binding.Local, inner binding method None))

            for _, (method, body) in made do
                method.Body <- convert home owner within body

            let outer =
                made |> List.map (fun (binding, (method, _)) -> binding, outside binding method)

            let env =
                (env, outer)
                ||> List.fold (fun env (binding, inner) -> env.Add(binding.Local, inner))

            withValues outer (convert home owner env body)
        else
            let rec go env remaining =
                match remaining with
                | [] -> convert home owner env body
                | (binding: Binding) :: rest ->
                    match binding.Body.Form with
                    | Form.Lambda _ ->
                        let method, body = method binding
                        method.Body <- convert home owner env body
                        let inner = outside binding method
                        withValues [ binding, inner ] (go (env.Add(binding.Local, inner)) rest)
                    | _ when quantifies binding ->
                        let method, body = method binding
                        method.Body <- convert home owner env body
                        go (env.Add(binding.Local, inner binding method None)) rest
                    | _ ->
                        let value = convert home owner env binding.Body
                        let rest = go env rest

                        code
                            rest.Type
                            rest.Site
                            (Op.Let(
                                { Local = binding.Local
                                  Name = binding.Name
                                  Type = binding.Body.Type },
                                value,
                                rest
                            ))

            go env group.Bindings

    /// A root, or a collection's function, is needed as a method of its own even when its definition only names another.
    let methodFor name =
        match target name with
        | Target.Method found
        | Target.Value found -> found
        | Target.Same body ->
            let struct (home, definition) = definitions[name]

            let takes =
                match body.Type with
                | Type.Function _ -> 1
                | _ -> 0

            let parameters =
                arguments takes body.Type
                |> List.map (fun kind ->
                    { Local = newLocal ()
                      Name = "item"
                      Type = kind })

            let made = create home name.Name name.Name parameters (after takes body.Type)
            made.Definition <- Some definition

            made.Body <-
                useOf
                    home
                    name.Name
                    Map.empty
                    body.Type
                    body.Site
                    body.Form
                    (parameters
                     |> List.map (fun item -> code item.Type body.Site (Op.Local item.Local)))

            targets[name] <- if takes = 0 then Target.Value made else Target.Method made
            made

    for root in roots do
        methodFor root |> ignore

    let contents =
        contents
        |> Map.filter (fun kind listed -> typeDefinitions.ContainsKey kind && definitions.ContainsKey listed)
        |> Map.map (fun _ listed -> methodFor listed)

    while pending.Count > 0 do
        pending.Dequeue () ()

    // What each method captures: what it and those it calls use from around them.
    let bound = Dictionary<int, HashSet<Local>>()
    let kinds = Dictionary<struct (ModuleId * Local), Parameter>()
    let captures = Array.init methods.Count (fun _ -> HashSet<Local>())

    let callers =
        Array.init methods.Count (fun _ -> ResizeArray<struct (Method * Given)>())

    let waiting = Queue<Method>(methods)

    for item in methods do
        let own = HashSet<Local>()
        bound[item.Id] <- own

        let bind (parameter: Parameter) =
            own.Add parameter.Local |> ignore
            kinds[struct (item.Home.Id, parameter.Local)] <- parameter

        List.iter bind item.Parameters

        item.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Let(parameter, _, _) -> bind parameter
            | Op.Match(_, _, branches) ->
                for parameters, _ in branches do
                    List.iter bind parameters
            | Op.Call(called, given, _)
            | Op.Closure(called, given)
            | Op.Value(called, given) -> callers[called.Id].Add(struct (item, given))
            | _ -> ())

        item.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Local local when not (own.Contains local) -> captures[item.Id].Add local |> ignore
            | _ -> ())

    let rec spread (queue: Queue<Method>) (step: Method -> Method -> Given -> bool) =
        while queue.Count > 0 do
            let called = queue.Dequeue()

            for struct (caller, given) in callers[called.Id] do
                if step called caller given then
                    queue.Enqueue caller

    spread waiting (fun called caller _ ->
        let mutable changed = false

        for local in captures[called.Id] do
            if not (bound[caller.Id].Contains local) && captures[caller.Id].Add local then
                changed <- true

        changed)

    for item in methods do
        item.Captures <-
            captures[item.Id]
            |> Seq.sort
            |> Seq.map (fun local -> kinds[struct (item.Home.Id, local)])
            |> List.ofSeq

        if item.Definition.IsSome && not item.Captures.IsEmpty then
            invalidOp $"{item.Name} uses something from outside itself"

    // What each type's class is generic in: its own parameters, and the open records in it where a parameter is a record's remainder.
    // A declaration does not say which parameters are remainders. How it uses them does, directly or in another type.
    let remainders = Dictionary<GlobalName, HashSet<int>>()

    for name in typeDefinitions.Keys do
        remainders[name] <- HashSet()

    let mutable learning = true

    while learning do
        learning <- false

        for info in typeDefinitions.Values do
            let found = remainders[info.Name]

            let rec go kind =
                match kind with
                | Type.Variable _
                | Type.Unit
                | Type.Poison _ -> ()
                | Type.Function(argument, result) ->
                    go argument
                    go result
                | Type.Tuple items -> List.iter go items
                | Type.Record(fields, tail) ->
                    if tail.IsSome && found.Add tail.Value then
                        learning <- true

                    for KeyValue(_, item) in fields do
                        go item
                | Type.Named(name, items) ->
                    List.iter go items

                    match typeDefinitions.TryGetValue name with
                    | true, other ->
                        for variable, item in List.zip other.Parameters items do
                            match item with
                            | Type.Variable id when remainders[name].Contains variable.Id ->
                                if found.Add id then
                                    learning <- true
                            | _ -> ()
                    | _ -> ()

            for _, kinds in info.Cases do
                List.iter go kinds

    let isOpen name =
        match remainders.TryGetValue name with
        | true, found -> found.Count > 0
        | _ -> false

    let layouts = Dictionary<GlobalName, TypeLayout>()

    let rec walk (found: ResizeArray<Type>) (seen: HashSet<Type>) kind =
        if seen.Add kind then
            match kind with
            | Type.Variable _ -> found.Add kind
            | Type.Named(_, [])
            | Type.Unit
            | Type.Poison _ -> ()
            | Type.Named(name, items) ->
                match layouts.TryGetValue name with
                | true, layout when isOpen name ->
                    let given = given layout.Info.Parameters items

                    for key in layout.Keys do
                        walk found seen (substitute given key)
                | _ -> List.iter (walk found seen) items
            | Type.Function(argument, result) ->
                walk found seen argument
                walk found seen result
            | Type.Tuple items -> List.iter (walk found seen) items
            | Type.Record(fields, tail) ->
                if tail.IsSome then
                    found.Add kind

                for KeyValue(_, item) in fields do
                    walk found seen item

    for KeyValue(name, info) in typeDefinitions do
        layouts[name] <-
            { Info = info
              Keys =
                info.Parameters
                |> List.filter (fun variable -> not (remainders[name].Contains variable.Id))
                |> List.map (fun variable -> Type.Variable variable.Id) }

    let open' =
        typeDefinitions.Values
        |> Seq.filter (fun info -> isOpen info.Name)
        |> List.ofSeq

    let mutable changed = true

    while changed do
        changed <- false

        for info in open' do
            let found = ResizeArray<Type>()
            let seen = HashSet<Type>()

            for key in layouts[info.Name].Keys do
                walk found seen key

            for _, kinds in info.Cases do
                List.iter (walk found seen) kinds

            if found.Count > layouts[info.Name].Keys.Length then
                layouts[info.Name] <- { Info = info; Keys = List.ofSeq found }
                changed <- true

    // What each method is generic in: the type variables and open records in it, and what those it uses need.
    let keys =
        Array.init methods.Count (fun _ -> struct (ResizeArray<Type>(), HashSet<Type>()))

    for item in methods do
        let struct (found, seen) = keys[item.Id]
        let see = walk found seen

        if item.Imported then
            for key in item.Keys do
                see key

        for parameter in item.Captures @ item.Parameters do
            see parameter.Type

        see item.Result

        item.Body
        |> iterate (fun code ->
            see code.Type

            match code.Op with
            | Op.External(_, types, _) -> List.iter see types
            | Op.Match(_, _, branches) ->
                for parameters, _ in branches do
                    for parameter in parameters do
                        see parameter.Type
            | _ -> ())

    spread (Queue<Method>(methods)) (fun called caller given ->
        let struct (needed, _) = keys[called.Id]
        let struct (found, seen) = keys[caller.Id]
        let before = found.Count

        for key in List.ofSeq needed do
            walk found seen (substitute given key)

        found.Count > before)

    for item in methods do
        let struct (found, _) = keys[item.Id]
        item.Keys <- List.ofSeq found

    // A call that a method makes to itself as the last thing it does starts it again.
    let rec loops (item: Method) code =
        let op =
            match code.Op with
            | Op.Call(called, given, items) when
                called.Id = item.Id
                && not items.IsEmpty
                && item.Keys |> List.forall (fun key -> substitute given key = key)
                ->
                Op.Again items
            | Op.If(condition, yes, no) -> Op.If(condition, loops item yes, loops item no)
            | Op.Let(parameter, value, body) -> Op.Let(parameter, value, loops item body)
            | Op.Match(subject, tree, branches) ->
                Op.Match(subject, tree, branches |> List.map (fun (parameters, body) -> parameters, loops item body))
            | other -> other

        { code with Op = op }

    for item in methods do
        item.Body <- loops item item.Body

    let calls = Array.init methods.Count (fun _ -> HashSet<int>())
    let uses = Array.init methods.Count (fun _ -> HashSet<int>())

    for item in methods do
        item.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Call(called, _, _)
            | Op.Value(called, _) ->
                calls[item.Id].Add called.Id |> ignore
                uses[item.Id].Add called.Id |> ignore
            | Op.Closure(called, _) -> uses[item.Id].Add called.Id |> ignore
            // Anything can be behind a function value, this method included.
            | Op.Apply _ -> item.Guarded <- true
            | Op.External(_, _, items) ->
                if items |> List.exists (fun item -> item.Type.IsFunction) then
                    item.Guarded <- true
            | _ -> ())

    let recursive (edges: HashSet<int> array) =
        Graph.components methods.Count (fun id -> List.ofSeq edges[id])
        |> List.map (fun group ->
            group,
            (match group with
             | [ only ] -> edges[only].Contains only
             | _ -> true))

    for group, recursive in recursive calls do
        if recursive then
            for id in group do
                methods[id].Guarded <- true

    let values =
        [ for group, recursive in recursive uses do
              for id in group do
                  let item = methods[id]

                  if item.Definition.IsSome && item.IsValue then
                      item.Delayed <- recursive

                      if item.Keys.IsEmpty then
                          item ]

    { Methods = List.ofSeq methods
      Values = values
      Types = layouts
      Contents = contents }

let build modules contents arity roots =
    linked Map.empty Map.empty modules contents arity roots
