/// Plain methods, their captures and generic types, restricted to what the roots reach.
/// Nothing in this file knows about .NET's own types.
module internal DotElm.Compiler.Generate.Flat

open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// Types for a callee's variables. Variables belonging to an enclosing function stay as they are.
type Given = Map<int, Type>

type Code = { Type: Type; Site: Site; Op: Op }
and [<RequireQualifiedAccess>] Op =
    | Constant of Constant
    | Local of Local
    | Value of Method * Given
    /// Captures are passed by their own names; only explicit arguments are here.
    | Call of Method * Given * Code list
    | Closure of Method * Given
    | Again of Code list
    | External of view: string * Type list * Code list
    | Case of Constructor * Code list
    | Tuple of Code list
    | List of Code list
    | Record of (string * Code) list
    | Update of Code * (string * Code) list
    /// An update that may write into the old record, which `InPlace` finds.
    | Overwrite of Code * (string * Code) list
    /// These come from `Marks`. An update that writes into the old record when that has no mark.
    | Change of Code * (string * Code) list
    /// The value with a mark: somebody else may have it too.
    | Shared of Code
    /// The value, with a mark when the local has one.
    | SharedIf of Local * Code
    /// The value, after these got a mark.
    | Sharing of Parameter list * Code
    /// A new value in the place of the local's, when that has no mark.
    | Reuse of Local * Constructor * Code list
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
    member val Parameters: Parameter list = parameters with get, set
    member _.Result = result
    member val Body = Unchecked.defaultof<Code> with get, set
    member val Captures: Parameter list = [] with get, set
    /// Type variables and open records it is generic in.
    member val Keys: Type list = [] with get, set
    member val Guarded = false with get, set
    member val Definition: Definition option = None with get, set
    /// A module value that may be needed while it is being worked out.
    member val Delayed = false with get, set
    member _.IsValue = parameters.IsEmpty
    member val Imported = false with get, set
    /// Whether it follows the rules of `Marks`, and the parts of a match that get the mark of what they were in.
    member val IsMarked = false with get, set
    member val Inheriting: Set<Local> = Set.empty with get, set

type TypeLayout = { Info: TypeDefinition; Keys: Type list }
type Program = {
    Methods: Method list
    /// Values with one type, each after those it needs.
    Values: Method list
    Types: Dictionary<GlobalName, TypeLayout>
    Contents: Map<GlobalName, Method>
}
type Imports = { Methods: Map<GlobalName, Method>; Types: Map<GlobalName, TypeLayout> }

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

let rec iterate visit code =
    visit code
    let visitAll = List.iter (iterate visit)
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
    | Op.List items
    | Op.Reuse(_, _, items) -> visitAll items
    | Op.Record fields -> visitAll (List.map snd fields)
    | Op.Shared target
    | Op.SharedIf(_, target)
    | Op.Sharing(_, target) -> iterate visit target
    | Op.Change(target, fields)
    | Op.Update(target, fields)
    | Op.Overwrite(target, fields) ->
        iterate visit target
        visitAll (List.map snd fields)
    | Op.Part(target, _)
    | Op.Negate target -> iterate visit target
    | Op.Apply(head, items) ->
        iterate visit head
        visitAll items
    | Op.If(condition, whenTrue, whenFalse) -> visitAll [ condition; whenTrue; whenFalse ]
    | Op.Let(_, value, body) ->
        iterate visit value
        iterate visit body
    | Op.Match(subject, _, branches) ->
        iterate visit subject
        visitAll (List.map snd branches)

/// The code with a change to each code directly in it.
let changed (change: Code -> Code) (code: Code) =
    let all = List.map change
    let named items = items |> List.map (fun (name, value) -> name, change value)
    let operation =
        match code.Op with
        | Op.Constant _
        | Op.Local _
        | Op.Value _
        | Op.Closure _ -> code.Op
        | Op.Call(method, given, items) -> Op.Call(method, given, all items)
        | Op.Again items -> Op.Again(all items)
        | Op.External(view, types, items) -> Op.External(view, types, all items)
        | Op.Case(constructor, items) -> Op.Case(constructor, all items)
        | Op.Tuple items -> Op.Tuple(all items)
        | Op.List items -> Op.List(all items)
        | Op.Record fields -> Op.Record(named fields)
        | Op.Update(target, fields) -> Op.Update(change target, named fields)
        | Op.Overwrite(target, fields) -> Op.Overwrite(change target, named fields)
        | Op.Change(target, fields) -> Op.Change(change target, named fields)
        | Op.Shared target -> Op.Shared(change target)
        | Op.SharedIf(local, target) -> Op.SharedIf(local, change target)
        | Op.Sharing(captures, target) -> Op.Sharing(captures, change target)
        | Op.Reuse(local, constructor, items) -> Op.Reuse(local, constructor, all items)
        | Op.Part(target, step) -> Op.Part(change target, step)
        | Op.Apply(head, items) -> Op.Apply(change head, all items)
        | Op.Negate item -> Op.Negate(change item)
        | Op.If(condition, yes, no) -> Op.If(change condition, change yes, change no)
        | Op.Let(parameter, value, body) -> Op.Let(parameter, change value, change body)
        | Op.Match(subject, tree, branches) -> Op.Match(change subject, tree, named branches)
    { code with Op = operation }

let retypedParameter change (parameter: Parameter) = { parameter with Type = change parameter.Type }

let rec private retypedPlace change place =
    match place with
    | Place.Subject -> place
    | Place.Part(whole, step, kind) -> Place.Part(retypedPlace change whole, step, change kind)

let rec private retypedTree change tree =
    match tree with
    | Tree.Leaf(branch, places) -> Tree.Leaf(branch, List.map (retypedPlace change) places)
    | Tree.Switch(place, cases, otherwise) ->
        let cases = cases |> List.map (fun (test, tree) -> test, retypedTree change tree)
        Tree.Switch(retypedPlace change place, cases, Option.map (retypedTree change) otherwise)

/// The code with a change to its own types, but not to those of the codes in it.
let retyped (change: Type -> Type) (code: Code) =
    let operation =
        match code.Op with
        | Op.External(view, types, items) -> Op.External(view, List.map change types, items)
        | Op.Let(parameter, value, body) -> Op.Let(retypedParameter change parameter, value, body)
        | Op.Match(subject, tree, branches) ->
            let branches =
                branches |> List.map (fun (parameters, body) -> List.map (retypedParameter change) parameters, body)
            Op.Match(subject, retypedTree change tree, branches)
        // every other form: it has no types of its own, or only those given to a method.
        | operation -> operation
    { code with Type = change code.Type; Op = operation }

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

let private code kind site operation = { Type = kind; Site = site; Op = operation }

type private Inner = {
    Method: Method
    Quantified: TypeVariable list
    /// One shared function value, allocated only if a use needs it.
    Value: Local option
    Used: bool ref
}

[<RequireQualifiedAccess>]
type private Target =
    | Method of Method
    | Same of Expr
    | Value of Method

type private Scope = { Home: Module; Owner: string; Functions: Map<Local, Inner> }
type private Application = { Scope: Scope; Type: Type; Site: Site; Arguments: Code list }
type private Sources = {
    Imports: Imports
    Modules: Map<ModuleId, Module>
    Contents: Map<GlobalName, GlobalName>
    Arity: string -> int
}

let private isAlias form =
    match form with
    | Form.Global _
    | Form.External _
    | Form.Constructor _ -> true
    // every other form: only direct references can be replaced by their targets.
    | _ -> false

let private isReady (argument: Code) =
    match argument.Op with
    | Op.Local _
    | Op.Constant _
    | Op.Closure _ -> true
    // every other form: evaluation may run code and must precede an overapplied call.
    | _ -> false

let private applyRemaining application value =
    if application.Arguments.IsEmpty then
        value
    else
        code
            (after application.Arguments.Length application.Type)
            application.Site
            (Op.Apply(value, application.Arguments))

let private innerFunction (binding: Binding) method value = {
    Method = method
    Quantified = binding.Quantified
    Value = value
    Used = ref false
}

let private addNeededClosures (functions: (Binding * Inner) list) body =
    (functions, body)
    ||> List.foldBack (fun (binding, inner) rest ->
        match inner.Value with
        | Some local when inner.Used.Value ->
            let kind = binding.Body.Type
            let closure = code kind binding.Body.Site (Op.Closure(inner.Method, Map.empty))
            let parameter = { Local = local; Name = binding.Name; Type = kind }
            code rest.Type rest.Site (Op.Let(parameter, closure, rest))
        | Some _
        | None -> rest)

/// Owns discovery order: method ids, synthetic locals, wrapper names and deferred bodies.
type private Linker(sources: Sources) =
    let definitions = Dictionary<GlobalName, struct (Module * Definition)>()
    let typeDefinitions = Dictionary<GlobalName, TypeDefinition>()
    let schemes = Dictionary<string, struct (Module * Scheme)>()
    do
        for KeyValue(_, home) in sources.Modules do
            for definition in Definitions.ofModule home do
                definitions[definition.Name] <- struct (home, definition)
            for info in home.Types do
                typeDefinitions[info.Name] <- info
            for KeyValue(view, scheme) in home.Externals do
                schemes[view] <- struct (home, scheme)
        for KeyValue(name, method) in sources.Imports.Methods do
            definitions[name] <- struct (method.Home, method.Definition.Value)
            for KeyValue(view, scheme) in method.Home.Externals do
                schemes[view] <- struct (method.Home, scheme)
        for KeyValue(name, layout) in sources.Imports.Types do
            typeDefinitions[name] <- layout.Info

    let methods = ResizeArray<Method>()
    let pending = Queue<unit -> unit>()
    let mutable nextLocal = 0
    let newLocal () =
        nextLocal <- nextLocal - 1
        nextLocal
    let create (scope: Scope) name parameters result =
        let method = Method(methods.Count, scope.Home, name, scope.Owner, parameters, result)
        methods.Add method
        method
    let nameCounts = Dictionary<struct (ModuleId * string), int>()
    let innerName (scope: Scope) (name: string) =
        let full = $"{scope.Owner}.{name}"
        let key = struct (scope.Home.Id, full)
        let count =
            match nameCounts.TryGetValue key with
            | true, count -> count + 1
            | false, _ -> 1
        nameCounts[key] <- count
        if count = 1 then full else $"{full}.{count}"
    let targets = Dictionary<GlobalName, Target>()
    let externals = Dictionary<string, Method>()
    let constructors = Dictionary<GlobalName * int, Method>()

    member private this.Target(name) =
        match targets.TryGetValue name with
        | true, target -> target
        | false, _ ->
            let target =
                match Map.tryFind name sources.Imports.Methods with
                | Some method when isAlias method.Definition.Value.Body.Form -> Target.Same method.Definition.Value.Body
                | Some original ->
                    let scope = { Home = original.Home; Owner = original.Owner; Functions = Map.empty }
                    let method = create scope original.Name original.Parameters original.Result
                    method.Definition <- original.Definition
                    method.Keys <- original.Keys
                    method.Imported <- true
                    method.Body <- code original.Result 0 (Op.Constant Constant.Unit)
                    if method.IsValue then Target.Value method else Target.Method method
                | None ->
                    let struct (home, definition) = definitions[name]
                    let scope = { Home = home; Owner = name.Name; Functions = Map.empty }
                    let createBody parameters (body: Expr) =
                        let method = create scope name.Name parameters body.Type
                        method.Definition <- Some definition
                        pending.Enqueue(fun () -> method.Body <- this.Convert(scope, body))
                        method
                    match definition.Body.Form with
                    | Form.Lambda(parameters, body) -> Target.Method(createBody parameters body)
                    | form when isAlias form -> Target.Same definition.Body
                    | _ -> Target.Value(createBody [] definition.Body)
            targets[name] <- target
            target

    member private _.StageArguments(application: Application, takes, make) =
        // A call runs the body; all arguments, including the excess ones, must be evaluated before it.
        let items = application.Arguments
        let hasWaitingArguments = items |> List.skip takes |> List.exists (isReady >> not)
        let kept =
            items
            |> List.map (fun argument ->
                if not hasWaitingArguments || isReady argument then
                    None
                else
                    Some { Local = newLocal (); Name = "argument"; Type = argument.Type })
        let staged =
            List.map2
                (fun (argument: Code) kept ->
                    match kept with
                    | Some(parameter: Parameter) -> code argument.Type argument.Site (Op.Local parameter.Local)
                    | None -> argument)
                items
                kept
        let result =
            code (after items.Length application.Type) application.Site (Op.Apply(make staged, List.skip takes staged))
        (List.zip items kept, result)
        ||> List.foldBack (fun (argument, kept) rest ->
            match kept with
            | Some parameter -> code rest.Type rest.Site (Op.Let(parameter, argument, rest))
            | None -> rest)

    member private this.Call(application: Application, takes, operation, whole: unit -> Code) =
        let count = application.Arguments.Length
        if count < takes then
            applyRemaining application (whole ())
        else
            let make items = code (after takes application.Type) application.Site (operation (List.take takes items))
            if count = takes then make application.Arguments else this.StageArguments(application, takes, make)

    member private this.CallMethod(application, method: Method, given) =
        this.Call(
            application,
            method.Parameters.Length,
            (fun items -> Op.Call(method, given, items)),
            (fun () -> code application.Type application.Site (Op.Closure(method, given)))
        )

    member private this.Global(application: Application, name, types) =
        let struct (_, definition) = definitions[name]
        let given = given definition.Quantified types
        match this.Target name with
        | Target.Method method -> this.CallMethod(application, method, given)
        | Target.Value value ->
            applyRemaining application (code application.Type application.Site (Op.Value(value, given)))
        | Target.Same body ->
            let form =
                match body.Form with
                | Form.Global(name, types) -> Form.Global(name, List.map (substitute given) types)
                | Form.External(view, types) -> Form.External(view, List.map (substitute given) types)
                | Form.Constructor(constructor, types) ->
                    Form.Constructor(constructor, List.map (substitute given) types)
                | other -> other
            this.Use(application, form)

    member private _.ExternalWrapper(application: Application, view, takes, scheme: Scheme) =
        match externals.TryGetValue view with
        | true, method -> method
        | false, _ ->
            let parameters =
                arguments takes scheme.Body
                |> List.mapi (fun index kind -> { Local = newLocal (); Name = $"item{index}"; Type = kind })
            let scope = application.Scope
            let method = create scope (innerName scope view) parameters (after takes scheme.Body)
            let own = scheme.Variables |> List.map (fun variable -> Type.Variable variable.Id)
            let items =
                parameters
                |> List.map (fun parameter -> code parameter.Type application.Site (Op.Local parameter.Local))
            method.Body <- code method.Result application.Site (Op.External(view, own, items))
            externals[view] <- method
            method

    member private this.External(application: Application, view, types) =
        let takes = sources.Arity view
        let whole () =
            let struct (_, scheme) = schemes[view]
            let wrapper = this.ExternalWrapper(application, view, takes, scheme)
            code application.Type application.Site (Op.Closure(wrapper, given scheme.Variables types))
        this.Call(application, takes, (fun items -> Op.External(view, types, items)), whole)

    member private _.ConstructorWrapper(application: Application, constructor: Constructor, info: TypeDefinition) =
        let key = constructor.Type, constructor.Index
        match constructors.TryGetValue key with
        | true, method -> method
        | false, _ ->
            let parameters =
                info.Cases
                |> List.item constructor.Index
                |> snd
                |> List.mapi (fun index kind -> { Local = newLocal (); Name = $"item{index}"; Type = kind })
            let result =
                Type.Named(constructor.Type, info.Parameters |> List.map (fun variable -> Type.Variable variable.Id))
            let scope = application.Scope
            let method = create scope (innerName scope constructor.Name) parameters result
            let items =
                parameters
                |> List.map (fun parameter -> code parameter.Type application.Site (Op.Local parameter.Local))
            method.Body <- code result application.Site (Op.Case(constructor, items))
            constructors[key] <- method
            method

    member private this.Constructor(application: Application, constructor: Constructor, types) =
        let whole () =
            let info = typeDefinitions[constructor.Type]
            let wrapper = this.ConstructorWrapper(application, constructor, info)
            code application.Type application.Site (Op.Closure(wrapper, given info.Parameters types))
        this.Call(application, constructor.Arity, (fun items -> Op.Case(constructor, items)), whole)

    member private this.Use(application: Application, form) =
        match form with
        | Form.Global(name, types) -> this.Global(application, name, types)
        | Form.External(view, types) -> this.External(application, view, types)
        | Form.Constructor(constructor, types) -> this.Constructor(application, constructor, types)
        | Form.Local(local, types) ->
            match Map.tryFind local application.Scope.Functions with
            | Some inner ->
                match inner.Value with
                | Some value when application.Arguments.Length < inner.Method.Parameters.Length ->
                    inner.Used.Value <- true
                    applyRemaining application (code application.Type application.Site (Op.Local value))
                | Some _
                | None -> this.CallMethod(application, inner.Method, given inner.Quantified types)
            | None -> applyRemaining application (code application.Type application.Site (Op.Local local))
        // every other form: Use is only called for a direct name, never a computed expression.
        | _ -> invalidOp "only names are used this way"

    member private this.Convert(scope: Scope, expression: Expr) : Code =
        let convert = fun expression -> this.Convert(scope, expression)
        let make = code expression.Type expression.Site
        let useName (head: Expr) items =
            this.Use({ Scope = scope; Type = head.Type; Site = expression.Site; Arguments = items }, head.Form)
        match expression.Form with
        | Form.Global _
        | Form.External _
        | Form.Constructor _
        | Form.Local _ -> useName expression []
        | Form.Apply({ Form = Form.Global _ | Form.External _ | Form.Constructor _ | Form.Local _ } as head, items) ->
            useName head (List.map convert items)
        | Form.Apply(head, items) ->
            let head = convert head
            make (Op.Apply(head, List.map convert items))
        | Form.Constant constant -> make (Op.Constant constant)
        | Form.Tuple items -> make (Op.Tuple(List.map convert items))
        | Form.List items -> make (Op.List(List.map convert items))
        | Form.Record fields -> make (Op.Record(fields |> List.map (fun (name, value) -> name, convert value)))
        | Form.Update(target, fields) ->
            let target = convert target
            make (Op.Update(target, fields |> List.map (fun (name, value) -> name, convert value)))
        | Form.Part(target, step) -> make (Op.Part(convert target, step))
        | Form.Negate inner -> make (Op.Negate(convert inner))
        | Form.If(condition, whenTrue, whenFalse) ->
            let condition = convert condition
            let whenTrue = convert whenTrue
            make (Op.If(condition, whenTrue, convert whenFalse))
        | Form.Lambda(parameters, body) ->
            let method = create scope (innerName scope "function") parameters body.Type
            method.Body <- convert body
            make (Op.Closure(method, Map.empty))
        | Form.Match(subject, tree, branches) ->
            let subject = convert subject
            make (Op.Match(subject, tree, branches |> List.map (fun branch -> branch.Parameters, convert branch.Body)))
        | Form.Let(group, body) -> this.Bindings(scope, group, body)

    member private _.BindingMethod(scope, binding: Binding) =
        match binding.Body.Form with
        | Form.Lambda(parameters, body) -> create scope (innerName scope binding.Name) parameters body.Type, body
        | _ -> create scope (innerName scope binding.Name) [] binding.Body.Type, binding.Body

    member private _.Outside(binding: Binding, method) =
        innerFunction binding method (if binding.Quantified.IsEmpty then Some(newLocal ()) else None)

    member private this.RecursiveBindings(scope: Scope, group: Group, body) =
        let methods = group.Bindings |> List.map (fun binding -> binding, this.BindingMethod(scope, binding))
        let within =
            (scope.Functions, methods)
            ||> List.fold (fun functions (binding, (method, _)) ->
                functions.Add(binding.Local, innerFunction binding method None))
        for _, (method, body) in methods do
            method.Body <- this.Convert({ scope with Functions = within }, body)
        let outer = methods |> List.map (fun (binding, (method, _)) -> binding, this.Outside(binding, method))
        let functions =
            (scope.Functions, outer)
            ||> List.fold (fun functions (binding, inner) -> functions.Add(binding.Local, inner))
        addNeededClosures outer (this.Convert({ scope with Functions = functions }, body))

    member private this.SequentialBindings(scope: Scope, bindings: Binding list, body) : Code =
        match bindings with
        | [] -> this.Convert(scope, body)
        | binding :: rest ->
            match binding.Body.Form with
            | Form.Lambda _ ->
                let method, methodBody = this.BindingMethod(scope, binding)
                method.Body <- this.Convert(scope, methodBody)
                let inner = this.Outside(binding, method)
                let scope = { scope with Functions = scope.Functions.Add(binding.Local, inner) }
                addNeededClosures [ binding, inner ] (this.SequentialBindings(scope, rest, body))
            | _ when not binding.Quantified.IsEmpty ->
                let method, methodBody = this.BindingMethod(scope, binding)
                method.Body <- this.Convert(scope, methodBody)
                let inner = innerFunction binding method None
                this.SequentialBindings(
                    { scope with Functions = scope.Functions.Add(binding.Local, inner) },
                    rest,
                    body
                )
            | _ ->
                let value = this.Convert(scope, binding.Body)
                let rest = this.SequentialBindings(scope, rest, body)
                let parameter = { Local = binding.Local; Name = binding.Name; Type = binding.Body.Type }
                code rest.Type rest.Site (Op.Let(parameter, value, rest))

    member private this.Bindings(scope, group: Group, body) =
        if group.Recursive then
            this.RecursiveBindings(scope, group, body)
        else
            this.SequentialBindings(scope, group.Bindings, body)

    /// Roots and collection listings need a method even when the definition only names another value.
    member private this.MethodFor(name) =
        match this.Target name with
        | Target.Method method
        | Target.Value method -> method
        | Target.Same body ->
            let struct (home, definition) = definitions[name]
            let takes = if body.Type.IsFunction then 1 else 0
            let parameters =
                arguments takes body.Type |> List.map (fun kind -> { Local = newLocal (); Name = "item"; Type = kind })
            let scope = { Home = home; Owner = name.Name; Functions = Map.empty }
            let method = create scope name.Name parameters (after takes body.Type)
            method.Definition <- Some definition
            let items =
                parameters |> List.map (fun parameter -> code parameter.Type body.Site (Op.Local parameter.Local))
            method.Body <- this.Use({ Scope = scope; Type = body.Type; Site = body.Site; Arguments = items }, body.Form)
            targets[name] <- if takes = 0 then Target.Value method else Target.Method method
            method

    member this.Build(roots) =
        for root in roots do
            this.MethodFor root |> ignore
        let contents =
            sources.Contents
            |> Map.filter (fun kind listed -> typeDefinitions.ContainsKey kind && definitions.ContainsKey listed)
            |> Map.map (fun _ listed -> this.MethodFor listed)
        while pending.Count > 0 do
            pending.Dequeue () ()
        methods, typeDefinitions, contents

let private propagate (callers: ResizeArray<struct (Method * Given)> array) methods step =
    let waiting = Queue<Method>(methods: seq<Method>)
    while waiting.Count > 0 do
        let called = waiting.Dequeue()
        for struct (caller, given) in callers[called.Id] do
            if step called caller given then waiting.Enqueue caller

let private findCaptures (methods: ResizeArray<Method>) =
    let bound = Dictionary<int, HashSet<Local>>()
    let parameters = Dictionary<struct (ModuleId * Local), Parameter>()
    let captures = Array.init methods.Count (fun _ -> HashSet<Local>())
    let callers = Array.init methods.Count (fun _ -> ResizeArray<struct (Method * Given)>())
    for method in methods do
        let own = HashSet<Local>()
        bound[method.Id] <- own
        let bind (parameter: Parameter) =
            own.Add parameter.Local |> ignore
            parameters[struct (method.Home.Id, parameter.Local)] <- parameter
        List.iter bind method.Parameters
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Let(parameter, _, _) -> bind parameter
            | Op.Match(_, _, branches) ->
                for parameters, _ in branches do
                    List.iter bind parameters
            | Op.Call(called, given, _)
            | Op.Closure(called, given)
            | Op.Value(called, given) -> callers[called.Id].Add(struct (method, given))
            // every other form: it binds no locals and refers to no method.
            | _ -> ())
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Local local when not (own.Contains local) -> captures[method.Id].Add local |> ignore
            // every other form: only free local references become captures.
            | _ -> ())
    propagate callers methods (fun called caller _ ->
        let mutable hasChanged = false
        for local in captures[called.Id] do
            if not (bound[caller.Id].Contains local) && captures[caller.Id].Add local then hasChanged <- true
        hasChanged)
    for method in methods do
        method.Captures <-
            captures[method.Id]
            |> Seq.sort
            |> Seq.map (fun local -> parameters[struct (method.Home.Id, local)])
            |> List.ofSeq
        if method.Definition.IsSome && not method.Captures.IsEmpty then
            invalidOp $"{method.Name} uses something from outside itself"
    callers

/// Open-record remainders are inferred from use, including use through other custom types.
type private TypeKeys(definitions: Dictionary<GlobalName, TypeDefinition>) =
    let remainders = Dictionary<GlobalName, HashSet<int>>()
    let layouts = Dictionary<GlobalName, TypeLayout>()
    let mutable hasNewRemainders = false

    member private this.LearnRemainders(found: HashSet<int>, kind) =
        match kind with
        | Type.Variable _
        | Type.Unit
        | Type.Poison _ -> ()
        | Type.Function(argument, result) ->
            this.LearnRemainders(found, argument)
            this.LearnRemainders(found, result)
        | Type.Tuple items -> List.iter (fun kind -> this.LearnRemainders(found, kind)) items
        | Type.Record(fields, tail) ->
            if tail.IsSome && found.Add tail.Value then hasNewRemainders <- true
            for KeyValue(_, kind) in fields do
                this.LearnRemainders(found, kind)
        | Type.Named(name, items) ->
            List.iter (fun kind -> this.LearnRemainders(found, kind)) items
            match definitions.TryGetValue name with
            | true, definition ->
                for variable, kind in List.zip definition.Parameters items do
                    match kind with
                    | Type.Variable id when remainders[name].Contains variable.Id ->
                        if found.Add id then hasNewRemainders <- true
                    // every other form: only a variable can stand for a record remainder.
                    | _ -> ()
            | false, _ -> ()

    member private _.IsOpen(name) =
        match remainders.TryGetValue name with
        | true, found -> found.Count > 0
        | false, _ -> false

    member this.Collect(found: ResizeArray<Type>, seen: HashSet<Type>, kind) =
        let collect kind = this.Collect(found, seen, kind)
        if seen.Add kind then
            match kind with
            | Type.Variable _ -> found.Add kind
            | Type.Named(_, [])
            | Type.Unit
            | Type.Poison _ -> ()
            | Type.Named(name, items) ->
                match layouts.TryGetValue name with
                | true, layout when this.IsOpen name ->
                    let given = given layout.Info.Parameters items
                    for key in layout.Keys do
                        collect (substitute given key)
                | _ -> List.iter collect items
            | Type.Function(argument, result) ->
                collect argument
                collect result
            | Type.Tuple items -> List.iter collect items
            | Type.Record(fields, tail) ->
                if tail.IsSome then found.Add kind
                for KeyValue(_, kind) in fields do
                    collect kind

    member private this.ExpandLayouts() =
        let openDefinitions = definitions.Values |> Seq.filter (fun info -> this.IsOpen info.Name) |> List.ofSeq
        let mutable hasChanged = true
        while hasChanged do
            hasChanged <- false
            for info in openDefinitions do
                let found = ResizeArray<Type>()
                let seen = HashSet<Type>()
                let collect kind = this.Collect(found, seen, kind)
                for key in layouts[info.Name].Keys do
                    collect key
                for _, kinds in info.Cases do
                    List.iter collect kinds
                if found.Count > layouts[info.Name].Keys.Length then
                    layouts[info.Name] <- { Info = info; Keys = List.ofSeq found }
                    hasChanged <- true

    member this.Build() =
        for name in definitions.Keys do
            remainders[name] <- HashSet()
        hasNewRemainders <- true
        while hasNewRemainders do
            hasNewRemainders <- false
            for info in definitions.Values do
                for _, kinds in info.Cases do
                    List.iter (fun kind -> this.LearnRemainders(remainders[info.Name], kind)) kinds
        for KeyValue(name, info) in definitions do
            layouts[name] <- {
                Info = info
                Keys =
                    info.Parameters
                    |> List.filter (fun variable -> not (remainders[name].Contains variable.Id))
                    |> List.map (fun variable -> Type.Variable variable.Id)
            }
        this.ExpandLayouts()
        layouts

let private assignMethodKeys (methods: ResizeArray<Method>) callers (types: TypeKeys) =
    let keys = Array.init methods.Count (fun _ -> struct (ResizeArray<Type>(), HashSet<Type>()))
    for method in methods do
        let struct (found, seen) = keys[method.Id]
        let collect kind = types.Collect(found, seen, kind)
        if method.Imported then List.iter collect method.Keys
        for parameter in method.Captures @ method.Parameters do
            collect parameter.Type
        collect method.Result
        method.Body
        |> iterate (fun code ->
            collect code.Type
            match code.Op with
            | Op.External(_, types, _) -> List.iter collect types
            | Op.Match(_, _, branches) ->
                for parameters, _ in branches do
                    for parameter in parameters do
                        collect parameter.Type
            // every other form: its own result type already covers its generic requirements.
            | _ -> ())
    propagate callers methods (fun called caller given ->
        let struct (needed, _) = keys[called.Id]
        let struct (found, seen) = keys[caller.Id]
        let before = found.Count
        for key in List.ofSeq needed do
            types.Collect(found, seen, substitute given key)
        found.Count > before)
    for method in methods do
        let struct (found, _) = keys[method.Id]
        method.Keys <- List.ofSeq found

let rec private restartTailCalls (method: Method) code =
    let restart = restartTailCalls method
    let operation =
        match code.Op with
        | Op.Call(called, given, items) when
            called.Id = method.Id
            && not items.IsEmpty
            && method.Keys |> List.forall (fun key -> substitute given key = key)
            ->
            Op.Again items
        | Op.If(condition, whenTrue, whenFalse) -> Op.If(condition, restart whenTrue, restart whenFalse)
        | Op.Let(parameter, value, body) -> Op.Let(parameter, value, restart body)
        | Op.Match(subject, tree, branches) ->
            Op.Match(subject, tree, branches |> List.map (fun (parameters, body) -> parameters, restart body))
        // every other form: it is not a tail call or a branch with a tail position.
        | other -> other
    { code with Op = operation }

let private recursiveGroups (methods: ResizeArray<Method>) (edges: HashSet<int> array) =
    Graph.components methods.Count (fun id -> List.ofSeq edges[id])
    |> List.map (fun group ->
        group,
        (match group with
         | [ only ] -> edges[only].Contains only
         | _ -> true))

let private orderValues (methods: ResizeArray<Method>) =
    let calls = Array.init methods.Count (fun _ -> HashSet<int>())
    let uses = Array.init methods.Count (fun _ -> HashSet<int>())
    for method in methods do
        method.Body
        |> iterate (fun code ->
            match code.Op with
            | Op.Call(called, _, _)
            | Op.Value(called, _) ->
                calls[method.Id].Add called.Id |> ignore
                uses[method.Id].Add called.Id |> ignore
            | Op.Closure(called, _) -> uses[method.Id].Add called.Id |> ignore
            // Anything can be behind a function value, this method included.
            | Op.Apply _ -> method.Guarded <- true
            | Op.External(_, _, items) ->
                if items |> List.exists (fun argument -> argument.Type.IsFunction) then method.Guarded <- true
            // every other form: it neither invokes nor refers to a method.
            | _ -> ())
    for group, isRecursive in recursiveGroups methods calls do
        if isRecursive then
            for id in group do
                methods[id].Guarded <- true
    [
        for group, isRecursive in recursiveGroups methods uses do
            for id in group do
                let method = methods[id]
                if method.Definition.IsSome && method.IsValue then
                    method.Delayed <- isRecursive
                    if method.Keys.IsEmpty then method
    ]

let linked imports modules contents arity roots : Program =
    let sources = { Imports = imports; Modules = modules; Contents = contents; Arity = arity }
    let methods, definitions, contents = Linker(sources).Build roots
    let callers = findCaptures methods
    let typeKeys = TypeKeys definitions
    let layouts = typeKeys.Build()
    assignMethodKeys methods callers typeKeys
    for method in methods do
        method.Body <- restartTailCalls method method.Body
    let values = orderValues methods
    { Methods = List.ofSeq methods; Values = values; Types = layouts; Contents = contents }

let build modules contents arity roots = linked { Methods = Map.empty; Types = Map.empty } modules contents arity roots
