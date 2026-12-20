/// Checks that core makes sense on its own: every name bound, every type right, every part of a value proved to be there.
/// A problem here is a mistake in the compiler, never in the program.
module Termacy.Elm.Compiler.Core.CoreCheck

open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

type Problem =
    { Path: string
      Range: SourceRange option
      Message: string }

type private Scope =
    {
        Locals: Map<Local, TypeVariable list * Type>
        Types: Map<int, TypeVariable>
        /// Definitions of this module that the place being checked may use.
        Globals: Map<string, TypeVariable list * Type>
    }

let run (interfaces: Map<ModuleId, Interface>) (item: Module) : Problem list =
    let problems = ResizeArray<Problem>()
    let site = ref -1

    let say message =
        let range =
            if site.Value >= 0 && site.Value < item.Sites.Length then
                Some item.Sites[site.Value]
            else
                None

        problems.Add
            { Path = item.Path
              Range = range
              Message = message }

    let text kind = sprintf "%A" kind

    let same what expected actual =
        if expected <> actual then
            say $"{what}: expected {text expected}; found {text actual}"

    let bound = System.Collections.Generic.HashSet<Local>()

    let bind local quantified kind scope =
        if not (bound.Add local) then
            say $"local {local} is bound twice"

        { scope with
            Locals = scope.Locals.Add(local, (quantified, kind)) }

    let quantify (variables: TypeVariable list) scope =
        (scope, variables)
        ||> List.fold (fun scope variable ->
            if scope.Types.ContainsKey variable.Id then
                say $"type variable {variable.Id} is bound twice"

            { scope with
                Types = scope.Types.Add(variable.Id, variable) })

    let rec wellFormed scope kind =
        for id in Types.mentioned kind do
            if not (scope.Types.ContainsKey id) then
                say $"type variable {id} is not in scope"

        match kind with
        | Type.Poison _ -> say "a type is unknown"
        | Type.Named(_, items)
        | Type.Tuple items -> List.iter (wellFormed scope) items
        | Type.Function(argument, result) ->
            wellFormed scope argument
            wellFormed scope result
        | Type.Record(fields, tail) ->
            for KeyValue(_, item) in fields do
                wellFormed scope item

            match tail with
            | Some id when
                (match Map.tryFind id scope.Types with
                 | Some variable -> not variable.RecordOnly
                 | None -> false)
                ->
                say "a record's remainder is not a record"
            | _ -> ()
        | Type.Variable _
        | Type.Unit -> ()

    let rec satisfies scope (variable: TypeVariable) kind =
        let shape =
            not variable.RecordOnly
            || (match kind with
                | Type.Record _ -> true
                | Type.Variable id -> scope.Types[id].RecordOnly
                | _ -> false)

        let inner constraint' =
            { variable with
                Constraint = constraint'
                RecordOnly = false }

        shape
        && (match variable.Constraint, kind with
            | Constraint.Any, _ -> true
            | wanted, Type.Variable id ->
                let has = scope.Types[id].Constraint

                has = wanted
                || (wanted = Constraint.Comparable
                    && (has = Constraint.Number || has = Constraint.CompAppend))
                || (wanted = Constraint.Appendable && has = Constraint.CompAppend)
            | wanted, Type.Named(name, items) ->
                match TypeText.primitive name, wanted, items with
                | Some(Primitive.Int | Primitive.Float), (Constraint.Number | Constraint.Comparable), _ -> true
                | Some Primitive.Char, Constraint.Comparable, _ -> true
                | Some Primitive.String, (Constraint.Comparable | Constraint.Appendable | Constraint.CompAppend), _ ->
                    true
                | Some Primitive.List, Constraint.Appendable, _ -> true
                | Some Primitive.List, (Constraint.Comparable | Constraint.CompAppend), [ item ] ->
                    satisfies scope (inner Constraint.Comparable) item
                | _ -> false
            | Constraint.Comparable, Type.Tuple items -> items |> List.forall (satisfies scope variable)
            | _ -> false)

    /// The type of a definition used at these types.
    let used scope what (variables: TypeVariable list, kind) (types: Type list) =
        List.iter (wellFormed scope) types

        if variables.Length <> types.Length then
            say $"{what} has {variables.Length} type variables and is given {types.Length} types"
            None
        else
            for variable, kind in List.zip variables types do
                if
                    Types.mentioned kind |> Set.forall scope.Types.ContainsKey
                    && not (satisfies scope variable kind)
                then
                    say $"{what}: {text kind} is not {variable.Constraint}"

            Some(Types.instantiate variables types kind)

    let local =
        Map.ofList
            [ for definition in item.Types -> definition.Name, (definition.Parameters, definition.Cases |> List.map snd) ]

    let arguments (constructor: Constructor) types =
        let found =
            match Map.tryFind constructor.Type local with
            | Some found -> Some found
            | None ->
                match
                    Map.tryFind constructor.Type.Module interfaces
                    |> Option.bind (fun contract -> Map.tryFind constructor.Type.Name contract.Types)
                with
                | Some({ Shape = TypeShape.Union cases } as info) ->
                    Some(info.Parameters, cases |> List.map _.Arguments)
                | _ -> None

        match found with
        | Some(parameters, cases) when
            constructor.Index < cases.Length
            && cases[constructor.Index].Length = constructor.Arity
            && parameters.Length = List.length types
            ->
            Some(cases[constructor.Index] |> List.map (Types.instantiate parameters types))
        | _ ->
            say $"{constructor} is not a constructor of its type"
            None

    let isPrimitive kind expected =
        match kind with
        | Type.Named(name, []) -> TypeText.primitive name = Some expected
        | _ -> false

    let part subject step =
        match step, subject with
        | Step.Item index, Type.Tuple items when index < items.Length -> Some items[index]
        | Step.Head, Type.Named(name, [ item ]) when TypeText.primitive name = Some Primitive.List -> Some item
        | Step.Tail, Type.Named(name, [ _ ]) when TypeText.primitive name = Some Primitive.List -> Some subject
        | Step.Argument(constructor, index), Type.Named(name, types) when name = constructor.Type ->
            arguments constructor types |> Option.bind (List.tryItem index)
        | Step.Label name, Type.Record(fields, _) -> Map.tryFind name fields
        | _ -> None

    let isOnlyCase (constructor: Constructor) =
        match Map.tryFind constructor.Type local with
        | Some(_, cases) -> cases.Length = 1
        | None ->
            match
                Map.tryFind constructor.Type.Module interfaces
                |> Option.bind (fun contract -> Map.tryFind constructor.Type.Name contract.Types)
            with
            | Some { Shape = TypeShape.Union cases } -> cases.Length = 1
            | _ -> false

    let constant kind value =
        let fits =
            match value, kind with
            | Constant.Number number, Type.Variable _ -> number.IsInteger
            | Constant.Number number, _ ->
                isPrimitive kind Primitive.Float
                || (number.IsInteger && isPrimitive kind Primitive.Int)
            | Constant.Bool _, _ -> isPrimitive kind Primitive.Bool
            | Constant.Char _, _ -> isPrimitive kind Primitive.Char
            | Constant.String _, _ -> isPrimitive kind Primitive.String
            | Constant.Unit, _ -> kind = Type.Unit

        if not fits then
            say $"{value} is not a {text kind}"

    /// The type of a place, if the tests above it prove that it exists.
    let rec place subject (proved: Map<Place, Test>) at =
        match at with
        | Place.Subject -> Some subject
        | Place.Part(inner, step, kind) ->
            let proof = Map.tryFind inner proved

            let exists =
                match step with
                | Step.Item _
                | Step.Label _ -> true
                | Step.Head
                | Step.Tail -> proof = Some Test.Cons
                | Step.Argument(constructor, _) -> proof = Some(Test.Case constructor) || isOnlyCase constructor

            if not exists then
                say $"{step} is read before a test shows that it is there"

            match place subject proved inner |> Option.bind (fun outer -> part outer step) with
            | Some found ->
                same "a place" found kind
                Some kind
            | None ->
                say $"{step} is not part of its value"
                None

    let rec expression scope (expr: Expr) : unit =
        site.Value <- expr.Site
        wellFormed scope expr.Type

        let here found =
            match found with
            | Some found ->
                site.Value <- expr.Site
                same "a use" found expr.Type
            | None -> ()

        let inner kind (item: Expr) =
            expression scope item
            site.Value <- item.Site
            same "an inner expression" kind item.Type

        match expr.Form with
        | Form.Constant value -> constant expr.Type value
        | Form.Local(id, types) ->
            match Map.tryFind id scope.Locals with
            | Some found -> here (used scope $"local {id}" found types)
            | None -> say $"local {id} is not in scope"
        | Form.Global(name, types) ->
            let found =
                if name.Module = item.Id then
                    Map.tryFind name.Name scope.Globals
                else
                    // An operator can stand for a function that its module does not export by name.
                    Map.tryFind name.Module interfaces
                    |> Option.bind (fun contract ->
                        match Map.tryFind name.Name contract.Values with
                        | Some info -> Some info
                        | None ->
                            contract.Operators
                            |> Map.tryPick (fun _ operator ->
                                if operator.Function.Name = name then
                                    Some operator.Function
                                else
                                    None))
                    |> Option.map (fun info -> info.Scheme.Variables, info.Scheme.Body)

            match found with
            | Some found -> here (used scope name.Name found types)
            | None -> say $"{name.Name} is not visible here"
        | Form.External(view, types) ->
            match Map.tryFind view item.Externals with
            | Some scheme -> here (used scope view (scheme.Variables, scheme.Body) types)
            | None -> say $"{view} is not listed as external"
        | Form.Constructor(constructor, types) ->
            match arguments constructor types with
            | Some arguments ->
                here (
                    Some(
                        List.foldBack
                            (fun argument result -> Type.Function(argument, result))
                            arguments
                            (Type.Named(constructor.Type, types))
                    )
                )
            | None -> ()
        | Form.Tuple items ->
            for item in items do
                expression scope item

            here (Some(Type.Tuple(items |> List.map _.Type)))
        | Form.List items ->
            match expr.Type with
            | Type.Named(name, [ kind ]) when TypeText.primitive name = Some Primitive.List ->
                List.iter (inner kind) items
            | _ -> say "a list has another type"
        | Form.Record fields ->
            for _, item in fields do
                expression scope item

            here (Some(Type.Record(fields |> List.map (fun (name, item) -> name, item.Type) |> Map.ofList, None)))

            if (fields |> List.distinctBy fst).Length <> fields.Length then
                say "a record has a field twice"
        | Form.Update(target, fields) ->
            inner expr.Type target

            match expr.Type with
            | Type.Record(known, _) ->
                for name, value in fields do
                    match Map.tryFind name known with
                    | Some kind -> inner kind value
                    | None -> say $"the record has no field '{name}'"
            | _ -> say "an update of something that is no record"
        | Form.Part(target, step) ->
            expression scope target
            site.Value <- expr.Site

            match step with
            | Step.Head
            | Step.Tail -> say "a list may be empty here"
            | Step.Argument(constructor, _) when not (isOnlyCase constructor) ->
                say $"{constructor.Name} is not the only constructor"
            | _ -> ()

            match part target.Type step with
            | Some found -> here (Some found)
            | None -> say $"{step} is not part of {text target.Type}"
        | Form.Lambda(parameters, body) ->
            if parameters.IsEmpty then
                say "a function without parameters"

            let inside =
                (scope, parameters)
                ||> List.fold (fun scope parameter ->
                    wellFormed scope parameter.Type
                    bind parameter.Local [] parameter.Type scope)

            expression inside body

            here (
                Some(
                    List.foldBack
                        (fun (parameter: Parameter) result -> Type.Function(parameter.Type, result))
                        parameters
                        body.Type
                )
            )
        | Form.Apply(head, items) ->
            expression scope head

            let result =
                (head.Type, items)
                ||> List.fold (fun kind item ->
                    match kind with
                    | Type.Function(argument, rest) ->
                        inner argument item
                        rest
                    | _ ->
                        say "something that is no function is applied"
                        kind)

            here (Some result)
        | Form.Negate item ->
            inner expr.Type item

            if
                not (
                    match expr.Type with
                    | Type.Variable id -> scope.Types[id].Constraint = Constraint.Number
                    | kind -> isPrimitive kind Primitive.Int || isPrimitive kind Primitive.Float
                )
            then
                say "only numbers can be negated"
        | Form.If(condition, yes, no) ->
            expression scope condition
            constant condition.Type (Constant.Bool true)
            inner expr.Type yes
            inner expr.Type no
        | Form.Let(group, body) ->
            let names scope =
                (scope, group.Bindings)
                ||> List.fold (fun scope binding -> bind binding.Local binding.Quantified binding.Body.Type scope)

            let after = names scope

            for binding in group.Bindings do
                if group.Recursive && not binding.Body.Form.IsLambda then
                    say "a local value refers to itself"

                expression (quantify binding.Quantified (if group.Recursive then after else scope)) binding.Body

            expression after body
            here (Some body.Type)
        | Form.Match(subject, tree, branches) ->
            expression scope subject
            let reached = Array.create branches.Length false

            let rec walk (proved: Map<Place, Test>) tree =
                match tree with
                | Tree.Leaf(index, places) ->
                    if index < 0 || index >= branches.Length then
                        say $"there is no branch {index}"
                    else
                        reached[index] <- true
                        let found = places |> List.map (place subject.Type proved)

                        same
                            "a branch's parameters"
                            (branches[index].Parameters |> List.map (fun parameter -> Some parameter.Type))
                            found
                | Tree.Switch(at, cases, otherwise) ->
                    if proved.ContainsKey at then
                        say "a place is tested twice"

                    let kind = place subject.Type proved at

                    if cases.IsEmpty then
                        say "a switch without tests"

                    if (cases |> List.distinctBy fst).Length <> cases.Length then
                        say "a test is repeated"

                    for test, rest in cases do
                        match test, kind with
                        | Test.Case constructor, Some(Type.Named(name, types)) when name = constructor.Type ->
                            arguments constructor types |> ignore
                        | (Test.Nil | Test.Cons), Some(Type.Named(name, _)) when
                            TypeText.primitive name = Some Primitive.List
                            ->
                            ()
                        | Test.Constant value, Some kind -> constant kind value
                        | _ -> say $"{test} does not apply to its value"

                        walk (proved.Add(at, test)) rest

                    Option.iter (walk proved) otherwise

            walk Map.empty tree

            branches
            |> List.iteri (fun index branch ->
                if not reached[index] then
                    say $"branch {index} is never reached"

                let inside =
                    (scope, branch.Parameters)
                    ||> List.fold (fun scope parameter -> bind parameter.Local [] parameter.Type scope)

                expression inside branch.Body
                site.Value <- branch.Body.Site
                same "a branch" expr.Type branch.Body.Type)

    Deep.run (fun () ->
        let all =
            [ for definition in Definitions.ofModule item ->
                  definition.Name.Name, (definition.Quantified, definition.Body.Type) ]
            |> Map.ofList

        let scope =
            { Locals = Map.empty
              Types = Map.empty
              Globals = all }

        for definition in Definitions.ofModule item do
            let before = problems.Count
            expression (quantify definition.Quantified scope) definition.Body

            for index in before .. problems.Count - 1 do
                problems[index] <-
                    { problems[index] with
                        Message = $"{definition.Name.Name}: {problems[index].Message}" }

        for name in item.Exports do
            match
                Map.tryFind item.Id interfaces
                |> Option.bind (fun contract -> Map.tryFind name contract.Values)
            with
            | Some { Kind = ValueKind.Definition
                     Scheme = scheme } ->
                match Map.tryFind name all with
                | Some(variables, kind) when variables.Length = scheme.Variables.Length ->
                    same
                        $"the exported {name}"
                        (Types.instantiate
                            scheme.Variables
                            (variables |> List.map (fun variable -> Type.Variable variable.Id))
                            scheme.Body)
                        kind
                | _ -> say $"{name} is exported but not defined as promised"
            | _ -> ()

        List.ofSeq problems)
