/// Turns written types into checked ones, and type declarations into what the rest of the module may use.
module internal Termacy.Elm.Compiler.Checking.ResolveTypes

open System
open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

/// Records one error and returns its ID: code, range, expected, found, related places.
type Report = string -> SourceRange -> string -> string -> Related list -> DiagnosticId

type Declared =
    {
        Types: Map<GlobalName, TypeInfo>
        /// Constructors of unions and of closed record aliases.
        Constructors: Map<string, ValueInfo * Identifier>
        Annotation: Located<TypeSyntax> -> Scheme * DiagnosticId list
    }

let private constraintOf (name: string) =
    let starts (prefix: string) =
        name.StartsWith(prefix, StringComparison.Ordinal)

    if starts "number" then Constraint.Number
    elif starts "comparable" then Constraint.Comparable
    elif starts "appendable" then Constraint.Appendable
    elif starts "compappend" then Constraint.CompAppend
    else Constraint.Any

let firstBinding path (name: Identifier) =
    { Path = path
      Range = name.Range
      Message = $"First binding of '{name.Value}'."
      Origin = None }

let rec poisonOf kind =
    match kind with
    | Type.Poison ids -> ids
    | Type.Named(_, items)
    | Type.Tuple items -> List.collect poisonOf items
    | Type.Function(argument, result) -> poisonOf argument @ poisonOf result
    | Type.Record(fields, _) -> fields |> Map.toList |> List.collect (snd >> poisonOf)
    | Type.Variable _
    | Type.Unit -> []

/// Variables in the order a reader meets them, each with whether it is ever the rest of a record.
let private used body =
    let order = ResizeArray<int>()
    let rests = HashSet<int>()

    let meet id =
        if not (order.Contains id) then
            order.Add id

    let rec go kind =
        match kind with
        | Type.Variable id -> meet id
        | Type.Named(_, items)
        | Type.Tuple items -> List.iter go items
        | Type.Function(argument, result) ->
            go argument
            go result
        | Type.Record(fields, tail) ->
            tail
            |> Option.iter (fun id ->
                meet id
                rests.Add id |> ignore)

            for KeyValue(_, item) in fields do
                go item
        | Type.Unit
        | Type.Poison _ -> ()

    go body
    List.ofSeq order, rests

/// Quantifies a body over the variables it mentions.
let close (variables: TypeVariable list) body =
    let order, rests = used body

    let known =
        variables |> List.map (fun variable -> variable.Id, variable) |> Map.ofList

    { Variables =
        order
        |> List.choose (fun id ->
            Map.tryFind id known
            |> Option.map (fun variable ->
                { variable with
                    RecordOnly = variable.RecordOnly || rests.Contains id }))
      Body = body }

let declare
    (source: SourceFile)
    (tree: Module)
    (report: Report)
    (imported: QualifiedName -> Result<TypeInfo, DiagnosticId list>)
    (mention: QualifiedName -> OriginKey -> unit)
    : Declared =
    let own name = { Module = source.Id; Name = name }

    let duplicate expected (name: Identifier) first =
        report "R004" name.Range expected $"duplicate '{name.Value}'" [ firstBinding source.Path first ]

    let declarations = Dictionary<string, Identifier * Identifier list * Declaration>()

    for declaration in tree.Declarations do
        match declaration.Value with
        | TypeAlias(name, parameters, _)
        | CustomType(name, parameters, _) ->
            match declarations.TryGetValue name.Value with
            | true, (first, _, _) -> duplicate "unique type name" name first |> ignore
            | _ -> declarations[name.Value] <- (name, parameters, declaration.Value)
        | _ -> ()

    let finished = Dictionary<string, TypeInfo>()
    let constructors = Dictionary<string, ValueInfo * Identifier>()

    let addConstructor (name: Identifier) information =
        match constructors.TryGetValue name.Value with
        | true, (_, first) -> duplicate "unique constructor name" name first |> ignore
        | _ -> constructors[name.Value] <- (information, name)

    let plural count word =
        if count = 1 then $"1 {word}" else $"{count} {word}s"

    let substitute range (arguments: Map<int, Type>) body =
        let rec go kind =
            match kind with
            | Type.Variable id -> Map.tryFind id arguments |> Option.defaultValue kind
            | Type.Named(name, items) -> Type.Named(name, List.map go items)
            | Type.Function(argument, result) -> Type.Function(go argument, go result)
            | Type.Tuple items -> Type.Tuple(List.map go items)
            | Type.Record(fields, tail) ->
                let fields = Map.map (fun _ item -> go item) fields

                match tail |> Option.bind (fun id -> Map.tryFind id arguments) with
                | None -> Type.Record(fields, tail)
                | Some(Type.Variable id) -> Type.Record(fields, Some id)
                // A field written in the alias hides one of the same name in what it extends.
                | Some(Type.Record(inner, rest)) ->
                    Type.Record(Map.fold (fun all name item -> Map.add name item all) inner fields, rest)
                | Some(Type.Poison ids) -> Type.Poison ids
                | Some other ->
                    let variables =
                        fst (used other)
                        |> List.map (fun id ->
                            id,
                            { Id = id
                              Constraint = Constraint.Any
                              RecordOnly = false })

                    Type.Poison [ report "T001" range "record type" (TypeText.mono (Map.ofList variables) other) [] ]
            | Type.Unit
            | Type.Poison _ -> kind

        go body

    /// `expanding` lists the aliases being opened, outermost last. Entering a custom type ends the list, because a value of
    /// that type is needed before its contents are.
    let rec elaborate expanding (variable: Identifier -> Type) (written: Located<TypeSyntax>) : Type =
        let again = elaborate expanding variable

        let apply (head: Located<TypeSyntax>) arguments =
            let arguments = arguments |> List.map again

            let wrongCount expected =
                Type.Poison
                    [ report
                          "R005"
                          written.Range
                          (plural expected "type argument")
                          (plural arguments.Length "type argument")
                          [] ]

            match head.Value with
            | TypeName name ->
                let information =
                    match name.Value with
                    | [ text ] when declarations.ContainsKey text ->
                        mention name (OriginKey.Type(own text))
                        information expanding text
                    | _ -> imported name

                match information with
                | Error ids -> Type.Poison ids
                | Ok info when info.Parameters.Length <> arguments.Length -> wrongCount info.Parameters.Length
                | Ok { Shape = TypeShape.Alias body
                       Parameters = parameters } ->
                    substitute written.Range (Map.ofList (List.zip (parameters |> List.map _.Id) arguments)) body
                | Ok info -> Type.Named(info.Name, arguments)
            | TypeVariable name when arguments.IsEmpty -> variable name
            | _ -> wrongCount 0

        match written.Value with
        | TypeName _
        | TypeVariable _ -> apply written []
        | TypeApplication(head, arguments) -> apply head arguments
        | FunctionType(argument, result) ->
            let argument = again argument
            Type.Function(argument, again result)
        | UnitType -> Type.Unit
        | TupleType items when items.Length > 3 ->
            items |> List.iter (again >> ignore)
            Type.Poison [ report "R014" written.Range "2 or 3 tuple items" $"{items.Length} tuple items" [] ]
        | TupleType items -> Type.Tuple(items |> List.map again)
        | RecordType(tail, fields) ->
            let seen = Dictionary<string, Identifier>()
            let problems = ResizeArray<DiagnosticId>()

            let elaborated =
                [ for field in fields do
                      let name = field.Value.Name
                      let kind = again field.Value.Type

                      match seen.TryGetValue name.Value with
                      | true, first -> problems.Add(duplicate "unique field label" name first)
                      | _ ->
                          seen[name.Value] <- name
                          name.Value, kind ]

            match tail |> Option.map variable with
            | _ when problems.Count > 0 -> Type.Poison(List.ofSeq problems)
            | Some(Type.Variable id) -> Type.Record(Map.ofList elaborated, Some id)
            | Some(Type.Poison ids) -> Type.Poison ids
            | Some _
            | None -> Type.Record(Map.ofList elaborated, None)

    and information expanding name : Result<TypeInfo, DiagnosticId list> =
        match finished.TryGetValue name with
        | true, info -> Ok info
        | _ when List.contains name expanding ->
            let cycle = name :: (expanding |> List.takeWhile ((<>) name) |> List.rev) @ [ name ]
            let written, _, _ = declarations[name]

            let id =
                report "R006" written.Range "nonrecursive type alias" (String.Join(" -> ", cycle)) []

            Error [ id ]
        | _ ->
            let written, parameters, declaration = declarations[name]
            let scope = Dictionary<string, TypeVariable * Identifier>()

            let parameters =
                parameters
                |> List.mapi (fun id parameter ->
                    let variable =
                        { Id = id
                          Constraint = constraintOf parameter.Value
                          RecordOnly = false }

                    match scope.TryGetValue parameter.Value with
                    | true, (_, first) -> duplicate "unique type variable" parameter first |> ignore
                    | _ -> scope[parameter.Value] <- (variable, parameter)

                    variable)

            let variable (name: Identifier) =
                match scope.TryGetValue name.Value with
                | true, (variable, _) -> Type.Variable variable.Id
                | _ ->
                    Type.Poison
                        [ report "R001" name.Range "bound type variable" $"unbound type variable '{name.Value}'" [] ]

            let info =
                { Name = own name
                  Parameters = parameters
                  Shape = TypeShape.Opaque }

            match declaration with
            | CustomType(_, _, cases) ->
                // Its own fields may mention it, so the name is known before they are read.
                finished[name] <- info

                let result =
                    Type.Named(info.Name, parameters |> List.map (fun parameter -> Type.Variable parameter.Id))

                let cases =
                    cases
                    |> List.mapi (fun index case ->
                        let arguments = case.Value.Arguments |> List.map (elaborate [] variable)

                        { ConstructorInfo.Name = own case.Value.Name.Value
                          Index = index
                          Arguments = arguments
                          Scheme = close parameters (Arrows.make arguments result) },
                        case.Value.Name)

                for case, writtenCase in cases do
                    addConstructor
                        writtenCase
                        { Name = case.Name
                          Scheme = case.Scheme
                          Kind = ValueKind.Constructor(info.Name, case.Index) }

                if not cases.IsEmpty then
                    finished[name] <-
                        { info with
                            Shape = TypeShape.Union(List.map fst cases) }

                Ok finished[name]
            | TypeAlias(_, _, body) ->
                let expanded = elaborate (name :: expanding) variable body

                match finished.TryGetValue name with
                | true, info -> Ok info
                | _ ->
                    let mentioned, rests = used expanded
                    let broken = not (poisonOf expanded).IsEmpty

                    if not broken then
                        for KeyValue(_, (variable, parameter)) in scope do
                            if not (List.contains variable.Id mentioned) then
                                report "R015" parameter.Range "used type variable" $"unused '{parameter.Value}'" []
                                |> ignore

                    let parameters =
                        parameters
                        |> List.map (fun variable ->
                            { variable with
                                RecordOnly = rests.Contains variable.Id })

                    finished[name] <-
                        { info with
                            Parameters = parameters
                            Shape = TypeShape.Alias expanded }

                    match body.Value, expanded with
                    | RecordType(None, fields), Type.Record(kinds, None) ->
                        let names = fields |> List.map _.Value.Name.Value

                        let scheme =
                            close parameters (Arrows.make (names |> List.map (fun name -> kinds[name])) expanded)

                        addConstructor
                            written
                            { Name = info.Name
                              Scheme = scheme
                              Kind = ValueKind.RecordConstructor names }
                    | RecordType(None, fields), _ ->
                        // The constructor exists, so using it must not look like a missing name.
                        let problem =
                            { Variables = []
                              Body = Type.Poison(poisonOf expanded) }

                        addConstructor
                            written
                            { Name = info.Name
                              Scheme = problem
                              Kind = ValueKind.RecordConstructor(fields |> List.map _.Value.Name.Value) }
                    | _ -> ()

                    Ok finished[name]
            | other -> invalidOp $"{other} does not declare a type"

    for declaration in tree.Declarations do
        match declaration.Value with
        | TypeAlias(name, _, _)
        | CustomType(name, _, _) -> information [] name.Value |> ignore
        | _ -> ()

    let annotation written =
        let scope = Dictionary<string, TypeVariable>()

        let variable (name: Identifier) =
            if not (scope.ContainsKey name.Value) then
                scope[name.Value] <-
                    { Id = scope.Count
                      Constraint = constraintOf name.Value
                      RecordOnly = false }

            Type.Variable scope[name.Value].Id

        let body = elaborate [] variable written
        close (List.ofSeq scope.Values) body, List.distinct (poisonOf body)

    { Types = finished |> Seq.map (fun entry -> own entry.Key, entry.Value) |> Map.ofSeq
      Constructors = constructors |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
      Annotation = annotation }
