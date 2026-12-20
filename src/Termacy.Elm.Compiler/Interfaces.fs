/// What a checked module offers to the modules that import it.
module internal Termacy.Elm.Compiler.Checking.Interfaces

open System.Collections.Generic
open System.Text
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

/// Numbers a scheme's variables by where they first appear, so equal types are equal values. A record's remainder comes
/// before its fields, as it does wherever a definition is given its variables: uses name types by position.
let private renumber (variables: TypeVariable list) (ordered: Type list) =
    let numbers = Dictionary<int, int>()

    let number id =
        match numbers.TryGetValue id with
        | true, number -> number
        | _ ->
            numbers[id] <- numbers.Count
            numbers[id]

    let rec go kind =
        match kind with
        | Type.Variable id -> Type.Variable(number id)
        | Type.Named(name, items) -> Type.Named(name, List.map go items)
        | Type.Function(argument, result) ->
            let argument = go argument
            Type.Function(argument, go result)
        | Type.Tuple items -> Type.Tuple(List.map go items)
        | Type.Record(fields, tail) ->
            let tail = Option.map number tail

            Type.Record(
                fields
                |> Map.toList
                |> List.map (fun (name, item) -> name, go item)
                |> Map.ofList,
                tail
            )
        | Type.Unit -> kind
        | Type.Poison _ -> invalidOp "an interface is only made from a module without errors"

    let bodies = List.map go ordered

    [ for variable in variables do
          match numbers.TryGetValue variable.Id with
          | true, id -> { variable with Id = id }
          | _ -> () ]
    |> List.sortBy _.Id,
    bodies

let private normal (scheme: Scheme) : Scheme =
    let variables, bodies = renumber scheme.Variables [ scheme.Body ]

    { Variables = variables
      Body = bodies.Head }

let private mentioned (kinds: Type list) : HashSet<GlobalName> =
    let found = HashSet<GlobalName>()

    let rec go kind =
        match kind with
        | Type.Named(name, items) ->
            found.Add name |> ignore
            List.iter go items
        | Type.Function(argument, result) ->
            go argument
            go result
        | Type.Tuple items -> List.iter go items
        | Type.Record(fields, _) ->
            for KeyValue(_, item) in fields do
                go item
        | Type.Variable _
        | Type.Unit
        | Type.Poison _ -> ()

    List.iter go kinds
    found

/// The candidate must have no errors, missing cases included.
let create (candidate: Candidate) : Interface =
    let resolved = candidate.Resolved
    let context = resolved.Context
    let home = context.Source.Id

    let primitives =
        context.Primitives
        |> Map.toList
        |> List.filter (fun (kind, _) -> kind <> Primitive.Bool)
        |> List.map snd
        |> Set.ofList

    let definitions =
        Map.ofList
            [ for group in candidate.Groups do
                  for binding in group.Bindings do
                      let binders =
                          match binding.Head with
                          | BindingHead.Function(binder, _) -> [ binder ]
                          // Elm has no destructuring at the top of a module.
                          | BindingHead.Destructure _ -> []

                      for binder in binders do
                          binder.Id,
                          { ValueInfo.Name = { Module = home; Name = binder.Name }
                            Scheme = normal candidate.Schemes[binder.Id]
                            Kind = ValueKind.Definition } ]

    let named =
        definitions
        |> Map.toList
        |> List.map (fun (_, info) -> info.Name.Name, info)
        |> Map.ofList

    let values =
        resolved.Exports.Values
        |> Seq.choose (fun name ->
            match Map.tryFind name resolved.StaticValues with
            | Some info ->
                Some(
                    name,
                    { info with
                        Scheme = normal info.Scheme }
                )
            | None -> Map.tryFind name named |> Option.map (fun info -> name, info))
        |> Map.ofSeq

    let types =
        [ for KeyValue(name, isOpen) in resolved.Exports.Types do
              let info = resolved.Types[{ Module = home; Name = name }]

              let shape =
                  match info.Shape with
                  | TypeShape.Union _ when primitives.Contains info.Name -> TypeShape.Intrinsic
                  | TypeShape.Union cases when isOpen ->
                      TypeShape.Union(
                          cases
                          |> List.map (fun case ->
                              { case with
                                  Scheme = normal case.Scheme })
                      )
                  | TypeShape.Union _ -> TypeShape.Opaque
                  | shape -> shape

              name, { info with Shape = shape }
          // A type that exists only in the syntax is offered by the module it is named after.
          for KeyValue(name, info) in context.TypeHeaders do
              if name.Module = home && not (resolved.Types.ContainsKey name) then
                  name.Name, info ]
        |> Map.ofList

    let operators =
        [ for name in resolved.Exports.Operators do
              let operator = resolved.Operators[name]

              let target =
                  match operator.Function with
                  | Reference.Local id -> definitions[id]
                  | Reference.Global info -> info
                  | Reference.Broken _ -> invalidOp "an interface is only made from a module without errors"

              name,
              { OperatorInfo.Name = operator.Name
                Function = target
                Precedence = operator.Precedence
                Associativity = operator.Associativity } ]
        |> Map.ofList

    let exposed =
        [ for KeyValue(_, info) in values do
              info.Scheme.Body
          for KeyValue(_, operator) in operators do
              operator.Function.Scheme.Body
          for KeyValue(_, info) in types do
              match info.Shape with
              | TypeShape.Alias body -> body
              | TypeShape.Union cases ->
                  for case in cases do
                      yield! case.Arguments
              | TypeShape.Opaque
              | TypeShape.Intrinsic -> () ]

    let referenced =
        [ for name in mentioned exposed do
              if not (name.Module = home && types.ContainsKey name.Name) then
                  let parameters =
                      match Map.tryFind name resolved.Types, Map.tryFind name context.TypeHeaders with
                      | Some info, _
                      | None, Some info -> info.Parameters
                      | None, None ->
                          context.Dependencies
                          |> Map.toList
                          |> List.tryPick (fun (id, dependency) ->
                              match dependency with
                              | Dependency.Ready contract ->
                                  let own =
                                      if id = name.Module then
                                          Map.tryFind name.Name contract.Types
                                      else
                                          None

                                  own
                                  |> Option.orElse (Map.tryFind name contract.ReferencedTypes)
                                  |> Option.map _.Parameters
                              | Dependency.Blocked _ -> None)
                          // A kernel's own type is only known by the signatures that mention it.
                          |> Option.defaultWith (fun () -> [])

                  name,
                  { Name = name
                    Parameters = parameters
                    Shape = TypeShape.Opaque } ]
        |> Map.ofList

    { Module = home
      Values = values
      Types = types
      Operators = operators
      ReferencedTypes = referenced }

/// A description that is the same for two interfaces exactly when nothing an importer could notice differs.
let canonical (contract: Interface) : byte array =
    let text = StringBuilder("interface 1\n")
    let add (part: string) = text.Append(part).Append(' ') |> ignore
    // Every name is written with its length, so no two different interfaces can run together into the same text.
    let word (part: string) = add $"{part.Length}:{part}"

    let globalName (name: GlobalName) =
        word name.Module.Package
        add (string name.Module.Name.Length)
        List.iter word name.Module.Name
        word name.Name

    let rec kind written =
        match written with
        | Type.Variable id -> add $"v{id}"
        | Type.Named(name, items) ->
            add $"n{items.Length}"
            globalName name
            List.iter kind items
        | Type.Function(argument, result) ->
            add "f"
            kind argument
            kind result
        | Type.Unit -> add "u"
        | Type.Tuple items ->
            add $"t{items.Length}"
            List.iter kind items
        | Type.Record(fields, tail) ->
            add $"r{fields.Count}"

            add (
                match tail with
                | Some id -> $"v{id}"
                | None -> "closed"
            )

            for KeyValue(name, item) in fields do
                word name
                kind item
        | Type.Poison _ -> invalidOp "an interface has no unknown types"

    let variables (items: TypeVariable list) =
        add (string items.Length)

        for item in items do
            let constraint' =
                match item.Constraint with
                | Constraint.Any -> "any"
                | Constraint.Number -> "number"
                | Constraint.Comparable -> "comparable"
                | Constraint.Appendable -> "appendable"
                | Constraint.CompAppend -> "compappend"

            add $"{item.Id}"

            add (
                if item.RecordOnly then
                    constraint' + "-row"
                else
                    constraint'
            )

    let scheme (item: Scheme) =
        variables item.Variables
        kind item.Body

    let shape (item: TypeInfo) =
        // Parameters have no order of appearance to number them by, but their own order is what matters.
        let order =
            item.Parameters
            |> List.mapi (fun index variable -> variable.Id, index)
            |> Map.ofList

        let rec numbered body =
            match body with
            | Type.Variable id -> Type.Variable order[id]
            | Type.Named(name, items) -> Type.Named(name, List.map numbered items)
            | Type.Function(argument, result) -> Type.Function(numbered argument, numbered result)
            | Type.Tuple items -> Type.Tuple(List.map numbered items)
            | Type.Record(fields, tail) ->
                Type.Record(Map.map (fun _ item -> numbered item) fields, tail |> Option.map (fun id -> order[id]))
            | Type.Unit
            | Type.Poison _ -> body

        variables (
            item.Parameters
            |> List.mapi (fun index variable -> { variable with Id = index })
        )

        match item.Shape with
        | TypeShape.Opaque -> add "opaque"
        | TypeShape.Intrinsic -> add "intrinsic"
        | TypeShape.Alias body ->
            add "alias"
            kind (numbered body)
        | TypeShape.Union cases ->
            add $"union{cases.Length}"

            for case in cases do
                word case.Name.Name
                add (string case.Arguments.Length)

                for argument in case.Arguments do
                    kind (numbered argument)

    globalName { Module = contract.Module; Name = "" }

    for KeyValue(name, info) in contract.Values do
        add "\nvalue"
        word name

        match info.Kind with
        | ValueKind.Definition
        | ValueKind.External _ -> add "value"
        | ValueKind.Constructor(owner, index) ->
            add $"constructor{index}"
            globalName owner
        | ValueKind.RecordConstructor fields ->
            add $"record{fields.Length}"
            List.iter word fields

        scheme info.Scheme

    for KeyValue(name, info) in contract.Types do
        add "\ntype"
        word name
        shape info

    for KeyValue(name, info) in contract.Operators do
        let side =
            match info.Associativity with
            | Left -> "left"
            | Right -> "right"
            | Non -> "non"

        add "\noperator"
        word name
        add $"{side}{info.Precedence}"
        globalName info.Function.Name
        scheme info.Function.Scheme

    for KeyValue(name, info) in contract.ReferencedTypes do
        add "\nmentions"
        globalName name
        variables info.Parameters

    Encoding.UTF8.GetBytes(text.ToString())
