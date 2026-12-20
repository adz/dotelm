/// Gives every name in a module one meaning, groups operators, and orders definitions by what they depend on.
module internal Termacy.Elm.Compiler.Checking.Resolve

open System
open System.Collections.Generic
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

let private dotted (parts: string list) = String.Join(".", parts)

let private isOpen kind =
    match kind with
    | TypeShape.Union _ -> true
    | _ -> false

/// The names a module offers, found without resolving any of them, so that its importers can tell a name that is missing
/// from one that is only unusable because this module has errors.
let surface (id: ModuleId) (tree: Module) : Surface =
    let declared = tree.Declarations |> List.map _.Value
    let isForeign = tree.Header.Value.Kind = ModuleKind.Foreign

    let shown predicate =
        match tree.Header.Value.Exposing.Value with
        | ExposeAll -> true
        | Explicit items -> items |> List.exists (fun item -> predicate item.Value)

    { Module = id
      Values =
        Set.ofList
            [ for declaration in declared do
                  match declaration with
                  | ValueDeclaration(Named(name, _), _)
                  | ConditionedValue(Named(name, _), _, _)
                  | PortDeclaration(name, _) ->
                      if
                          shown (function
                              | ExposedValue other -> other.Value = name.Value
                              | _ -> false)
                      then
                          name.Value
                  | TypeAnnotation(name, _) when isForeign ->
                      if
                          shown (function
                              | ExposedValue other -> other.Value = name.Value
                              | _ -> false)
                      then
                          name.Value
                  | TypeAlias(name, _, { Value = RecordType(None, _) }) ->
                      if
                          shown (function
                              | ExposedType(other, _) -> other.Value = name.Value
                              | _ -> false)
                      then
                          name.Value
                  | CustomType(name, _, cases) ->
                      if
                          shown (function
                              | ExposedType(other, true) -> other.Value = name.Value
                              | _ -> false)
                      then
                          for case in cases do
                              case.Value.Name.Value
                  | _ -> () ]
      Types =
        Map.ofList
            [ for declaration in declared do
                  match declaration with
                  | TypeAlias(name, parameters, _)
                  | CustomType(name, parameters, _) ->
                      if
                          shown (function
                              | ExposedType(other, _) -> other.Value = name.Value
                              | _ -> false)
                      then
                          name.Value, parameters.Length
                  | _ -> () ]
      Operators =
        Set.ofList
            [ for declaration in declared do
                  match declaration with
                  | InfixDeclaration(_, _, name, _) ->
                      if
                          shown (function
                              | ExposedOperator other -> other.Value = name.Value
                              | _ -> false)
                      then
                          name.Value
                  | _ -> () ] }

/// One thing a name could mean. The same thing imported twice has one key, so it is not ambiguous.
[<RequireQualifiedAccess>]
type private Candidate<'a> =
    | Known of GlobalName * 'a
    | Blocked of GlobalName * DiagnosticId list

/// Everything imports bring in for one kind of name.
type private Scope<'a>() =
    let unqualified = Dictionary<string, Dictionary<GlobalName, Candidate<'a>>>()

    let qualified =
        Dictionary<struct (string * string), Dictionary<GlobalName, Candidate<'a>>>()

    let add (table: Dictionary<'key, Dictionary<GlobalName, Candidate<'a>>>) key candidate =
        let candidates =
            match table.TryGetValue key with
            | true, existing -> existing
            | _ ->
                let created = Dictionary()
                table[key] <- created
                created

        let name =
            match candidate with
            | Candidate.Known(name, _)
            | Candidate.Blocked(name, _) -> name

        candidates[name] <- candidate

    let find (table: Dictionary<'key, Dictionary<GlobalName, Candidate<'a>>>) key =
        match table.TryGetValue key with
        | true, candidates -> List.ofSeq candidates.Values
        | _ -> []

    member _.Expose(name, candidate) = add unqualified name candidate

    member _.Qualify(qualifier, name, candidate) =
        add qualified (struct (qualifier, name)) candidate

    member _.Unqualified name = find unqualified name

    member _.Qualified(qualifier, name) =
        find qualified (struct (qualifier, name))

/// A reference made while reading a definition. `Delayed` means it is only needed once some function is called.
[<Struct>]
type private Use = { Target: BindingId; Delayed: bool }

type private Local = Map<string, Binder>

type private Resolver(context: ModuleContext, written: Module) =
    let conditions =
        written.Declarations
        |> List.choose (fun declaration ->
            match declaration.Value with
            | ConditionedValue(_, conditions, body) -> Some(body.Range.Start.Offset, conditions)
            | _ -> None)
        |> Map.ofList

    let tree =
        let numbers = Dictionary<string, int>()

        let declarations =
            written.Declarations
            |> List.collect (fun declaration ->
                match declaration.Value with
                | ConditionedValue(head, _, body) ->
                    [ { declaration with
                          Value = ValueDeclaration(head, body) } ]
                | InvariantDeclaration(target, argument, body) ->
                    let number =
                        (match numbers.TryGetValue target.Value with
                         | true, previous -> previous
                         | _ -> 0)
                        + 1

                    numbers[target.Value] <- number

                    let name =
                        { target with
                            Value = "$invariant/" + target.Value + ".invariant" + string number
                            Range = declaration.Range }

                    let located value =
                        { Value = value
                          Range = declaration.Range }

                    let parameters =
                        written.Declarations
                        |> List.pick (fun declaration ->
                            match declaration.Value with
                            | CustomType(name, parameters, _) when name.Value = target.Value -> Some parameters
                            | _ -> None)

                    let targetType =
                        located (
                            TypeName
                                { Value = [ target.Value ]
                                  Range = target.Range }
                        )

                    let targetType =
                        if parameters.IsEmpty then
                            targetType
                        else
                            located (TypeApplication(targetType, parameters |> List.map (TypeVariable >> located)))

                    let boolean =
                        located (
                            TypeName
                                { Value = [ "Basics"; "Bool" ]
                                  Range = target.Range }
                        )

                    [ located (TypeAnnotation(name, located (FunctionType(targetType, boolean))))
                      located (ValueDeclaration(Named(name, [ argument ]), body)) ]
                | _ -> [ declaration ])

        { written with
            Declarations = declarations }

    let path = context.Source.Path

    let own name =
        { Module = context.Source.Id
          Name = name }

    let diagnostics = Diagnostics.Collector(path, context.Problems)
    let report = diagnostics.Report

    do
        for declaration in written.Declarations do
            match declaration.Value with
            | InvariantDeclaration(target, _, _) ->
                let isOpaque =
                    match written.Header.Value.Exposing.Value with
                    | Explicit items ->
                        not (
                            items
                            |> List.exists (fun item ->
                                match item.Value with
                                | ExposedType(name, true) -> name.Value = target.Value
                                | _ -> false)
                        )
                    | ExposeAll -> false

                if not isOpaque || written.Header.Value.Kind = ModuleKind.Foreign then
                    report
                        "R018"
                        declaration.Range
                        "invariant on an opaque custom type declared in this module"
                        "exported constructors or foreign type"
                        []
                    |> ignore
            | _ -> ()

    let isForeign = tree.Header.Value.Kind = ModuleKind.Foreign

    let duplicate expected (name: Identifier) first =
        report "R004" name.Range expected $"duplicate '{name.Value}'" [ ResolveTypes.firstBinding path first ]

    // ---- What names turned out to mean

    let mentions = ResizeArray<Mention>()

    let declares (name: Identifier) meaning =
        mentions.Add
            { Range = name.Range
              Meaning = meaning
              Declares = true
              IsField = false }

    let mention (name: QualifiedName) key =
        let add range meaning =
            mentions.Add
                { Range = range
                  Meaning = meaning
                  Declares = false
                  IsField = false }

        match name.Value with
        | [ _ ] -> add name.Range (Meaning.Global key)
        | parts ->
            // A name is never broken over two lines.
            let text, stop = List.last parts, name.Range.End

            let start =
                { stop with
                    Offset = stop.Offset - text.Length
                    Column = stop.Column - Seq.length (text.EnumerateRunes()) }

            add { Start = start; End = stop } (Meaning.Global key)

            let home =
                match key with
                | OriginKey.Value name
                | OriginKey.Type name
                | OriginKey.Operator name -> name.Module

            add
                { name.Range with
                    End =
                        { start with
                            Offset = start.Offset - 1
                            Column = start.Column - 1 } }
                (Meaning.Home home)

    let mentionOne (name: Identifier) key =
        mention
            { Value = [ name.Value ]
              Range = name.Range }
            key

    let meaningOf (binder: Binder) =
        match binder.Global with
        | Some name -> Meaning.Global(OriginKey.Value name)
        | None -> Meaning.Local binder.Id

    // ---- What damage and failed imports make uncertain

    let damaged select =
        [ for damage, ids in context.Damage do
              if select damage then
                  yield! ids ]
        |> List.distinct

    let damagedImports = damaged _.Imports

    let damagedValue name =
        damaged (fun damage -> damage.Values.Contains name)

    let damagedType name =
        damaged (fun damage -> damage.Types.Contains name)

    let damagedOperator name =
        damaged (fun damage -> damage.Operators.Contains name)

    let unknownBindings =
        damaged (fun damage -> damage.UnknownBindings || damage.Imports)

    // ---- Imports

    let values, types, operators =
        Scope<ValueInfo>(), Scope<TypeInfo>(), Scope<OperatorInfo>()

    let qualifiers = HashSet<string>()
    /// Qualifiers, and the empty one for unqualified names, that may hold more than we can see.
    let uncertain = Dictionary<string, DiagnosticId list>()

    let doubt qualifier ids =
        uncertain[qualifier] <-
            (match uncertain.TryGetValue qualifier with
             | true, existing -> List.distinct (existing @ ids)
             | _ -> ids)

    let exposeFrom (contract: Interface) (items: Located<Exposed> list) =
        let name text =
            { Module = contract.Module
              Name = text }

        let shown text =
            dotted contract.Module.Name + "." + text

        for item in items do
            match item.Value with
            | ExposedValue value ->
                match Map.tryFind value.Value contract.Values with
                | Some info -> values.Expose(value.Value, Candidate.Known(info.Name, info))
                | None ->
                    let id =
                        report "R002" item.Range "exposed value" $"unexposed value '{shown value.Value}'" []

                    values.Expose(value.Value, Candidate.Blocked(name value.Value, [ id ]))
            | ExposedOperator operator ->
                match Map.tryFind operator.Value contract.Operators with
                | Some info -> operators.Expose(operator.Value, Candidate.Known(info.Name, info))
                | None ->
                    let id =
                        report "R002" item.Range "exposed operator" $"unexposed operator '{shown operator.Value}'" []

                    operators.Expose(operator.Value, Candidate.Blocked(name operator.Value, [ id ]))
            | ExposedType(kind, constructors) ->
                match Map.tryFind kind.Value contract.Types with
                | None ->
                    let id =
                        report "R002" item.Range "exposed type" $"unexposed type '{shown kind.Value}'" []

                    types.Expose(kind.Value, Candidate.Blocked(name kind.Value, [ id ]))
                | Some info ->
                    types.Expose(kind.Value, Candidate.Known(info.Name, info))

                    match info.Shape, constructors with
                    | TypeShape.Union cases, true ->
                        for case in cases do
                            match Map.tryFind case.Name.Name contract.Values with
                            | Some constructor ->
                                values.Expose(case.Name.Name, Candidate.Known(constructor.Name, constructor))
                            | None -> ()
                    | TypeShape.Alias body, _ ->
                        if constructors then
                            let kindOf =
                                match body with
                                | Type.Record _ -> "record alias"
                                | _ -> "type alias"

                            report "R013" item.Range "custom union type" $"{kindOf} '{kind.Value}'" []
                            |> ignore

                        match Map.tryFind kind.Value contract.Values with
                        | Some({ Kind = ValueKind.RecordConstructor _ } as constructor) ->
                            values.Expose(kind.Value, Candidate.Known(constructor.Name, constructor))
                        | _ -> ()
                    | _ -> ()

    let exposeBlocked id (known: Surface option) ids (items: Located<Exposed> list) =
        let name text = { Module = id; Name = text }

        for item in items do
            match item.Value with
            | ExposedValue value -> values.Expose(value.Value, Candidate.Blocked(name value.Value, ids))
            | ExposedOperator operator -> operators.Expose(operator.Value, Candidate.Blocked(name operator.Value, ids))
            | ExposedType(kind, constructors) ->
                types.Expose(kind.Value, Candidate.Blocked(name kind.Value, ids))
                // Which constructors belong to the type is not known, so any name it might have brought in is in doubt.
                if constructors then
                    doubt "" ids

                match known with
                | Some surface when not (surface.Values.Contains kind.Value) -> ()
                | _ -> values.Expose(kind.Value, Candidate.Blocked(name kind.Value, ids))

    /// `isWritten` is false for the imports that every module has.
    let import isWritten (declaration: Located<Import>) =
        let name = declaration.Value.Name
        let spelling = dotted name.Value

        let qualifier =
            match declaration.Value.Alias with
            | Some alias -> alias.Value
            | None -> spelling

        let kernel =
            match name.Value with
            | "Elm" :: "Kernel" :: _ -> true
            | _ -> false

        if kernel then
            if not context.AllowKernel then
                report "R010" name.Range "public Elm module" "kernel module" [] |> ignore
        else
            qualifiers.Add qualifier |> ignore

            let dependency =
                match Map.tryFind name.Value context.VisibleModules with
                | Some id ->
                    match Map.tryFind id context.Dependencies with
                    | Some dependency -> dependency
                    | None -> Dependency.Blocked(id, None, [])
                | None -> Dependency.Blocked({ Package = ""; Name = name.Value }, None, [])

            if isWritten then
                let home =
                    match dependency with
                    | Dependency.Ready contract -> contract.Module
                    | Dependency.Blocked(id, _, _) -> id

                mentions.Add
                    { Range = name.Range
                      Meaning = Meaning.Home home
                      Declares = false
                      IsField = false }

                match declaration.Value.Exposing |> Option.map _.Value with
                | Some(Explicit items) ->
                    for item in items do
                        match item.Value with
                        | ExposedValue name -> mentionOne name (OriginKey.Value { Module = home; Name = name.Value })
                        | ExposedType(name, _) -> mentionOne name (OriginKey.Type { Module = home; Name = name.Value })
                        | ExposedOperator name ->
                            mentionOne name (OriginKey.Operator { Module = home; Name = name.Value })
                | _ -> ()

            match dependency with
            | Dependency.Ready contract ->
                for KeyValue(text, info) in contract.Values do
                    values.Qualify(qualifier, text, Candidate.Known(info.Name, info))

                for KeyValue(text, info) in contract.Types do
                    types.Qualify(qualifier, text, Candidate.Known(info.Name, info))

                match declaration.Value.Exposing |> Option.map _.Value with
                | None -> ()
                | Some(Explicit items) -> exposeFrom contract items
                | Some ExposeAll ->
                    for KeyValue(text, info) in contract.Values do
                        values.Expose(text, Candidate.Known(info.Name, info))

                    for KeyValue(text, info) in contract.Types do
                        types.Expose(text, Candidate.Known(info.Name, info))

                    for KeyValue(text, info) in contract.Operators do
                        operators.Expose(text, Candidate.Known(info.Name, info))
            | Dependency.Blocked(id, known, ids) ->
                let ids: DiagnosticId list =
                    if not ids.IsEmpty then
                        ids
                    else
                        match
                            [ for problem in context.Problems do
                                  if problem.Path = path && problem.Range = name.Range then
                                      problem.Id ]
                        with
                        | [] -> [ report "R001" name.Range "visible module" $"unknown module '{spelling}'" [] ]
                        | found -> found

                let global' text = { Module = id; Name = text }

                let everything expose =
                    match known with
                    | None -> doubt (if expose then "" else qualifier) ids
                    | Some surface ->
                        for text in surface.Values do
                            let candidate = Candidate.Blocked(global' text, ids)

                            if expose then
                                values.Expose(text, candidate)
                            else
                                values.Qualify(qualifier, text, candidate)

                        for KeyValue(text, _) in surface.Types do
                            let candidate = Candidate.Blocked(global' text, ids)

                            if expose then
                                types.Expose(text, candidate)
                            else
                                types.Qualify(qualifier, text, candidate)

                        if expose then
                            for text in surface.Operators do
                                operators.Expose(text, Candidate.Blocked(global' text, ids))

                everything false

                match declaration.Value.Exposing |> Option.map _.Value with
                | None -> ()
                | Some(Explicit items) -> exposeBlocked id known ids items
                | Some ExposeAll -> everything true

    do
        for declaration in context.Defaults do
            import
                false
                { Value = declaration
                  Range = declaration.Name.Range }

        for declaration in tree.Imports do
            import true declaration

    // ---- Looking up names from outside the module

    let mutable topBodyStart = -1
    let mutable inRequires = false
    // A condition keyword found inside a body. The enclosing operator chain collapses to
    // this one error instead of also reporting the type mistakes that follow from the parse.
    let mutable conditionMistake = None

    let choose kind (range: SourceRange) (written: string) candidates =
        match candidates with
        | [ Candidate.Known(_, info) ] -> Some(Ok info)
        | [] -> None
        | several ->
            match
                several
                |> List.collect (function
                    | Candidate.Blocked(_, ids) -> ids
                    | _ -> [])
            with
            | [] ->
                let names =
                    several
                    |> List.map (function
                        | Candidate.Known(name, _)
                        | Candidate.Blocked(name, _) -> dotted name.Module.Name + "." + name.Name)
                    |> List.sortWith (fun left right -> String.CompareOrdinal(left, right))

                Some(
                    Error
                        [ report
                              "R003"
                              range
                              $"one {kind} in scope"
                              $"""ambiguous {kind} '{written}': {String.Join(", ", names)}"""
                              [] ]
                )
            | ids -> Some(Error(List.distinct ids))

    let outside kind key (scope: Scope<'a>) (name: QualifiedName) : Result<'a, DiagnosticId list> =
        /// The name is known even when what it stands for has errors.
        let found candidates =
            match candidates with
            | [ Candidate.Known(one, _) ]
            | [ Candidate.Blocked(one, _) ] -> mention name (key one)
            | _ -> ()

            candidates

        let written = dotted name.Value
        let text = List.last name.Value

        match List.take (name.Value.Length - 1) name.Value with
        | [] ->
            match choose kind name.Range written (found (scope.Unqualified text)) with
            | Some answer -> answer
            | None ->
                let doubts =
                    unknownBindings
                    @ (match uncertain.TryGetValue "" with
                       | true, ids -> ids
                       | _ -> [])

                if doubts.IsEmpty then
                    if kind = "value" && (text = "requires" || text = "ensures") then
                        if name.Range.Start.Offset = topBodyStart then
                            Error
                                [ report
                                      "R017"
                                      name.Range
                                      "body after the conditions, or an ordinary function in scope"
                                      $"unknown value '{written}'"
                                      [] ]
                        else
                            let mistake =
                                report
                                    "R018"
                                    name.Range
                                    "requires and ensures before the body"
                                    $"'{text}' inside the body"
                                    []

                            conditionMistake <- Some mistake
                            Error [ mistake ]
                    elif kind = "value" && inRequires && text = "result" then
                        Error [ report "R019" name.Range "result only in ensures" "result in a requires condition" [] ]
                    elif kind = "value" && text = "invariant" then
                        Error
                            [ report
                                  "R018"
                                  name.Range
                                  "invariant immediately after its custom type"
                                  $"unknown value '{written}'"
                                  [] ]
                    else
                        Error [ report "R001" name.Range $"{kind} in scope" $"unknown {kind} '{written}'" [] ]
                else
                    Error(List.distinct doubts)
        | parts ->
            let qualifier = dotted parts

            match choose kind name.Range written (found (scope.Qualified(qualifier, text))) with
            | Some answer -> answer
            | None ->
                match uncertain.TryGetValue qualifier with
                | true, ids -> Error ids
                | _ when not damagedImports.IsEmpty -> Error damagedImports
                | _ when not (qualifiers.Contains qualifier) ->
                    Error [ report "R001" name.Range "module qualifier in scope" $"unknown qualifier '{qualifier}'" [] ]
                | _ -> Error [ report "R002" name.Range $"exposed {kind}" $"unexposed {kind} '{written}'" [] ]

    let importedType (name: QualifiedName) =
        match name.Value with
        | [ text ] when not (damagedType text).IsEmpty -> Error(damagedType text)
        | [ text ] when (types.Unqualified text).IsEmpty && context.PrimitiveScope.ContainsKey text ->
            match Map.tryFind context.PrimitiveScope[text] context.TypeHeaders with
            | Some info ->
                mention name (OriginKey.Type info.Name)
                Ok info
            | None -> invalidOp $"the context has no header for the primitive type {text}"
        | _ -> outside "type" OriginKey.Type types name

    let declared = ResolveTypes.declare context.Source tree report importedType mention

    // ---- Numbering

    let mutable nextNode = 0

    let node () =
        nextNode <- nextNode + 1
        nextNode - 1

    let mutable nextBinding = 0

    let binding () =
        nextBinding <- nextBinding + 1
        nextBinding - 1

    let binderOf isField isGlobal (name: Identifier) : Binder =
        let made =
            { Id = binding ()
              Name = name.Value
              Range = name.Range
              Global = if isGlobal then Some(own name.Value) else None }

        mentions.Add
            { Range = name.Range
              Meaning = meaningOf made
              Declares = true
              IsField = isField }

        made

    let binder = binderOf false

    // ---- Top level

    let statics = Dictionary<string, ValueInfo>()

    do
        for KeyValue(name, info) in context.AddedValues do
            statics[name] <- info

        for KeyValue(name, (info, _)) in declared.Constructors do
            statics[name] <- info

    let identifierOf (binder: Binder) : Identifier =
        { Value = binder.Name
          Range = binder.Range }

    /// Elm lets nothing inside a module reuse a name the module itself already binds around it.
    let bind expected (scope: Local) (binder: Binder) : Local =
        match Map.tryFind binder.Name scope with
        | Some first -> duplicate expected (identifierOf binder) (identifierOf first) |> ignore
        | None -> ()

        Map.add binder.Name binder scope

    let mutable topName = ""
    let mutable uses = ResizeArray<Use>()
    let mutable depth = 0

    let delayed work =
        depth <- depth + 1
        let result = work ()
        depth <- depth - 1
        result

    let value (scope: Local) (name: QualifiedName) : Reference =
        let local =
            match name.Value with
            | [ text ] -> Map.tryFind text scope
            | _ -> None

        match local with
        | Some binder ->
            mentions.Add
                { Range = name.Range
                  Meaning = meaningOf binder
                  Declares = false
                  IsField = false }
        | None -> ()

        match local, name.Value with
        // Its signature, or another definition of it, could not be read, so what it was meant to be is not known.
        | Some { Global = Some _; Name = text }, _ when not (damagedValue text).IsEmpty ->
            Reference.Broken(damagedValue text)
        | Some binder, _ ->
            uses.Add
                { Target = binder.Id
                  Delayed = depth > 0 }

            Reference.Local binder.Id
        | None, [ text ] when not (damagedValue text).IsEmpty -> Reference.Broken(damagedValue text)
        | None, [ text ] when statics.ContainsKey text ->
            mention name (OriginKey.Value(own text))

            match ResolveTypes.poisonOf statics[text].Scheme.Body with
            | [] -> Reference.Global statics[text]
            | ids -> Reference.Broken(List.distinct ids)
        | None, "Elm" :: "Kernel" :: _ ->
            if not context.AllowKernel then
                Reference.Broken [ report "R010" name.Range "public Elm value" "kernel value" [] ]
            else
                match
                    context.KernelViews
                    |> Map.tryFind topName
                    |> Option.bind (Map.tryFind name.Value)
                with
                | Some info -> Reference.Global info
                | None -> Reference.Broken [ report "K001" name.Range "catalog signature" (dotted name.Value) [] ]
        | None, _ ->
            match outside "value" OriginKey.Value values name with
            | Ok info -> Reference.Global info
            | Error ids -> Reference.Broken ids

    let resolvedOperators = Dictionary<string, ResolvedOperator>()

    let operator (written: Identifier) : Result<ResolvedOperator, DiagnosticId list> =
        match resolvedOperators.TryGetValue written.Value with
        | true, own ->
            mentionOne written (OriginKey.Operator own.Name)

            match own.Function with
            | Reference.Local id -> uses.Add { Target = id; Delayed = depth > 0 }
            | _ -> ()

            Ok own
        | _ when not (damagedOperator written.Value).IsEmpty -> Error(damagedOperator written.Value)
        | _ ->
            outside
                "operator"
                OriginKey.Operator
                operators
                { Value = [ written.Value ]
                  Range = written.Range }
            |> Result.map (fun info ->
                { Name = info.Name
                  Function = Reference.Global info.Function
                  Precedence = info.Precedence
                  Associativity = info.Associativity })

    // ---- Patterns

    let constructorPattern (name: QualifiedName) : Result<ValueInfo, DiagnosticId list> =
        match value Map.empty name with
        | Reference.Global({ Kind = ValueKind.Constructor _ } as info) -> Ok info
        | Reference.Global _ ->
            Error
                [ report
                      "R012"
                      name.Range
                      "union constructor pattern"
                      $"record alias constructor '{dotted name.Value}'"
                      [] ]
        | Reference.Broken ids -> Error ids
        | Reference.Local _ -> invalidOp "a constructor is never a local binder"

    /// Returns the pattern with its binders, in source order.
    let pattern isGlobal (written: Located<Termacy.Elm.Compiler.Pattern>) : Pattern<unit> * Binder list =
        let bound = ResizeArray<Binder>()

        let nameAs isField (written: Identifier) =
            let created = binderOf isField isGlobal written
            bound.Add created
            created

        let name = nameAs false

        let rec go (written: Located<Termacy.Elm.Compiler.Pattern>) : Pattern<unit> =
            let id = node ()

            let make form : Pattern<unit> =
                { Id = id
                  Range = written.Range
                  Type = ()
                  Form = form }

            match written.Value with
            | VariablePattern variable -> make (PatternForm.Bind(name variable))
            | WildcardPattern -> make PatternForm.Wildcard
            | NumberPattern number -> make (PatternForm.Literal(Literal.Number number))
            | StringPattern text -> make (PatternForm.Literal(Literal.String text))
            | CharacterPattern character -> make (PatternForm.Literal(Literal.Character character))
            | UnitPattern -> make PatternForm.Unit
            | TuplePattern items ->
                let parts = items |> List.map go

                if items.Length > 3 then
                    make (
                        PatternForm.Broken
                            [ report "R014" written.Range "2 or 3 tuple items" $"{items.Length} tuple items" [] ]
                    )
                else
                    make (PatternForm.Tuple parts)
            | ListPattern [] -> make PatternForm.Nil
            | ListPattern(first :: rest) ->
                // `[a, b]` is `a :: b :: []`, and every made-up cell covers the whole list in the source.
                let head = go first
                let cells = rest |> List.map (fun item -> let id = node () in id, go item)

                let last: Pattern<unit> =
                    { Id = node ()
                      Range = written.Range
                      Type = ()
                      Form = PatternForm.Nil }

                let tail =
                    List.foldBack
                        (fun (id, item) tail ->
                            { Pattern.Id = id
                              Range = written.Range
                              Type = ()
                              Form = PatternForm.Cons(item, tail) })
                        cells
                        last

                make (PatternForm.Cons(head, tail))
            | ConsPattern(head, tail) ->
                let head = go head
                make (PatternForm.Cons(head, go tail))
            | RecordPattern fields ->
                make (PatternForm.Record(fields |> List.map (fun field -> field.Value, nameAs true field)))
            | AliasPattern(inner, alias) ->
                let inner = go inner
                make (PatternForm.Alias(inner, name alias))
            | ConstructorPattern(written', arguments) ->
                let resolved = constructorPattern written'
                let parts = arguments |> List.map go

                match resolved with
                | Error ids -> make (PatternForm.Broken ids)
                | Ok info ->
                    let rec count kind =
                        match kind with
                        | Type.Function(_, rest) -> 1 + count rest
                        | _ -> 0

                    let expected = count info.Scheme.Body

                    if expected = parts.Length then
                        make (PatternForm.Constructor(info, parts))
                    else
                        let plural count =
                            if count = 1 then
                                "1 constructor argument"
                            else
                                $"{count} constructor arguments"
                        // The first argument too many, or the whole pattern when some are missing.
                        let range =
                            if parts.Length > expected then
                                arguments[expected].Range
                            else
                                written.Range

                        make (PatternForm.Broken [ report "R008" range (plural expected) (plural parts.Length) [] ])

        let result = go written
        result, List.ofSeq bound

    let bindAll (scope: Local) (binders: Binder list) =
        binders |> List.fold (bind "fresh local name") scope

    let parameters (scope: Local) written =
        written
        |> List.fold
            (fun (patterns, scope) item ->
                let resolved, binders = pattern false item
                resolved :: patterns, bindAll scope binders)
            ([], scope)
        |> fun (patterns, scope) -> List.rev patterns, scope

    // ---- Operators

    /// A chain as a tree over its operands' positions, by the usual stack of operators still waiting for a right side.
    let group (first: Located<Expression>) (rest: (Identifier * Located<Expression>) list) =
        let links = List.toArray rest
        let resolved = links |> Array.map (fst >> operator)
        let failures = ResizeArray<DiagnosticId>()

        for item in resolved do
            match item with
            | Error ids -> failures.AddRange ids
            | Ok _ -> ()

        if failures.Count = 0 then
            let known =
                resolved
                |> Array.map (function
                    | Ok info -> info
                    | Error _ -> invalidOp "checked above")

            let left, right =
                Array.zeroCreate<int> links.Length, Array.zeroCreate<int> links.Length
            // Operand n is written ~n and operator n is n, so one number names either.
            let operands, waiting = Stack<int>([ ~~~0 ]), Stack<int>()

            let reduce () =
                let index = waiting.Pop()
                right[index] <- operands.Pop()
                left[index] <- operands.Pop()
                operands.Push index

            let conflicts = ResizeArray<DiagnosticId>()

            for index in 0 .. links.Length - 1 do
                let current = known[index]
                let mutable looking = true

                while looking && waiting.Count > 0 do
                    let previous = known[waiting.Peek()]

                    if previous.Precedence > current.Precedence then
                        reduce ()
                    elif previous.Precedence < current.Precedence then
                        looking <- false
                    else
                        match previous.Associativity, current.Associativity with
                        | Associativity.Left, Associativity.Left -> reduce ()
                        | Associativity.Right, Associativity.Right -> looking <- false
                        | before, after ->
                            let names =
                                $"'{(fst links[waiting.Peek()]).Value}' and '{(fst links[index]).Value}'"

                            let found =
                                if before = Associativity.Non && after = Associativity.Non then
                                    $"non-associative operators {names}"
                                else
                                    $"conflicting associativity for {names}"

                            conflicts.Add(
                                report "R009" (fst links[index]).Range "parenthesised operator chain" found []
                            )

                            reduce ()

                waiting.Push index
                operands.Push(~~~(index + 1))

            while waiting.Count > 0 do
                reduce ()

            if conflicts.Count = 0 then
                Ok(known, left, right, operands.Pop())
            else
                Error(List.ofSeq conflicts)
        else
            Error(failures |> List.ofSeq |> List.distinct)

    // ---- Expressions and definitions

    let rec expression (scope: Local) (written: Located<Expression>) : Expr<unit> =
        match written.Value with
        | OperatorChain(first, rest) -> chain scope written.Range first rest
        | IfExpression _ -> conditional scope written
        | _ ->
            let id = node ()

            let make form : Expr<unit> =
                { Id = id
                  Range = written.Range
                  Type = ()
                  Form = form }

            match written.Value with
            | Expression.Reference name -> make (ExprForm.Value(value scope name))
            | NumberLiteral number -> make (ExprForm.Literal(Literal.Number number))
            | StringLiteral text -> make (ExprForm.Literal(Literal.String text))
            | CharacterLiteral character -> make (ExprForm.Literal(Literal.Character character))
            | UnitExpression -> make ExprForm.Unit
            | TupleExpression items ->
                let parts = items |> List.map (expression scope)

                if items.Length > 3 then
                    make (
                        ExprForm.Value(
                            Reference.Broken
                                [ report "R014" written.Range "2 or 3 tuple items" $"{items.Length} tuple items" [] ]
                        )
                    )
                else
                    make (ExprForm.Tuple parts)
            | ListExpression items -> make (ExprForm.List(items |> List.map (expression scope)))
            | RecordExpression fields -> make (ExprForm.Record(recordFields scope fields))
            | RecordUpdate(target, fields) ->
                let target =
                    value
                        scope
                        { Value = [ target.Value ]
                          Range = target.Range }

                make (ExprForm.Update(target, recordFields scope fields))
            | FieldAccess(target, field) -> make (ExprForm.Access(expression scope target, field))
            | Expression.Accessor field -> make (ExprForm.Accessor field)
            | OperatorFunction name ->
                match operator name with
                | Ok info -> make (ExprForm.Value info.Function)
                | Error ids -> make (ExprForm.Value(Reference.Broken ids))
            | Application(head, arguments) ->
                let head = expression scope head
                make (ExprForm.Apply(head, arguments |> List.map (expression scope)))
            | Negation inner -> make (ExprForm.Negate(expression scope inner))
            | Expression.Lambda(arguments, body) ->
                let arguments, inner = parameters scope arguments
                make (ExprForm.Lambda(arguments, delayed (fun () -> expression inner body)))
            | LetExpression(declarations, body) ->
                let groups, inner = definitions false scope declarations
                make (ExprForm.Let(groups, expression inner body))
            | CaseExpression(subject, branches) ->
                let subject = expression scope subject

                let branches =
                    branches
                    |> List.map (fun branch ->
                        let resolved, binders = pattern false branch.Value.Pattern
                        resolved, expression (bindAll scope binders) branch.Value.Body)

                make (ExprForm.Case(subject, branches))
            | OperatorChain _
            | IfExpression _ -> invalidOp "handled above"

    and recordFields scope fields =
        let seen = Dictionary<string, Identifier>()

        [ for field in fields do
              let name = field.Value.Name
              let resolved = expression scope field.Value.Expression

              match seen.TryGetValue name.Value with
              | true, first -> duplicate "unique field label" name first |> ignore
              | _ ->
                  seen[name.Value] <- name
                  name, resolved ]

    /// `else if` is written as one flat list however long it is, so it is read as one.
    and conditional scope written =
        let parts = ResizeArray()
        let mutable current = written
        let mutable more = true

        while more do
            match current.Value with
            | IfExpression(condition, yes, no) ->
                let id = node ()
                let condition = expression scope condition
                parts.Add(struct (id, current.Range, condition, expression scope yes))
                current <- no
            | _ -> more <- false

        let mutable result = expression scope current

        for index in parts.Count - 1 .. -1 .. 0 do
            let struct (id, range, condition, yes) = parts[index]

            result <-
                { Id = id
                  Range = range
                  Type = ()
                  Form = ExprForm.If(condition, yes, result) }

        result

    and chain scope range first rest =
        conditionMistake <- None

        match group first rest with
        | Error ids ->
            let id = node ()
            // The operands can still hold errors of their own.
            for operand in first :: List.map snd rest do
                expression scope operand |> ignore

            conditionMistake <- None

            { Id = id
              Range = range
              Type = ()
              Form = ExprForm.Value(Reference.Broken ids) }
        | Ok(known, left, right, root) ->
            let operands = Array.ofList (first :: List.map snd rest)
            // Visiting a tree from the top and then building in the opposite order needs no recursion on its depth.
            let visited = ResizeArray<struct (int * NodeId * Expr<unit> voption)>()
            let pending = Stack<int>([ root ])

            while pending.Count > 0 do
                let item = pending.Pop()

                if item < 0 then
                    visited.Add(struct (item, 0, ValueSome(expression scope operands[~~~item])))
                else
                    visited.Add(struct (item, node (), ValueNone))
                    pending.Push right[item]
                    pending.Push left[item]

            let built = Stack<Expr<unit>>()

            for index in visited.Count - 1 .. -1 .. 0 do
                let struct (item, id, operand) = visited[index]

                match operand with
                | ValueSome operand -> built.Push operand
                | ValueNone ->
                    let before, after = built.Pop(), built.Pop()

                    built.Push
                        { Id = id
                          Range =
                            { Start = before.Range.Start
                              End = after.Range.End }
                          Type = ()
                          Form = ExprForm.Infix(known[item], before, after) }
            // Parentheses at either end belong to the chain even though no operand shows them.
            match conditionMistake with
            | Some mistake ->
                conditionMistake <- None

                { Id = node ()
                  Range = range
                  Type = ()
                  Form = ExprForm.Value(Reference.Broken [ mistake ]) }
            | None -> { built.Pop() with Range = range }

    /// Resolves definitions that can all see one another, and returns them in dependency order with the scope they make.
    and definitions
        isGlobal
        (scope: Local)
        (declarations: Located<Declaration> list)
        : BindingGroup<unit> list * Local =
        let expected =
            if isGlobal then
                "unique top-level name"
            else
                "fresh local name"

        let mutable scope = scope
        let heads = ResizeArray()

        let addValue annotation (declaration: Located<Declaration>) head body =
            match head with
            | Named(name, arguments) ->
                let created = binder isGlobal name
                annotation |> Option.iter (fun (name, _) -> declares name (meaningOf created))

                (match statics.TryGetValue name.Value with
                 | true, _ when isGlobal && context.AddedValues.ContainsKey name.Value ->
                     report "R004" name.Range expected $"duplicate '{name.Value}'" [] |> ignore
                 | _ -> ())
                // The first of two definitions keeps the name.
                let before = scope
                scope <- bind expected scope created

                if isGlobal && Map.containsKey name.Value before then
                    scope <- before

                heads.Add(
                    struct (created.Id, declaration.Range, Choice1Of2(created, arguments), annotation, body, [ created ])
                )
            | Destructuring written ->
                let id = binding ()
                let resolved, binders = pattern isGlobal written

                for created in binders do
                    scope <- bind expected scope created

                heads.Add(struct (id, declaration.Range, Choice2Of2 resolved, None, body, binders))

        let rec read (remaining: Located<Declaration> list) =
            match remaining with
            | [] -> ()
            | { Value = TypeAnnotation _ } :: rest when isGlobal && isForeign -> read rest
            | { Value = ValueDeclaration _ } as declaration :: rest when isGlobal && isForeign ->
                report "R016" declaration.Range "type or signature without a definition" "definition" []
                |> ignore

                read rest
            | { Value = TypeAnnotation(name, kind) } :: rest ->
                match rest with
                | { Value = ValueDeclaration(Named(defined, _) as head, body) } as declaration :: rest when
                    defined.Value = name.Value
                    ->
                    addValue (Some(name, kind)) declaration head body
                    read rest
                | _ ->
                    if (damagedValue name.Value).IsEmpty then
                        let range, found =
                            match rest with
                            | { Value = ValueDeclaration(Named(defined, _), _) } :: _ ->
                                defined.Range, $"definition of '{defined.Value}'"
                            | _ -> name.Range, "no definition"

                        report "R007" range $"definition of '{name.Value}'" found [] |> ignore
                        declared.Annotation kind |> ignore

                    read rest
            | { Value = ValueDeclaration(head, body) } as declaration :: rest ->
                addValue None declaration head body
                read rest
            | _ :: rest -> read rest

        read declarations

        if isGlobal then
            operatorDeclarations scope

        let owner = Dictionary<BindingId, int>()

        heads
        |> Seq.iteri (fun index (struct (_, _, _, _, _, binders)) ->
            for created in binders do
                owner[created.Id] <- index)

        let outerUses, outerDepth = uses, depth
        let needs = Array.create heads.Count [||]

        let bindings =
            heads.ToArray()
            |> Array.mapi (fun index (struct (id, range, head, annotation, body, _)) ->
                uses <- ResizeArray()
                depth <- 0
                let sourceAnnotation = annotation |> Option.map snd

                let annotation, problems =
                    match annotation with
                    | None -> None, []
                    | Some(_, kind) ->
                        match declared.Annotation kind with
                        | scheme, [] -> Some scheme, []
                        | _, ids -> None, ids

                let writtenConditions =
                    Map.tryFind body.Range.Start.Offset conditions |> Option.defaultValue []

                let head, body, resolvedConditions =
                    match head with
                    | Choice1Of2(created: Binder, arguments) ->
                        if isGlobal then
                            topName <- created.Name

                        let arguments, inner = parameters scope arguments

                        let read () =
                            let previous = topBodyStart

                            if isGlobal then
                                topBodyStart <- body.Range.Start.Offset

                            let resolved = expression inner body

                            if isGlobal then
                                topBodyStart <- previous

                            conditionMistake <- None
                            resolved

                        let resolvedBody = if arguments.IsEmpty then read () else delayed read

                        let resolvedConditions =
                            writtenConditions
                            |> List.map (fun condition ->
                                let result, conditionScope =
                                    if condition.Value.Kind = Ensures then
                                        if Map.containsKey "result" inner then
                                            report
                                                "R004"
                                                condition.Range
                                                "unambiguous result in ensures"
                                                "argument or module name 'result'"
                                                []
                                            |> ignore

                                        let result =
                                            binder
                                                false
                                                { Value = "result"
                                                  Range = condition.Range }

                                        Some result, Map.add "result" result inner
                                    else
                                        None, inner

                                let body =
                                    delayed (fun () ->
                                        let previous = inRequires

                                        if condition.Value.Kind = Requires then
                                            inRequires <- true

                                        let resolved = expression conditionScope condition.Value.Body
                                        inRequires <- previous
                                        resolved)

                                { Kind = condition.Value.Kind
                                  Range = condition.Range
                                  Body = body
                                  Result = result })

                        BindingHead.Function(created, arguments), resolvedBody, resolvedConditions
                    | Choice2Of2 resolved ->
                        let previous = topBodyStart

                        if isGlobal then
                            topBodyStart <- body.Range.Start.Offset

                        let resolvedBody = expression scope body

                        if isGlobal then
                            topBodyStart <- previous

                        conditionMistake <- None
                        BindingHead.Destructure resolved, resolvedBody, []

                needs[index] <- uses.ToArray()

                { Id = id
                  Range = range
                  Head = head
                  Body = body
                  Annotation = annotation
                  AnnotationProblems = problems
                  SourceAnnotation = sourceAnnotation
                  Conditions = resolvedConditions })

        uses <- outerUses
        depth <- outerDepth

        for found in needs do
            for item in found do
                if not (owner.ContainsKey item.Target) then
                    uses.Add
                        { item with
                            Delayed = item.Delayed || depth > 0 }

        let edges eagerOnly index =
            [ for item in needs[index] do
                  match owner.TryGetValue item.Target with
                  | true, target when not (eagerOnly && item.Delayed) -> target
                  | _ -> () ]
            |> List.distinct
            |> List.sort

        let all = Array.init bindings.Length (edges false)
        let groups = Graph.components bindings.Length (fun index -> all[index])

        let nameOf index =
            let struct (_, _, _, _, _, binders: Binder list) = heads[index]

            match binders with
            | first :: _ -> first.Name, first.Range
            | [] -> "_", bindings[index].Range

        let eager = Array.init bindings.Length (edges true)

        let isRecursive (edges: int list array) group =
            match group with
            | [ only ] -> List.contains only edges[only]
            | _ -> true

        let isFunction index =
            match bindings[index].Head with
            | BindingHead.Function(_, arguments) -> not arguments.IsEmpty
            | _ -> false
        // At the top a value may use itself from inside a function. Elm does not allow that for a local one.
        let dependencies, cycles =
            if isGlobal then
                eager, Graph.components bindings.Length (fun index -> eager[index])
            else
                all, groups |> List.filter (List.forall isFunction >> not)

        for cycle in cycles do
            if isRecursive dependencies cycle then
                let start =
                    if isGlobal then
                        cycle.Head
                    else
                        cycle |> List.find (isFunction >> not)

                let steps = (Graph.shortestCycle start (fun index -> dependencies[index])).Value

                report
                    "G002"
                    (snd (nameOf start))
                    "acyclic eager bindings"
                    (String.Join(" -> ", steps |> List.map (nameOf >> fst)))
                    []
                |> ignore

        [ for group in groups ->
              let recursive = isRecursive all group

              { Recursive = recursive
                Bindings = group |> List.map (fun index -> bindings[index]) } ],
        scope

    and operatorDeclarations (scope: Local) =
        let seen = Dictionary<string, Identifier>()

        for declaration in tree.Declarations do
            match declaration.Value with
            | InfixDeclaration(associativity, precedence, name, target) ->
                if not context.AllowOperators then
                    report "R010" declaration.Range "ordinary application declaration" "operator declaration" []
                    |> ignore

                match seen.TryGetValue name.Value with
                | true, first -> duplicate "unique operator" name first |> ignore
                | _ ->
                    seen[name.Value] <- name

                    let target =
                        match Map.tryFind target.Value scope, damagedValue target.Value with
                        | Some binder, _ ->
                            mentions.Add
                                { Range = target.Range
                                  Meaning = meaningOf binder
                                  Declares = false
                                  IsField = false }

                            Reference.Local binder.Id
                        | None, [] ->
                            Reference.Broken
                                [ report "R001" target.Range "top-level function" $"unknown value '{target.Value}'" [] ]
                        | None, ids -> Reference.Broken ids

                    resolvedOperators[name.Value] <-
                        { Name = own name.Value
                          Function = target
                          Precedence = precedence
                          Associativity = associativity }
            | _ -> ()

    // ---- Ports, header and exports

    /// What a port carries, if its type has the rule's shape and its message type is left open.
    let portPayload (rule: PortRule) kind =
        let found = Dictionary<int, Type>()

        let rec fits shape kind =
            match shape, kind with
            | Type.Variable id, _ ->
                match found.TryGetValue id with
                | true, earlier -> earlier = kind
                | _ ->
                    found[id] <- kind
                    true
            | Type.Named(left, these), Type.Named(right, those) ->
                left = right && these.Length = those.Length && List.forall2 fits these those
            | Type.Function(argument, result), Type.Function(argument', result') ->
                fits argument argument' && fits result result'
            | Type.Tuple these, Type.Tuple those -> these.Length = those.Length && List.forall2 fits these those
            | _ -> shape = kind

        if
            fits rule.Shape.Body kind
            && (match found.TryGetValue rule.MessageVariable with
                | true, Type.Variable _ -> true
                | _ -> false)
        then
            Some found[rule.PayloadVariable]
        else
            None

    let rec serialisable kind =
        let policy = context.PortPayload

        match kind with
        | Type.Named(name, []) -> policy.Atoms.Contains name
        | Type.Named(name, items) -> policy.Containers.Contains name && List.forall serialisable items
        | Type.Unit -> policy.Unit
        | Type.Tuple items -> policy.Tuples && List.forall serialisable items
        | Type.Record(fields, None) -> policy.Records && fields |> Map.forall (fun _ item -> serialisable item)
        | Type.Record(_, Some _)
        | Type.Variable _
        | Type.Function _
        | Type.Poison _ -> false

    /// A record somewhere other than as a whole argument, whose fields could be handed over one by one.
    let unsupported kind =
        let rec record kind =
            match kind with
            | Type.Record _ -> Some kind
            | Type.Named(_, items)
            | Type.Tuple items -> List.tryPick record items
            | Type.Function(argument, result) -> record argument |> Option.orElse (record result)
            | Type.Unit
            | Type.Variable _
            | Type.Poison _ -> None

        let rec go kind =
            match kind with
            | Type.Function(Type.Record(fields, None), result) ->
                fields
                |> Map.toList
                |> List.tryPick (snd >> record)
                |> Option.orElse (go result)
            | Type.Function(argument, result) -> record argument |> Option.orElse (go result)
            | _ -> record kind

        go kind

    let headerAndPorts () =
        let header = tree.Header.Value

        match header.Kind with
        | ModuleKind.Effect _ when not context.AllowKernel ->
            report "R010" tree.Header.Range "ordinary application module" "effect module" []
            |> ignore
        | ModuleKind.Port when not context.AllowPorts ->
            report "R010" tree.Header.Range "ordinary module" "port module" [] |> ignore
        | ModuleKind.Foreign when not context.AllowForeign ->
            report "R010" tree.Header.Range "ordinary application module" "foreign module" []
            |> ignore
        | _ -> ()

        let add (name: Identifier) kind (scheme: Scheme) (problems: DiagnosticId list) =
            if statics.ContainsKey name.Value then
                report "R004" name.Range "unique top-level name" $"duplicate '{name.Value}'" []
                |> ignore

            statics[name.Value] <-
                { Name = own name.Value
                  Kind = ValueKind.External kind
                  Scheme =
                    if problems.IsEmpty then
                        scheme
                    else
                        { Variables = []
                          Body = Type.Poison problems } }

        for declaration in tree.Declarations do
            match declaration.Value with
            | TypeAnnotation(name, written) when isForeign ->
                let scheme, problems = declared.Annotation written

                let problems =
                    match problems, unsupported scheme.Body with
                    | [], Some kind ->
                        [ report
                              "R016"
                              written.Range
                              "type with a .NET form"
                              (TypeText.mono
                                  (scheme.Variables
                                   |> List.map (fun variable -> variable.Id, variable)
                                   |> Map.ofList)
                                  kind)
                              [] ]
                    | _ -> problems

                add name $"{context.Source.Id.Package} {dotted context.Source.Id.Name}.{name.Value}" scheme problems
            | CustomType(_, _, first :: _) when isForeign ->
                report
                    "R016"
                    first.Range
                    "type or signature without a definition"
                    $"constructor '{first.Value.Name.Value}'"
                    []
                |> ignore
            | PortDeclaration(name, written) ->
                let scheme, problems = declared.Annotation written

                let shown =
                    TypeText.mono (
                        scheme.Variables
                        |> List.map (fun variable -> variable.Id, variable)
                        |> Map.ofList
                    )

                let problems =
                    if not problems.IsEmpty then
                        problems
                    elif header.Kind <> ModuleKind.Port then
                        [ report "R011" declaration.Range "port module" "ordinary module" [] ]
                    else
                        let payloads =
                            context.PortRules |> List.choose (fun rule -> portPayload rule scheme.Body)

                        match payloads with
                        | [] -> [ report "R011" written.Range "supported port shape" (shown scheme.Body) [] ]
                        | payload :: _ when serialisable payload -> []
                        | payload :: _ ->
                            [ report "R011" written.Range "closed serialisable port payload" (shown payload) [] ]

                add name $"port:{name.Value}" scheme problems
            | _ -> ()

    let exports (values: Set<string>) : ExportSelection =
        let everything =
            { Values = Set.union values (Set.ofSeq statics.Keys)
              Types =
                declared.Types
                |> Map.toList
                |> List.map (fun (name, info) -> name.Name, isOpen info.Shape)
                |> Map.ofList
              Operators = Set.ofSeq resolvedOperators.Keys }

        match tree.Header.Value.Exposing.Value with
        | ExposeAll ->
            { everything with
                Values =
                    everything.Values
                    |> Set.filter (fun name -> not (context.AddedValues.ContainsKey name)) }
        | Explicit items ->
            let seen = Dictionary<string, Identifier>()

            let once (name: Identifier) =
                match seen.TryGetValue name.Value with
                | true, first -> duplicate "name exposed once" name first |> ignore
                | _ -> seen[name.Value] <- name

            let missing kind (name: Identifier) damage =
                if List.isEmpty damage && unknownBindings.IsEmpty then
                    report "R001" name.Range $"{kind} declared in this module" $"unknown {kind} '{name.Value}'" []
                    |> ignore

            let mutable chosen =
                { Values = Set.empty
                  Types = Map.empty
                  Operators = Set.empty }

            for item in items do
                match item.Value with
                | ExposedValue name ->
                    once name
                    mentionOne name (OriginKey.Value(own name.Value))

                    if everything.Values.Contains name.Value then
                        chosen <-
                            { chosen with
                                Values = chosen.Values.Add name.Value }
                    else
                        missing "value" name (damagedValue name.Value)
                | ExposedOperator name ->
                    once name
                    mentionOne name (OriginKey.Operator(own name.Value))

                    if everything.Operators.Contains name.Value then
                        chosen <-
                            { chosen with
                                Operators = chosen.Operators.Add name.Value }
                    else
                        missing "operator" name (damagedOperator name.Value)
                | ExposedType(name, constructors) ->
                    once name
                    mentionOne name (OriginKey.Type(own name.Value))

                    match Map.tryFind (own name.Value) declared.Types with
                    | None -> missing "type" name (damagedType name.Value)
                    | Some info ->
                        chosen <-
                            { chosen with
                                Types = chosen.Types.Add(name.Value, constructors && isOpen info.Shape) }

                        match info.Shape with
                        | TypeShape.Union cases ->
                            if constructors then
                                for case in cases do
                                    chosen <-
                                        { chosen with
                                            Values = chosen.Values.Add case.Name.Name }
                        | TypeShape.Alias body ->
                            if constructors then
                                let kindOf =
                                    match body with
                                    | Type.Record _ -> "record alias"
                                    | _ -> "type alias"

                                report "R013" item.Range "custom union type" $"{kindOf} '{name.Value}'" []
                                |> ignore

                            if
                                statics.ContainsKey name.Value
                                && (match statics[name.Value].Kind with
                                    | ValueKind.RecordConstructor _ -> true
                                    | _ -> false)
                            then
                                chosen <-
                                    { chosen with
                                        Values = chosen.Values.Add name.Value }
                        | TypeShape.Opaque
                        | TypeShape.Intrinsic -> ()

            chosen

    let origins () =
        let place (range: SourceRange) message origin =
            origin,
            { Path = path
              Range = range
              Message = message
              Origin = Some origin }

        Map.ofList
            [ for declaration in List.rev tree.Declarations do
                  match declaration.Value with
                  | ValueDeclaration(Named(name, _), _)
                  | PortDeclaration(name, _)
                  | TypeAnnotation(name, _) -> place name.Range "Value declared here." (OriginKey.Value(own name.Value))
                  | TypeAlias(name, _, _) -> place name.Range "Type declared here." (OriginKey.Type(own name.Value))
                  | CustomType(name, _, cases) ->
                      place name.Range "Type declared here." (OriginKey.Type(own name.Value))

                      for case in cases do
                          place
                              case.Value.Name.Range
                              "Value declared here."
                              (OriginKey.Value(own case.Value.Name.Value))
                  | InfixDeclaration(_, _, name, _) ->
                      place name.Range "Operator declared here." (OriginKey.Operator(own name.Value))
                  | _ -> ()
              for KeyValue(name, (info, written)) in declared.Constructors do
                  match info.Kind with
                  | ValueKind.RecordConstructor _ ->
                      place written.Range "Value declared here." (OriginKey.Value(own name))
                  | _ -> () ]

    /// The names that definitions do not cover.
    let declarations () =
        let name = tree.Header.Value.Name

        mentions.Add
            { Range = name.Range
              Meaning = Meaning.Home context.Source.Id
              Declares = true
              IsField = false }

        for declaration in tree.Declarations do
            match declaration.Value with
            | TypeAlias(name, _, _) -> declares name (Meaning.Global(OriginKey.Type(own name.Value)))
            | CustomType(name, _, cases) ->
                declares name (Meaning.Global(OriginKey.Type(own name.Value)))

                for case in cases do
                    declares case.Value.Name (Meaning.Global(OriginKey.Value(own case.Value.Name.Value)))
            | PortDeclaration(name, _) -> declares name (Meaning.Global(OriginKey.Value(own name.Value)))
            | TypeAnnotation(name, _) when isForeign -> declares name (Meaning.Global(OriginKey.Value(own name.Value)))
            | InfixDeclaration(_, _, name, _) -> declares name (Meaning.Global(OriginKey.Operator(own name.Value)))
            | _ -> ()

    member _.Run() : StageResult<ResolvedModule> =
        declarations ()
        headerAndPorts ()
        let groups, scope = definitions true Map.empty tree.Declarations
        let selected = exports (scope |> Map.keys |> Set.ofSeq)

        { Value =
            { Context = context
              Surface = surface context.Source.Id tree
              Exports = selected
              Types = declared.Types
              Operators = resolvedOperators |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
              StaticValues = statics |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
              Origins = origins ()
              Groups = groups
              Mentions = mentions.ToArray() }
          Diagnostics = diagnostics.All }

let run context tree = Resolver(context, tree).Run()
