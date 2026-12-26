/// Answers an editor's questions about a project. Nothing here changes the project, and places are offsets in the text.
module DotElm.Compiler.Checking.Editing

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Text.RegularExpressions
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

type Place = { Source: SourceFile; Range: SourceRange }
[<RequireQualifiedAccess>]
type Kind =
    | Value
    | Function
    | Type
    | Constructor
    | Field
    | Module
type Item = { Name: string; Kind: Kind; Detail: string }
/// `Whole` is the declaration, and `Range` its name.
type Outline = { Name: string; Kind: Kind; Whole: SourceRange; Range: SourceRange; Inside: Outline list }

/// A thing that names stand for, in the whole project. A record alias and its constructor are one thing.
[<RequireQualifiedAccess>]
type private Symbol =
    | Local of ModuleId * BindingId
    | Global of OriginKey
    | Home of ModuleId

type internal View = { Source: SourceFile; Report: ParseReport; Found: Candidate option; Mentions: Mention array }

let private dotted (parts: string list) = String.Join(".", parts)
let private nameOf key =
    match key with
    | OriginKey.Value name
    | OriginKey.Type name
    | OriginKey.Operator name -> name
let private has offset (range: SourceRange) = range.Start.Offset <= offset && offset <= range.End.Offset
let private isUpper (name: string) = name <> "" && Char.IsUpper name[0]
let private isFunction kind =
    match kind with
    | Type.Function _ -> true
    | _ -> false

let private viewOf source (report: ParseReport, found: Candidate option) = {
    Source = source
    Report = report
    Found = found
    Mentions =
        match found with
        | None -> [||]
        // A type can be read twice, and then its names are found twice.
        | Some found ->
            found.Resolved.Mentions
            |> Seq.distinctBy _.Range.Start.Offset
            |> Seq.sortBy _.Range.Start.Offset
            |> Array.ofSeq
}

/// The smallest expression around an offset, and the names that can be used there, innermost first.
let private around offset (groups: BindingGroup<Type> list) : Expr<Type> option * (Binder * Type) list =
    let rec bound (pattern: Pattern<Type>) =
        match pattern.Form with
        | PatternForm.Bind binder -> [ binder, pattern.Type ]
        | PatternForm.Constructor(_, items)
        | PatternForm.Tuple items -> List.collect bound items
        | PatternForm.Cons(head, tail) -> bound head @ bound tail
        | PatternForm.Record fields ->
            let kinds =
                match pattern.Type with
                | Type.Record(kinds, _) -> kinds
                | _ -> Map.empty
            [ for name, binder in fields -> binder, Map.tryFind name kinds |> Option.defaultValue (Type.Poison []) ]
        | PatternForm.Alias(inner, binder) -> (binder, pattern.Type) :: bound inner
        | PatternForm.Wildcard
        | PatternForm.Literal _
        | PatternForm.Unit
        | PatternForm.Nil
        | PatternForm.Broken _ -> []
    let headNames (binding: Binding<Type>) =
        match binding.Head with
        | BindingHead.Function(binder, arguments) -> [
            binder,
            (arguments, binding.Body.Type) ||> List.foldBack (fun argument rest -> Type.Function(argument.Type, rest))
          ]
        | BindingHead.Destructure pattern -> bound pattern
    let definitions (groups: BindingGroup<Type> list) names =
        let all = groups |> List.collect _.Bindings
        let names = List.collect headNames all @ names
        names,
        all
        |> List.tryPick (fun binding ->
            if not (has offset binding.Range) then
                None
            else
                let arguments =
                    match binding.Head with
                    | BindingHead.Function(_, arguments) -> arguments
                    | _ -> []
                if has offset binding.Body.Range || not arguments.IsEmpty then
                    Some(binding.Body, List.collect bound arguments @ names)
                else
                    None)
    let rec go (code: Expr<Type>) names =
        let inside names (items: Expr<Type> list) =
            items |> List.tryFind (fun item -> has offset item.Range) |> Option.map (fun item -> item, names)
        let next =
            match code.Form with
            | ExprForm.Tuple items
            | ExprForm.List items -> inside names items
            | ExprForm.Record fields
            | ExprForm.Update(_, fields) -> inside names (List.map snd fields)
            | ExprForm.Access(target, _)
            | ExprForm.Negate target -> inside names [ target ]
            | ExprForm.Apply(head, items) -> inside names (head :: items)
            | ExprForm.Infix(_, left, right) -> inside names [ left; right ]
            | ExprForm.If(condition, yes, no) -> inside names [ condition; yes; no ]
            | ExprForm.Lambda(arguments, body) -> inside (List.collect bound arguments @ names) [ body ]
            | ExprForm.Let(groups, body) ->
                let names, found = definitions groups names
                match found with
                | Some(body, names) when has offset body.Range -> Some(body, names)
                | _ -> inside names [ body ]
            | ExprForm.Case(subject, branches) ->
                match inside names [ subject ] with
                | Some found -> Some found
                | None -> branches |> List.tryPick (fun (pattern, body) -> inside (bound pattern @ names) [ body ])
            | ExprForm.Value _
            | ExprForm.Literal _
            | ExprForm.Unit
            | ExprForm.Accessor _ -> None
        match next with
        | Some(next, names) -> go next names
        | None -> Some code, names
    match definitions groups [] with
    | names, Some(body, inner) -> if has offset body.Range then go body inner else None, inner
    | names, None -> None, names

/// The checker forgets about variables that nothing constrains.
let private variableOf (found: Candidate) id =
    match found.Variables.TryGetValue id with
    | true, variable -> variable
    | _ -> { Id = id; Constraint = Constraint.Any; RecordOnly = false }
let private writtenAll found kinds =
    TypeText.monoAll
        (kinds |> List.map Types.mentioned |> Set.unionMany |> Seq.map (fun id -> id, variableOf found id) |> Map.ofSeq)
        kinds
let private written found kind = writtenAll found [ kind ] |> List.head
/// A local definition's type can also have variables of what is around it.
let private writtenScheme found (scheme: Scheme) =
    let own = scheme.Variables |> List.map (fun item -> item.Id, item) |> Map.ofList
    let all =
        Types.mentioned scheme.Body
        |> Seq.map (fun id ->
            id,
            (match Map.tryFind id own with
             | Some item -> item
             | None -> variableOf found id))
    TypeText.mono (Map.ofSeq all) scheme.Body

/// A value or function, with conditions or without.
let private (|Defines|_|) declaration =
    match declaration with
    | ValueDeclaration(Named(name, arguments), _)
    | ConditionedValue(Named(name, arguments), _, _) -> Some(name, arguments)
    | _ -> None

/// A declaration as `look` shows it.
type Declared = { Item: Outline; Type: string; Doc: string option }

/// What was worked out about modules that are still the very same. Nothing here may hold on to the older answers, or
/// every version of the project would stay in memory.
let private carried (now: Map<ModuleId, CheckedModule>) before : ConcurrentDictionary<ModuleId, Lazy<'a>> =
    match before with
    | None -> ConcurrentDictionary()
    | Some(modules: Map<ModuleId, CheckedModule>, known: ConcurrentDictionary<ModuleId, Lazy<'a>>) ->
        let same (item: Collections.Generic.KeyValuePair<ModuleId, Lazy<'a>>) =
            match Map.tryFind item.Key now, Map.tryFind item.Key modules with
            | Some a, Some b -> obj.ReferenceEquals(a, b)
            | _ -> false
        ConcurrentDictionary(Seq.filter same known)

/// Answers about one state of a project. What it works out for one question, it keeps for the next. `before` are the
/// answers about an earlier state, whose work is used again for every module that was not checked again since.
type Answers(snapshot: Session.Snapshot, application: string, ?before: Answers) =
    let sources = Session.sources snapshot
    let modules = Session.modules snapshot
    let views = before |> Option.map (fun it -> it.Modules, it.Views) |> carried modules
    let declared = before |> Option.map (fun it -> it.Modules, it.Known) |> carried modules
    let view id =
        match Map.tryFind id sources with
        | None -> None
        | Some source ->
            Some (views.GetOrAdd(id, fun _ -> lazy (viewOf source (Session.examine snapshot source)))).Value
    let origin key = Session.origin snapshot key

    let symbolOf home meaning =
        match meaning with
        | Meaning.Local id -> Symbol.Local(home, id)
        | Meaning.Home id -> Symbol.Home id
        | Meaning.Global(OriginKey.Value name as key) ->
            match origin key, origin (OriginKey.Type name) with
            | Some value, Some kind when value.Range = kind.Range -> Symbol.Global(OriginKey.Type name)
            | _ -> Symbol.Global key
        | Meaning.Global key -> Symbol.Global key

    /// The name at an offset. Between two names that touch, the second is meant.
    let mentionAt (view: View) offset =
        view.Mentions
        |> Array.filter (fun item -> has offset item.Range)
        |> Array.sortBy (fun item -> item.Range.End.Offset = offset)
        |> Array.tryHead
    let at id offset =
        view id
        |> Option.bind (fun view ->
            mentionAt view offset |> Option.map (fun mention -> view, mention, symbolOf id mention.Meaning))

    /// The application's modules that can name something, and always its own.
    let places symbol =
        match symbol with
        | Symbol.Local(id, _) -> [ id ]
        | Symbol.Global key ->
            let home = (nameOf key).Module in
            home :: (Session.importers snapshot home |> List.filter (fun id -> id.Package = application && id <> home))
        | Symbol.Home home ->
            home :: (Session.importers snapshot home |> List.filter (fun id -> id.Package = application && id <> home))
    /// What each module names, made once, because a question about one name must not look at all the others.
    let named = ConcurrentDictionary<ModuleId, Lazy<View * Dictionary<Symbol, Mention array>>>()
    let namedIn id =
        view id
        |> Option.map (fun view ->
            let index () =
                view,
                view.Mentions
                |> Array.groupBy (fun item -> symbolOf id item.Meaning)
                |> Seq.map Collections.Generic.KeyValuePair
                |> Dictionary
            named.GetOrAdd(id, (fun _ -> lazy (index ()))).Value)
    let mentionsOf symbol =
        places symbol
        |> Array.ofList
        |> Array.Parallel.choose namedIn
        // Also a module without it: if it cannot be read completely, the name may be in the rest of it.
        |> Array.map (fun (view, found) ->
            match found.TryGetValue symbol with
            | true, items -> view, items
            | _ -> view, [||])

    let declaration symbol : Place option =
        match symbol with
        | Symbol.Global key ->
            origin key
            |> Option.bind (fun place ->
                Map.tryFind (nameOf key).Module sources
                |> Option.map (fun source -> { Source = source; Range = place.Range }))
        | Symbol.Local(id, _)
        | Symbol.Home id ->
            view id
            |> Option.bind (fun view ->
                view.Mentions
                |> Array.tryFind (fun item -> item.Declares && symbolOf id item.Meaning = symbol)
                |> Option.map (fun item -> { Source = view.Source; Range = item.Range }))

    let schemeOf (name: GlobalName) =
        view name.Module
        |> Option.bind _.Found
        |> Option.bind (fun found ->
            match Map.tryFind name.Name found.Resolved.StaticValues with
            | Some info -> Some(TypeText.scheme info.Scheme)
            | None ->
                snd (around -1 found.Groups)
                |> List.tryPick (fun (binder, kind) ->
                    if binder.Global <> Some name then
                        None
                    else
                        Some(
                            match found.Schemes.TryGetValue binder.Id with
                            | true, scheme -> writtenScheme found scheme
                            | _ -> written found kind
                        )))

    /// What a function requires and ensures, as it is written.
    let conditionsOf (name: GlobalName) : string list =
        match view name.Module, Session.report snapshot name.Module |> Option.bind _.Tree with
        | Some home, Some tree ->
            tree.Declarations
            |> List.tryPick (fun declaration ->
                match declaration.Value with
                | ConditionedValue(Named(defined, _), conditions, _) when defined.Value = name.Name ->
                    conditions
                    |> List.map (fun condition ->
                        home.Source.Text.Substring(
                            condition.Range.Start.Offset,
                            condition.Range.End.Offset - condition.Range.Start.Offset
                        ))
                    |> Some
                | _ -> None)
            |> Option.defaultValue []
        | _ -> []

    /// The comment that documents what is declared at a place.
    let documentation (place: Place) =
        Session.report snapshot place.Source.Id
        |> Option.bind _.Tree
        |> Option.bind (fun tree ->
            let text = place.Source.Text
            let line = text.LastIndexOf('\n', max 0 (place.Range.Start.Offset - 1)) + 1
            tree.Comments
            |> List.tryPick (fun comment ->
                let stop = comment.Range.End.Offset
                if
                    comment.Value.Kind = DocumentationComment
                    && stop <= line
                    && String.IsNullOrWhiteSpace(text.Substring(stop, line - stop))
                then
                    Some(
                        (text
                            .Substring(comment.Range.Start.Offset, stop - comment.Range.Start.Offset)
                            .Trim()
                            .Replace("{-|", "")
                            .Replace("-}", ""))
                            .Trim()
                    )
                else
                    None))

    let typeText (name: GlobalName) =
        view name.Module
        |> Option.bind _.Found
        |> Option.bind (fun found -> Map.tryFind name found.Resolved.Types)
        |> Option.map (fun info ->
            let variables = info.Parameters |> List.map (fun item -> item.Id, item) |> Map.ofList
            let parameters = info.Parameters |> List.map (fun item -> Type.Variable item.Id)
            let write rest =
                let all = TypeText.monoAll variables (parameters @ rest)
                let head = String.Join(" ", name.Name :: List.truncate parameters.Length all)
                head, List.skip parameters.Length all
            match info.Shape with
            | TypeShape.Alias body ->
                let head, rest = write [ body ]
                $"type alias {head} = {rest.Head}"
            | TypeShape.Union cases ->
                let head, _ = write []
                $"""type {head} = {String.Join(" | ", cases |> List.map _.Name.Name)}"""
            | TypeShape.Opaque
            | TypeShape.Intrinsic -> $"type {fst (write [])}")

    member _.Source id = Map.tryFind id sources

    member _.Conditions name = conditionsOf name

    member _.Definition(id, offset) : Place option =
        at id offset |> Option.bind (fun (_, _, symbol) -> declaration symbol)

    /// Every place in the application that names the same thing.
    member _.References(id, offset, withDeclaration) : Place list =
        match at id offset with
        | None -> []
        | Some(_, _, symbol) -> [
            for view, found in mentionsOf symbol do
                for item in found do
                    if withDeclaration || not item.Declares then { Source = view.Source; Range = item.Range }
          ]

    /// What is at an offset: Elm code that shows its type, what documents it, and the place this is about.
    member _.Hover(id, offset) : (string * string option * SourceRange) option =
        match at id offset with
        | Some(view, mention, symbol) ->
            let documented = declaration symbol |> Option.bind documentation
            let text =
                match mention.Meaning, symbol with
                | Meaning.Global(OriginKey.Value name), Symbol.Global(OriginKey.Value _) ->
                    schemeOf name
                    |> Option.map (fun kind ->
                        let conditions = conditionsOf name |> String.concat "\n"
                        name.Name.Replace("$invariant/", "")
                        + " : "
                        + kind
                        + (if conditions = "" then "" else "\n\n" + conditions))
                | _, Symbol.Global(OriginKey.Operator name) ->
                    view.Found
                    |> Option.bind (fun found ->
                        let functions = [
                            for KeyValue(_, dependency) in found.Resolved.Context.Dependencies do
                                match dependency with
                                | Dependency.Ready contract -> contract.Operators
                                | _ -> ()
                        ]
                        functions |> List.tryPick (fun all -> all.Values |> Seq.tryFind (fun item -> item.Name = name)))
                    |> Option.map (fun info -> $"({name.Name}) : {TypeText.scheme info.Function.Scheme}")
                | _, Symbol.Global(OriginKey.Type name)
                | _, Symbol.Global(OriginKey.Value name) -> typeText name
                | _, Symbol.Home home -> Some $"module {dotted home.Name}"
                | _, Symbol.Local(_, binding) ->
                    view.Found
                    |> Option.bind (fun found ->
                        match found.Schemes.TryGetValue binding with
                        | true, scheme -> Some(writtenScheme found scheme)
                        | _ ->
                            let names = snd (Deep.run (fun () -> around offset found.Groups))
                            names
                            |> List.tryPick (fun (binder, kind) ->
                                if binder.Id = binding then Some(written found kind) else None))
                    |> Option.map (fun kind ->
                        $"{view.Source.Text.Substring(mention.Range.Start.Offset, mention.Range.End.Offset - mention.Range.Start.Offset)} : {kind}")
            text |> Option.map (fun text -> text, documented, mention.Range)
        | None ->
            view id
            |> Option.bind _.Found
            |> Option.bind (fun found ->
                fst (Deep.run (fun () -> around offset found.Groups))
                |> Option.map (fun code -> written found code.Type, None, code.Range))

    /// A file's declarations, in order. The annotation of a value belongs to it.
    member _.Outline id : Outline list =
        match Session.report snapshot id |> Option.bind _.Tree with
        | None -> []
        | Some tree ->
            let mutable invariants = Map.empty
            let rec read (items: Located<Declaration> list) =
                match items with
                | [] -> []
                | first :: rest ->
                    let one (name: Identifier) kind start inside = {
                        Name = name.Value
                        Kind = kind
                        Whole = { Start = start; End = first.Range.End }
                        Range = name.Range
                        Inside = inside
                    }
                    match first.Value, rest with
                    | TypeAnnotation(name, _), ({ Value = Defines(defined, arguments) } as next) :: rest when
                        defined.Value = name.Value
                        ->
                        {
                            Name = name.Value
                            Kind = (if arguments.IsEmpty then Kind.Value else Kind.Function)
                            Whole = { Start = first.Range.Start; End = next.Range.End }
                            Range = defined.Range
                            Inside = []
                        }
                        :: read rest
                    | (TypeAnnotation(name, _) | PortDeclaration(name, _)), _ ->
                        one name Kind.Function first.Range.Start [] :: read rest
                    | Defines(name, arguments), _ ->
                        one name (if arguments.IsEmpty then Kind.Value else Kind.Function) first.Range.Start []
                        :: read rest
                    | TypeAlias(name, _, _), _ -> one name Kind.Type first.Range.Start [] :: read rest
                    | CustomType(name, _, cases), _ ->
                        let cases =
                            cases
                            |> List.map (fun case -> {
                                Name = case.Value.Name.Value
                                Kind = Kind.Constructor
                                Whole = case.Range
                                Range = case.Value.Name.Range
                                Inside = []
                            })
                        one name Kind.Type first.Range.Start cases :: read rest
                    | InvariantDeclaration(target, _, _), _ ->
                        let number = (Map.tryFind target.Value invariants |> Option.defaultValue 0) + 1
                        invariants <- invariants.Add(target.Value, number)
                        one
                            { Value = target.Value + ".invariant" + string number; Range = first.Range }
                            Kind.Function
                            first.Range.Start
                            []
                        :: read rest
                    | (InfixDeclaration _ | ValueDeclaration _ | ConditionedValue _), _ -> read rest
            read tree.Declarations

    member internal _.Modules = modules
    member internal _.Views = views
    member internal _.Known = declared

    /// Every declaration of a module, those inside others too, with its type and what documents it.
    member this.Declared id : Declared list =
        let find () = [
            for item in this.Outline id do
                for item in item :: item.Inside do
                    let text, doc =
                        match this.Hover(id, item.Range.Start.Offset) with
                        | Some(text, doc, _) -> text, doc
                        | None -> "", None
                    { Item = item; Type = text; Doc = doc }
        ]
        declared.GetOrAdd(id, (fun _ -> lazy (find ()))).Value

    /// The application's declarations with these letters in their names.
    member this.Search(text: string) : (SourceFile * Outline) list = [
        for KeyValue(id, source) in sources do
            if id.Package = application then
                for item in this.Outline id do
                    for item in item :: item.Inside do
                        if item.Name.Contains(text, StringComparison.OrdinalIgnoreCase) then source, item
    ]

    /// The modules this one imports, in order, by their full names.
    member _.Imports id : string list =
        match Session.report snapshot id |> Option.bind _.Tree with
        | None -> []
        | Some tree -> tree.Imports |> List.map (fun item -> dotted item.Value.Name.Value)

    /// The other modules whose names this module uses, whatever it imports.
    member _.Uses id : string list =
        match view id with
        | None -> []
        | Some view ->
            view.Mentions
            |> Array.choose (fun item ->
                match item.Meaning with
                | Meaning.Global key when (nameOf key).Module <> id -> Some(dotted (nameOf key).Module.Name)
                | Meaning.Home home when home <> id -> Some(dotted home.Name)
                | _ -> None)
            |> Array.distinct
            |> Array.sort
            |> List.ofArray

    /// The modules that import this one.
    member _.Importers id : ModuleId list = Session.importers snapshot id

    /// This module and everything that would have to be checked again if it changed.
    member _.Affected id : ModuleId list =
        let rec grow seen =
            function
            | [] -> seen
            | next ->
                let more =
                    next
                    |> List.collect (Session.importers snapshot)
                    |> List.filter (fun item -> not (Set.contains item seen))
                grow (Set.union seen (Set.ofList more)) more
        grow (Set.ofList [ id ]) [ id ] |> Set.toList |> List.sortBy (fun (item: ModuleId) -> dotted item.Name)

    /// What can be written at an offset. The file may be in the middle of a change: the unfinished word is taken to be a
    /// name, so that all around it can be read.
    member _.Complete(id, offset) : Item list =
        match Map.tryFind id sources with
        | None -> []
        | Some source ->
            let text = source.Text
            let isWord letter = Char.IsLetterOrDigit letter || letter = '_'
            let mutable start = offset
            while start > 0 && isWord text[start - 1] do
                start <- start - 1
            let mutable stop = offset
            while stop < text.Length && isWord text[stop] do
                stop <- stop + 1
            let line =
                text.Substring(
                    text.LastIndexOf('\n', max 0 (start - 1)) + 1 |> min start,
                    start - (text.LastIndexOf('\n', max 0 (start - 1)) + 1 |> min start)
                )
            let examined =
                lazy
                    (snd (
                        Session.examine snapshot {
                            source with
                                Text = text.Substring(0, start) + "completion" + text.Substring stop
                        }
                    ))
            let valueItem (info: ValueInfo) =
                let kind =
                    if isUpper info.Name.Name then Kind.Constructor
                    elif isFunction info.Scheme.Body then Kind.Function
                    else Kind.Value
                { Name = info.Name.Name; Kind = kind; Detail = TypeText.scheme info.Scheme }
            let typeItem name = { Item.Name = name; Kind = Kind.Type; Detail = "" }
            let contract id =
                match Session.dependency snapshot id with
                | Some(Dependency.Ready contract) -> Some contract
                | _ -> None
            let all (contract: Interface) =
                [
                    for item in contract.Values.Values do
                        valueItem item
                ]
                @ [
                    for name in contract.Types.Keys do
                        typeItem name
                ]
            let imports (found: Candidate) =
                let context = found.Resolved.Context
                let written =
                    match (Session.report snapshot id |> Option.bind _.Tree) with
                    | Some tree -> tree.Imports |> List.map _.Value
                    | None -> []
                [
                    for item in context.Defaults @ written do
                        match Map.tryFind item.Name.Value context.VisibleModules |> Option.bind contract with
                        | Some contract ->
                            (match item.Alias with
                             | Some alias -> alias.Value
                             | None -> dotted item.Name.Value),
                            item.Exposing,
                            contract
                        | None -> ()
                ]
            let modules () =
                match examined.Value with
                | Some found -> [
                    for name in found.Resolved.Context.VisibleModules.Keys do
                        { Item.Name = dotted name; Kind = Kind.Module; Detail = "" }
                  ]
                | None -> []
            let exposing = Regex.Match(line, @"^import\s+([\w.]+)(\s+as\s+\w+)?\s+exposing\s*\(")
            let distinct items = items |> List.distinctBy (fun (item: Item) -> item.Name)
            if exposing.Success then
                examined.Value
                |> Option.bind (fun found ->
                    Map.tryFind
                        (List.ofArray (exposing.Groups[1].Value.Split '.'))
                        found.Resolved.Context.VisibleModules)
                |> Option.bind contract
                |> Option.map all
                |> Option.defaultValue []
            elif Regex.IsMatch(line, @"^import\s+[\w.]*$") then
                let before = line.Substring(line.LastIndexOf ' ' + 1)
                modules ()
                |> List.filter _.Name.StartsWith(before, StringComparison.Ordinal)
                |> List.map (fun item -> { item with Name = item.Name.Substring before.Length })
            else
                match examined.Value with
                | None -> []
                | Some found when start > 0 && text[start - 1] = '.' ->
                    let qualifier = Regex.Match(line, @"(?<![\w.])(\p{Lu}\w*(?:\.\p{Lu}\w*)*)\.$")
                    if qualifier.Success then
                        let before = qualifier.Groups[1].Value + "."
                        [
                            for name, _, contract in imports found do
                                if name + "." = before then
                                    yield! all contract
                                elif name.StartsWith(before, StringComparison.Ordinal) then
                                    { Name = name.Substring before.Length; Kind = Kind.Module; Detail = "" }
                        ]
                        |> distinct
                    else
                        match fst (Deep.run (fun () -> around start found.Groups)) with
                        | Some { Form = ExprForm.Access({ Type = Type.Record(fields, _) }, _) } ->
                            let kinds = writtenAll found (List.ofSeq fields.Values)
                            List.zip (List.ofSeq fields.Keys) kinds
                            |> List.map (fun (name, kind) -> { Name = name; Kind = Kind.Field; Detail = kind })
                        | _ -> []
                | Some found ->
                    let names: (Binder * Type) list = snd (Deep.run (fun () -> around start found.Groups))
                    [
                        for binder, kind in names do
                            if binder.Name <> "completion" then
                                {
                                    Item.Name = binder.Name
                                    Kind = (if isFunction kind then Kind.Function else Kind.Value)
                                    Detail =
                                        (match found.Schemes.TryGetValue binder.Id with
                                         | true, scheme -> writtenScheme found scheme
                                         | _ -> written found kind)
                                }
                        for info in found.Resolved.StaticValues.Values do
                            valueItem info
                        for KeyValue(name, _) in found.Resolved.Types do
                            typeItem name.Name
                        for name, exposing, contract in imports found do
                            { Item.Name = name; Kind = Kind.Module; Detail = "" }
                            match exposing |> Option.map _.Value with
                            | None -> ()
                            | Some ExposeAll -> yield! all contract
                            | Some(Explicit items) ->
                                for item in items do
                                    match item.Value with
                                    | ExposedValue name ->
                                        match Map.tryFind name.Value contract.Values with
                                        | Some info -> valueItem info
                                        | None -> ()
                                    | ExposedOperator _ -> ()
                                    | ExposedType(name, constructors) ->
                                        typeItem name.Value
                                        match Map.tryFind name.Value contract.Types |> Option.map _.Shape with
                                        | Some(TypeShape.Union cases) when constructors ->
                                            for case in cases do
                                                match Map.tryFind case.Name.Name contract.Values with
                                                | Some info -> valueItem info
                                                | None -> ()
                                        | Some(TypeShape.Alias _) ->
                                            match Map.tryFind name.Value contract.Values with
                                            | Some info -> valueItem info
                                            | None -> ()
                                        | _ -> ()
                    ]
                    |> distinct

    /// The name at an offset, if it can be given another.
    member _.Renamable(id, offset) : Result<SourceRange, string> =
        match at id offset with
        | None -> Error "There is no name here that can be changed."
        | Some(_, mention, symbol) ->
            match symbol with
            | Symbol.Home _ -> Error "A module is named by its file. Move the file to rename it."
            | Symbol.Global(OriginKey.Operator _) -> Error "Operators cannot be renamed."
            | Symbol.Global key when (nameOf key).Module.Package <> application ->
                Error $"{(nameOf key).Name} belongs to {(nameOf key).Module.Package}."
            | _ -> Ok mention.Range

    /// Everything to replace so that a thing gets another name, or why that would change what the program means.
    member this.Rename(id, offset, name: string) : Result<Place list, string> =
        this.Renamable(id, offset)
        |> Result.bind (fun _ ->
            let _, _, symbol = (at id offset).Value
            let found = mentionsOf symbol
            let old =
                let view, items = found |> Array.find (fun (_, items) -> items.Length > 0) in
                view.Source.Text.Substring(
                    items[0].Range.Start.Offset,
                    items[0].Range.End.Offset - items[0].Range.Start.Offset
                )
            let damaged = found |> Array.tryFind (fun (view, _) -> not view.Report.Errors.IsEmpty)
            if not (Regex.IsMatch(name, @"^\p{L}[\p{L}\p{Nd}_]*$")) || isUpper name <> isUpper old then
                let first = if isUpper old then "a capital" else "a small"
                Error
                    $"'{name}' cannot replace '{old}': a name here is letters, digits and _, starting with {first} letter."
            elif damaged.IsSome then
                Error $"{(fst damaged.Value).Source.Path} cannot be read completely. Correct its syntax first."
            elif found |> Array.exists (fun (_, items) -> items |> Array.exists _.IsField) then
                Error $"'{old}' is also a field's name in a pattern here."
            else
                let places = [
                    for view, items in found do
                        for item in items -> { Source = view.Source; Range = item.Range }
                ]
                let changed =
                    places
                    |> List.groupBy _.Source
                    |> List.map (fun (source, places) ->
                        let text = Text.StringBuilder source.Text
                        for place in places |> List.sortByDescending _.Range.Start.Offset do
                            text.Remove(place.Range.Start.Offset, old.Length).Insert(place.Range.Start.Offset, name)
                            |> ignore
                        { source with Text = text.ToString() })
                let after, reply = Session.update 0L (changed |> List.map Session.Replace) snapshot
                let answers = Answers(after, application)
                // Every name must still stand for what it did. Otherwise the new one hides something, or is hidden.
                let renamed symbol' =
                    match symbol', symbol with
                    | Symbol.Global key, _ when symbol' = symbol ->
                        let moved = { nameOf key with Name = name }
                        Symbol.Global(
                            match key with
                            | OriginKey.Value _ -> OriginKey.Value moved
                            | OriginKey.Type _ -> OriginKey.Type moved
                            | OriginKey.Operator _ -> OriginKey.Operator moved
                        )
                    | _ -> symbol'
                let same =
                    found
                    |> Array.forall (fun (view, _) ->
                        answers.Meanings view.Source.Id = (view.Mentions
                                                           |> Array.map (fun item ->
                                                               renamed (symbolOf view.Source.Id item.Meaning))))
                if not same then
                    Error $"'{name}' already means something where '{old}' is used."
                elif reply.Diagnostics.Length > (Session.diagnostics snapshot).Length then
                    Error $"This would be an error: {(Diagnostics.text reply.Diagnostics).Split('\n')[0]}"
                else
                    Ok places)

    member private _.Meanings id =
        match view id with
        | Some view -> view.Mentions |> Array.map (fun item -> symbolOf id item.Meaning)
        | None -> [||]
