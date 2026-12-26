/// The pinned library sources, and the small trusted part of them that Elm cannot check: what the JavaScript promises.
/// Everything the compiler knows about particular libraries comes from the texts given here.
module DotElm.Compiler.Checking.Bootstrap

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open DotElm.Compiler
open DotElm.Compiler.Checking

type private Package = {
    /// Pinned, with its JavaScript replaced by reviewed signatures. Any other may contain foreign modules.
    Pinned: bool
    Exposed: Set<string list>
    /// Written by `dotelm bind`.
    Bound: Set<string list>
    Unavailable: Map<string list, string list>
    Needs: Set<string>
    Sources: Map<ModuleId, SourceFile * Module>
    /// Module -> enclosing declaration -> kernel spelling -> its one signature.
    Views: Map<ModuleId, Map<string, Map<string list, ValueInfo>>>
    /// The values each effect module's header adds to it.
    Added: Map<ModuleId, Map<string, ValueInfo>>
    Gifts: Map<string, Gift>
    Text: string
}

type private Profile = {
    Primitives: Map<Primitive, GlobalName>
    Headers: Map<GlobalName, TypeInfo>
    Defaults: Import list
    PortRules: PortRule list
    PortPayload: PayloadPolicy
    Meanings: Meanings
    Contents: Map<GlobalName, GlobalName>
    Text: string
}

type Catalog = private {
    Profile: Profile
    Packages: Map<string, Package>
    /// Whether the project is itself a library, so that it may have foreign modules.
    IsLibrary: bool
    RepeatedImports: RepeatedImports
    /// The names of the packages that the project may import from. Without a list it is every one there is.
    Listed: Set<string> option
}

let private dotted (parts: string list) = String.Join(".", parts)
let private names (text: string) = List.ofArray (text.Split '.')
let private words (text: string) =
    List.ofArray (text.Split(' ', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries))

// ---- The files themselves

/// One entry: a line that starts at the margin, and the indented lines after it.
type private Entry = { Range: SourceRange; Text: string; Owners: string list; Given: string }

let private entries (text: string) : Entry list =
    let found = ResizeArray<Entry>()
    let mutable offset = 0
    text.Split '\n'
    |> Array.iteri (fun index line ->
        let trimmed = line.Trim()
        if trimmed = "" || trimmed.StartsWith("--", StringComparison.Ordinal) then
            ()
        elif line[0] = ' ' && found.Count > 0 then
            let last = found[found.Count - 1]
            found[found.Count - 1] <-
                if trimmed.StartsWith("in ", StringComparison.Ordinal) then
                    { last with Owners = last.Owners @ words (trimmed.Substring 3) }
                elif trimmed.StartsWith("given ", StringComparison.Ordinal) then
                    { last with Given = trimmed.Substring 5 }
                elif last.Given <> "" && last.Owners.IsEmpty then
                    { last with Given = last.Given + " " + trimmed }
                else
                    { last with Text = last.Text + " " + trimmed }
        else
            let place column = { Offset = offset + column; Line = index + 1; Column = column + 1 }
            found.Add {
                Range = { Start = place 0; End = place (line.TrimEnd().Length) }
                Text = trimmed
                Owners = []
                Given = ""
            }
        offset <- offset + line.Length + 1)
    List.ofSeq found

/// Splits `head : rest`.
let private parted (text: string) =
    match text.IndexOf " : " with
    | -1 -> text, ""
    | at -> text.Substring(0, at).Trim(), text.Substring(at + 3).Trim()

let private parseText (text: string) =
    // Some entries are imports only, and a module needs a declaration.
    match Parser.parseModule ("module Catalog exposing (..)\n" + text + "\nend = ()\n") with
    | Ok tree -> Ok tree
    | Error errors -> Error $"{errors.Head.Found}, where {errors.Head.Expected} should be"

/// Reads a type written with full names only, so that it means the same wherever it is used.
let private scheme (types: Map<string list, TypeInfo>) (text: string) : Result<Scheme, string> =
    parseText $"entry : {text}\nentry = ()\n"
    |> Result.bind (fun tree ->
        let mutable problem = None
        let report _ _ (expected: string) (found: string) _ =
            if problem.IsNone then problem <- Some $"{found}, where {expected} should be"
            "catalog"
        let source = { Id = { Package = ""; Name = [ "Catalog" ] }; Path = ""; Text = text }
        let imported (name: QualifiedName) =
            match Map.tryFind name.Value types with
            | Some info -> Ok info
            | None -> Error [ report "" name.Range "a declared type" $"unknown type '{dotted name.Value}'" [] ]
        let declared = ResolveTypes.declare source tree report imported (fun _ _ -> ())
        let written =
            tree.Declarations
            |> List.pick (fun item ->
                match item.Value with
                | TypeAnnotation(_, kind) -> Some kind
                | _ -> None)
        let found, _, _ = declared.Annotation written
        match problem with
        | Some problem -> Error problem
        | None -> Ok found)

/// Every kernel name used inside each top-level declaration.
let private kernelUses (tree: Module) : Set<string * string list> =
    let found = HashSet<string * string list>()
    for declaration in tree.Declarations do
        match declaration.Value with
        | ValueDeclaration(Named(owner, _), body) ->
            let waiting = Stack<Expression>([ body.Value ])
            let wait (items: Located<Expression> list) =
                for item in items do
                    waiting.Push item.Value
            while waiting.Count > 0 do
                match waiting.Pop() with
                | Reference { Value = "Elm" :: "Kernel" :: _ as name } -> found.Add(owner.Value, name) |> ignore
                | Reference _
                | NumberLiteral _
                | StringLiteral _
                | CharacterLiteral _
                | UnitExpression
                | Accessor _
                | OperatorFunction _ -> ()
                | TupleExpression items
                | ListExpression items -> wait items
                | RecordExpression fields
                | RecordUpdate(_, fields) -> wait (fields |> List.map _.Value.Expression)
                | FieldAccess(inner, _)
                | Negation inner
                | Expression.Lambda(_, inner) -> wait [ inner ]
                | Application(head, items) -> wait (head :: items)
                | OperatorChain(first, rest) -> wait (first :: List.map snd rest)
                | IfExpression(condition, yes, no) -> wait [ condition; yes; no ]
                | LetExpression(declarations, inner) ->
                    wait [ inner ]
                    for item in declarations do
                        match item.Value with
                        | ValueDeclaration(_, inner) -> wait [ inner ]
                        | _ -> ()
                | CaseExpression(subject, branches) -> wait (subject :: (branches |> List.map _.Value.Body))
        | _ -> ()
    Set.ofSeq found

let private variables count = [
    for id in 0 .. count - 1 -> { Id = id; Constraint = Constraint.Any; RecordOnly = false }
]

// ---- Building the catalog

type private Manifest = { Name: string; Version: string; Exposed: string list; Dependencies: (string * string) list }

let private manifest (text: string) =
    use document = JsonDocument.Parse text
    let root = document.RootElement
    let strings (element: JsonElement) = [ for item in element.EnumerateArray() -> item.GetString() ]
    let exposed = root.GetProperty "exposed-modules"
    {
        Name = root.GetProperty("name").GetString()
        Version = root.GetProperty("version").GetString()
        Exposed =
            (if exposed.ValueKind = JsonValueKind.Array then
                 strings exposed
             else
                 [
                     for group in exposed.EnumerateObject() do
                         yield! strings group.Value
                 ])
        Dependencies = [
            for item in root.GetProperty("dependencies").EnumerateObject() -> item.Name, item.Value.GetString()
        ]
    }

/// Whether a version satisfies a range written as `1.0.0 <= v < 2.0.0`.
let private satisfies (range: string) (version: string) =
    match words range with
    | [ low; "<="; "v"; "<"; high ] ->
        let version = Version.Parse version
        Version.Parse low <= version && version < Version.Parse high
    | _ -> false

/// Everything read about one package before types, which may come from other packages, are looked at.
type private Draft = {
    Path: string
    Id: string
    Manifest: Manifest
    Place: SourceRange
    Entries: Entry list
    Collector: Diagnostics.Collector
    Sources: Map<ModuleId, SourceFile * Module>
}

let private unavailableEntries entries =
    entries
    |> List.choose (fun entry ->
        match words entry.Text with
        | "unavailable" :: name :: "requires" :: dependencies -> Some(names name, dependencies)
        | _ -> None)
    |> Map.ofList

let private checkExposed report place (manifest: Manifest) entries =
    let listed =
        entries
        |> List.choose (fun entry ->
            match words entry.Text with
            | "module" :: name :: _ -> Some name
            | _ -> None)
        |> Set.ofList
    let unavailable = unavailableEntries entries
    for name in manifest.Exposed do
        if not (listed.Contains name) && not (unavailable.ContainsKey(names name)) then
            report place $"source for exposed module {name}" "no entry"

let private pinnedNeeds (byName: Map<string, Draft>) (draft: Draft) report =
    let deferred = unavailableEntries draft.Entries |> Map.values |> Seq.collect id |> Set.ofSeq
    [
        for name, range in draft.Manifest.Dependencies do
            match Map.tryFind name byName with
            | Some found when satisfies range found.Manifest.Version -> found.Id
            | Some found -> report draft.Place $"{name} {range}" found.Manifest.Version
            | None when deferred.Contains name -> ()
            | None -> report draft.Place $"{name} {range}" "no such package"
    ]

let private unpinned (manifest: Manifest) bound needs sources text = {
    Pinned = false
    Exposed = manifest.Exposed |> List.map names |> Set.ofList
    Bound = bound
    Unavailable = Map.empty
    Needs = Set.ofList needs
    Sources = sources
    Views = Map.empty
    Added = Map.empty
    Gifts = Map.empty
    Text = text
}

let private profileName = "library-signatures/profile.txt"

/// Builds a catalog from file contents by path. Paths are relative to the project and use `/`.
let create (files: Map<string, string>) : Result<Catalog, Diagnostic list> =
    let none = { Start = { Offset = 0; Line = 1; Column = 1 }; End = { Offset = 0; Line = 1; Column = 1 } }
    let collectors = ResizeArray<Diagnostics.Collector>()
    let collect path =
        let created = Diagnostics.Collector(path, [])
        collectors.Add created
        created, fun range expected found -> created.Report "K002" range expected found [] |> ignore

    let draft path text : Draft option =
        let collector, report = collect path
        match entries text with
        | { Text = first; Range = place } :: rest when first.StartsWith("package ", StringComparison.Ordinal) ->
            match words first with
            | [ _; name; version; "in"; folder ] ->
                match Map.tryFind (folder + "/elm.json") files with
                | None ->
                    report place $"package manifest {folder}/elm.json" "no such file"
                    None
                | Some text ->
                    let manifest = manifest text
                    let id = $"{name}@{version}"
                    if manifest.Name <> name || manifest.Version <> version then
                        report place $"{name} {version}" $"{manifest.Name} {manifest.Version}"
                    let sources =
                        rest
                        |> List.choose (fun entry ->
                            match words entry.Text with
                            | [ "module"; name; pinned ] ->
                                let path = folder + "/src/" + name.Replace('.', '/') + ".elm"
                                match Map.tryFind path files with
                                | None ->
                                    report entry.Range $"source file {path}" "no such file"
                                    None
                                | Some text ->
                                    let actual = Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))
                                    if actual <> pinned then
                                        report entry.Range $"source with SHA-256 {pinned}" actual
                                        None
                                    else
                                        match Parser.parseModule text with
                                        | Error errors ->
                                            report entry.Range "source that parses" (string errors.Head)
                                            None
                                        | Ok tree ->
                                            let id = { Package = id; Name = names name }
                                            if tree.Header.Value.Name.Value <> id.Name then
                                                report
                                                    entry.Range
                                                    $"module {name}"
                                                    $"module {dotted tree.Header.Value.Name.Value}"
                                            Some(id, ({ Id = id; Path = path; Text = text }, tree))
                            | _ -> None)
                        |> Map.ofList
                    checkExposed report place manifest rest
                    Some {
                        Path = path
                        Id = id
                        Manifest = manifest
                        Place = place
                        Entries = rest
                        Collector = collector
                        Sources = sources
                    }
            | _ ->
                report place "package NAME VERSION in FOLDER" first
                None
        | entry :: _ ->
            report entry.Range "package entry" entry.Text
            None
        | [] ->
            report none "package entry" "nothing"
            None

    let drafts =
        files
        |> Map.toList
        |> List.choose (fun (path, text) ->
            if path.StartsWith("library-signatures/", StringComparison.Ordinal) && path <> profileName then
                draft path text
            else
                None)
    // With a file missing or changed, everything that mentions it would look wrong too.
    let damaged = collectors |> Seq.collect _.All |> List.ofSeq
    if not damaged.IsEmpty then
        Error(Diagnostics.arrange damaged)
    else

        let byName = drafts |> List.map (fun draft -> draft.Manifest.Name, draft) |> Map.ofList

        // Types first: a signature may mention one declared in any package, even a private one.
        let types = Dictionary<string list, TypeInfo>()
        for draft in drafts do
            for KeyValue(id, (_, tree)) in draft.Sources do
                for declaration in tree.Declarations do
                    match declaration.Value with
                    | CustomType(name, parameters, _) ->
                        types[id.Name @ [ name.Value ]] <- {
                            Name = { Module = id; Name = name.Value }
                            Parameters = variables parameters.Length
                            Shape = TypeShape.Opaque
                        }
                    | _ -> ()
            for entry in draft.Entries do
                match words entry.Text with
                | "carrier" :: name :: parameters ->
                    let parts = names name
                    let home = { Package = draft.Id; Name = List.take (parts.Length - 1) parts }
                    types[parts] <- {
                        Name = { Module = home; Name = List.last parts }
                        Parameters = variables parameters.Length
                        Shape = TypeShape.Opaque
                    }
                | _ -> ()

        // ---- The profile

        let profilePath, profileReport = collect profileName |> fun (_, report) -> profileName, report
        let profileText = Map.tryFind profilePath files |> Option.defaultValue ""
        if profileText = "" then profileReport none "profile" "no such file"
        let profileEntries = entries profileText
        let kinds = [ for primitive, _, name in Language.primitives -> name, primitive ]
        let owner parts =
            drafts
            |> List.tryPick (fun draft ->
                draft.Sources |> Map.tryPick (fun id _ -> if id.Name = parts then Some id else None))
        let primitives = [
            for entry in profileEntries do
                match words entry.Text with
                | "primitive" :: kind :: "=" :: name :: parameters ->
                    let parts = names name
                    match List.tryFind (fst >> (=) kind) kinds, owner (List.take (parts.Length - 1) parts) with
                    | Some(_, kind), Some home ->
                        let info = {
                            Name = { Module = home; Name = List.last parts }
                            Parameters = variables parameters.Length
                            Shape = TypeShape.Intrinsic
                        }
                        types[parts] <- info
                        kind, info
                    | None, _ -> profileReport entry.Range "primitive type" $"'{kind}'"
                    | _, None -> profileReport entry.Range "pinned module" $"'{name}'"
                | _ -> ()
        ]
        for text, kind in kinds do
            if not (primitives |> List.exists (fst >> (=) kind)) && profileText <> "" then
                profileReport none $"primitive {text}" "no entry"
        let known = types |> Seq.map (fun entry -> entry.Key, entry.Value) |> Map.ofSeq
        let defaults = [
            for entry in profileEntries do
                if entry.Text.StartsWith("import ", StringComparison.Ordinal) then
                    match parseText (entry.Text + "\n") with
                    | Ok tree -> yield! tree.Imports |> List.map _.Value
                    | Error problem -> profileReport entry.Range "import" problem
        ]
        let slots =
            [
                for entry in profileEntries do
                    match words entry.Text with
                    | "slot" :: name :: ":" :: _ -> name, (entry, snd (parted entry.Text))
                    | _ -> ()
            ]
            |> Map.ofList
        let ports = [
            for entry in profileEntries do
                if entry.Text.StartsWith("port ", StringComparison.Ordinal) then
                    let text = entry.Text.Substring 5
                    match scheme known text, scheme known $"(payload, msg) -> ({text})" with
                    | Ok shape,
                      Ok { Body = Type.Function(Type.Tuple [ Type.Variable payload; Type.Variable message ], body) } -> {
                        Shape = { shape with Body = body; Variables = variables 2 }
                        PayloadVariable = payload
                        MessageVariable = message
                      }
                    | Error problem, _
                    | _, Error problem -> profileReport entry.Range "fully qualified type" problem
                    | _ -> invalidOp "the pair is written above"
        ]
        let payload kind = [
            for entry in profileEntries do
                match words entry.Text with
                | "payload" :: found :: items when found = kind ->
                    for item in items do
                        entry, item
                | _ -> ()
        ]
        let payloadTypes kind =
            Set.ofList [
                for entry, name in payload kind do
                    match Map.tryFind (names name) known with
                    | Some info -> info.Name
                    | None -> profileReport entry.Range "declared type" $"'{name}'"
            ]
        let shapes = payload "shapes" |> List.map snd
        let pinned (entry: Entry) (name: string) =
            let parts = names name
            match owner (List.take (parts.Length - 1) parts) with
            | Some home -> Some { Module = home; Name = List.last parts }
            | None ->
                profileReport entry.Range "pinned module" $"'{name}'"
                None
        let contents =
            [
                for entry in profileEntries do
                    match words entry.Text with
                    | [ "contents"; kind; listed ] ->
                        match pinned entry kind, pinned entry listed with
                        | Some kind, Some listed -> kind, listed
                        | _ -> ()
                    | _ -> ()
            ]
            |> Map.ofList
        let operators =
            [
                for entry in profileEntries do
                    let add (name: string) meaning = pinned entry name |> Option.map (fun name -> name, meaning)
                    match words entry.Text with
                    | [ "shortcut"; name; ("True" | "False" as answer) ] ->
                        yield! Option.toList (add name (OperatorMeaning.StopsAt(answer = "True")))
                    | [ "application"; name; "left" ] -> yield! Option.toList (add name OperatorMeaning.AppliesLeft)
                    | [ "application"; name; "right" ] -> yield! Option.toList (add name OperatorMeaning.AppliesRight)
                    | _ -> ()
            ]
            |> Map.ofList
        let managers =
            [
                for entry in profileEntries do
                    match words (parted entry.Text |> fst) with
                    | "manager" :: slot :: "of" :: slots :: "=" :: functions ->
                        match scheme known (snd (parted entry.Text)) with
                        | Ok found ->
                            $"manager:{slot} of {slots}",
                            { Scheme = found; Functions = functions |> List.map (fun name -> None, name); Named = true }
                        | Error problem -> profileReport entry.Range "fully qualified type" problem
                    | _ -> ()
            ]
            |> Map.ofList
        for entry in profileEntries do
            match words entry.Text with
            | "manager" :: _ :: "of" :: _ :: "=" :: _
            | ("primitive" | "import" | "slot" | "port" | "payload") :: _
            | [ "shortcut"; _; ("True" | "False") ]
            | [ "application"; _; ("left" | "right") ]
            | [ "contents"; _; _ ] -> ()
            | _ -> profileReport entry.Range "profile entry" entry.Text
        let profile = {
            Primitives = primitives |> List.map (fun (kind, info) -> kind, info.Name) |> Map.ofList
            Headers = primitives |> List.map (fun (_, info) -> info.Name, info) |> Map.ofList
            Defaults = defaults
            PortRules = ports
            Meanings = { Operators = operators; Gifts = managers }
            Contents = contents
            Text = profileText
            PortPayload = {
                Atoms = payloadTypes "atoms"
                Containers = payloadTypes "containers"
                Unit = List.contains "unit" shapes
                Tuples = List.contains "tuples" shapes
                Records = List.contains "records" shapes
            }
        }

        // ---- Packages

        let package (draft: Draft) : Package =
            let report range expected found = draft.Collector.Report "K002" range expected found [] |> ignore
            let unavailable = unavailableEntries draft.Entries
            let needs = pinnedNeeds byName draft report
            let find (text: string) =
                let parts = names text
                let id = { Package = draft.Id; Name = List.take (parts.Length - 1) parts }
                draft.Sources |> Map.tryFind id |> Option.map (fun (_, tree) -> id, tree, List.last parts)
            let uses = draft.Sources |> Map.map (fun _ (_, tree) -> kernelUses tree)
            let views = Dictionary<struct (ModuleId * string), Map<string list, ValueInfo>>()
            for entry in draft.Entries do
                match words entry.Text with
                | ("module" | "carrier" | "manager" | "unavailable") :: _ -> ()
                | first :: _ when first.StartsWith("Elm.Kernel.", StringComparison.Ordinal) ->
                    let head, written = parted entry.Text
                    let spelling = names (head.Split('#')[0])
                    match scheme known written with
                    | Error problem -> report entry.Range "fully qualified type" problem
                    | Ok found ->
                        let home = { Package = draft.Id; Name = List.take (spelling.Length - 1) spelling }
                        let view = {
                            ValueInfo.Name = { Module = home; Name = List.last spelling }
                            Scheme = found
                            Kind = ValueKind.External head
                        }
                        if entry.Owners.IsEmpty then report entry.Range $"declarations that use {head}" "none"
                        for owner in entry.Owners do
                            match find owner with
                            | Some(id, _, name) when uses[id].Contains(name, spelling) ->
                                let key = struct (id, name)
                                let others =
                                    match views.TryGetValue key with
                                    | true, others -> others
                                    | _ -> Map.empty
                                if others.ContainsKey spelling then
                                    report entry.Range $"one signature for {dotted spelling} in {owner}" "2 signatures"
                                else
                                    views[key] <- others.Add(spelling, view)
                            | _ -> report entry.Range $"declaration that uses {dotted spelling}" $"'{owner}'"
                | _ -> report entry.Range "package entry" entry.Text
            let gifts =
                Map.ofList [
                    for entry in draft.Entries do
                        if entry.Given <> "" then
                            let functions, written = parted entry.Given
                            let functions = [
                                for name in words functions do
                                    match List.rev (names name) with
                                    | [ _ ] -> None, name
                                    | last :: path ->
                                        match owner (List.rev path) with
                                        | Some id -> Some id, last
                                        | None -> report entry.Range "function of a pinned module" $"'{name}'"
                                    | [] -> ()
                            ]
                            match scheme known written with
                            | Ok found ->
                                fst (parted entry.Text), { Scheme = found; Functions = functions; Named = false }
                            | Error problem -> report entry.Range "fully qualified type" problem
                ]
            let added =
                [
                    for entry in draft.Entries do
                        match words entry.Text with
                        | [ "manager"; name ] ->
                            match find (name + ".x") with
                            | Some(id, ({ Header = { Value = { Kind = ModuleKind.Effect slotsUsed } } } as tree), _) ->
                                let arity name =
                                    tree.Declarations
                                    |> List.tryPick (fun item ->
                                        match item.Value with
                                        | CustomType(found, parameters, _) when found.Value = name ->
                                            Some parameters.Length
                                        | _ -> None)
                                let together = String.Join("+", slotsUsed |> List.map _.Value.Name.Value |> List.sort)
                                let values = [
                                    for slot in slotsUsed do
                                        let slotName, local = slot.Value.Name.Value, slot.Value.Type.Value
                                        match Map.tryFind slotName slots, arity local with
                                        | None, _ -> report entry.Range "known effect slot" $"'{slotName}'"
                                        | Some _, Some 1 ->
                                            let template, text = slots[slotName]
                                            match scheme (known.Add([ "Local" ], known[id.Name @ [ local ]])) text with
                                            | Ok found ->
                                                slotName,
                                                {
                                                    ValueInfo.Name = { Module = id; Name = slotName }
                                                    Scheme = found
                                                    Kind = ValueKind.External $"manager:{slotName} of {together}"
                                                }
                                            | Error problem ->
                                                profileReport template.Range "fully qualified type" problem
                                        | Some _, Some count ->
                                            report entry.Range $"type '{local}' with 1 parameter" $"{count} parameters"
                                        | Some _, None -> report entry.Range $"type '{local}' declared in {name}" "none"
                                ]
                                for slotName, uses in values |> List.countBy fst do
                                    if uses > 1 then report entry.Range $"one '{slotName}' slot" $"{uses} slots"
                                id, Map.ofList values
                            | _ -> report entry.Range "effect module" $"'{name}'"
                        | _ -> ()
                ]
                |> Map.ofList
            for KeyValue(id, (_, tree)) in draft.Sources do
                match tree.Header.Value.Kind with
                | ModuleKind.Effect _ when not (added.ContainsKey id) ->
                    report draft.Place $"manager {dotted id.Name}" "no entry"
                | _ -> ()
            {
                Pinned = true
                Exposed = draft.Manifest.Exposed |> List.map names |> Set.ofList
                Bound = Set.empty
                Unavailable = unavailable
                Needs = Set.ofList needs
                Sources = draft.Sources
                Views =
                    views
                    |> Seq.groupBy (fun entry -> let struct (id, _) = entry.Key in id)
                    |> Seq.map (fun (id, group) ->
                        id,
                        group
                        |> Seq.map (fun entry -> (let struct (_, name) = entry.Key in name), entry.Value)
                        |> Map.ofSeq)
                    |> Map.ofSeq
                Added = added
                Gifts = gifts
                Text = files[draft.Path]
            }

        let packages = drafts |> List.map (fun draft -> draft.Id, package draft) |> Map.ofList
        match collectors |> Seq.collect _.All |> List.ofSeq with
        | [] ->
            Ok {
                Profile = profile
                Packages = packages
                IsLibrary = false
                RepeatedImports = RepeatedImports.Refused
                Listed = None
            }
        | problems -> Error(Diagnostics.arrange problems)

/// The packages that a text with signatures is about, each with its version and its folder.
let packagesIn (signatures: string) : (string * string) list =
    entries signatures
    |> List.choose (fun entry ->
        match words entry.Text with
        | [ "package"; name; version; "in"; folder ] -> Some($"{name}@{version}", folder)
        | _ -> None)

/// Adds the packages of a wider catalog, and keeps this one's own where both have one.
let including (wider: Catalog) (catalog: Catalog) = {
    catalog with
        Packages = Map.fold (fun packages name package -> Map.add name package packages) wider.Packages catalog.Packages
}

let private nowhere = { Start = { Offset = 0; Line = 1; Column = 1 }; End = { Offset = 0; Line = 1; Column = 1 } }

/// For whoever reads the files: one of them cannot be read.
let unreadable (path: string) (reason: string) : Diagnostic list =
    let collector = Diagnostics.Collector(path, [])
    collector.Report "K002" nowhere "library files that can be read" reason [] |> ignore
    collector.All

/// The module that a list for `dotelm bind` beside elm.json has written.
let private boundModule (file: string) (text: string) =
    if file.EndsWith(".bind.json", StringComparison.Ordinal) && not (file.Contains '/') then
        try
            use document = JsonDocument.Parse text
            match document.RootElement.TryGetProperty "module" with
            | true, name when name.ValueKind = JsonValueKind.String -> Some(name.GetString())
            | _ -> None
        with :? JsonException ->
            None
    else
        None

/// The modules that `dotelm bind` writes for a library. They are .NET as it is, so none may be exposed: the library
/// offers a module of its own, which a test can replace.
let private boundModules files (manifest: Manifest) report =
    Set.ofList [
        for KeyValue(file, text) in files do
            match boundModule file text with
            | Some name ->
                if List.contains name manifest.Exposed then
                    report
                        "only modules written by hand exposed"
                        $"exposed module {name}, which dotelm bind writes from {file}"
                names name
            | None -> ()
    ]

/// What the elm.json of a library says, and which of its modules `dotelm bind` has written.
type private Offer = { Manifest: Manifest; Needs: string list; Bound: Set<string list> }

/// Reads the elm.json beside packages with these names and versions, which it can depend on.
let private offer (folder: string) (files: Map<string, string>) (packages: string list) =
    let collector = Diagnostics.Collector(folder + "/elm.json", [])
    let problem code expected found = collector.Report code nowhere expected found [] |> ignore
    let report = problem "K002"
    let read =
        match Map.tryFind "elm.json" files with
        | None ->
            report "a package's elm.json" "no such file"
            None
        | Some text ->
            try
                Some(manifest text)
            with
            | :? JsonException
            | :? InvalidOperationException
            | :? KeyNotFoundException as problem ->
                report "a package's elm.json, with name, version, exposed-modules and dependencies" problem.Message
                None
    match read with
    | None -> Error collector.All
    | Some manifest ->
        let needs = [
            for name, range in manifest.Dependencies do
                match packages |> List.tryFind (fun id -> id.Split('@')[0] = name) with
                | Some found when satisfies range (found.Split('@')[1]) -> found
                | Some found -> report $"{name} {range}" (found.Split('@')[1])
                | None -> report $"{name} {range}" "no such package"
        ]
        if packages |> List.exists (fun other -> other.Split('@')[0] = manifest.Name) then
            report "a new package name" manifest.Name
        for name in manifest.Exposed do
            if not (files.ContainsKey $"""src/{name.Replace('.', '/')}.elm""") then
                report $"source for exposed module {name}" "no such file"
        let bound = boundModules files manifest (problem "R020")
        match collector.All with
        | [] -> Ok { Manifest = manifest; Needs = needs; Bound = bound }
        | problems -> Error problems

/// The name and version of a library beside those of these packages, unless something is wrong with its elm.json.
let identity folder files packages =
    offer folder files packages |> Result.map (fun offer -> $"{offer.Manifest.Name}@{offer.Manifest.Version}")

/// Adds a library from its files, named by where they are in its folder: `elm.json`, and modules under `src`. What they
/// depend on must be there already.
let extend (folder: string) (files: Map<string, string>) (catalog: Catalog) : Result<Catalog, Diagnostic list> =
    let packages = List.ofSeq catalog.Packages.Keys
    offer folder files packages
    |> Result.bind (fun { Manifest = manifest; Needs = needs; Bound = bound } ->
        let id = $"{manifest.Name}@{manifest.Version}"
        let problems = ResizeArray<Diagnostic>()
        // Only what an exposed module leads to is read: published packages come with old tests that nobody can build.
        let rec read (sources: Map<ModuleId, SourceFile * Module>) seen waiting =
            match waiting with
            | [] -> sources
            | name :: rest when Set.contains name seen -> read sources seen rest
            | name :: rest ->
                let seen, file = Set.add name seen, $"""src/{String.Join("/", (name: string list))}.elm"""
                match Map.tryFind file files with
                | None -> read sources seen rest
                | Some text ->
                    match Parser.parseModule text with
                    | Error errors ->
                        problems.AddRange(Diagnostics.syntax $"{folder}/{file}" errors)
                        read sources seen rest
                    | Ok tree ->
                        let id, path = { Package = id; Name = name }, $"{folder}/{file}"
                        let imported = tree.Imports |> List.map _.Value.Name.Value
                        read (sources.Add(id, ({ Id = id; Path = path; Text = text }, tree))) seen (imported @ rest)
        let sources = read Map.empty Set.empty (List.map names manifest.Exposed)
        match List.ofSeq problems with
        | [] ->
            let package = unpinned manifest bound needs sources files["elm.json"]
            Ok { catalog with Packages = catalog.Packages.Add(id, package) }
        | problems -> Error(Diagnostics.arrange problems))

/// Whether a project with this elm.json is a library, whose own code is checked and proved.
let isLibrary (manifest: string) =
    try
        use document = JsonDocument.Parse manifest
        match document.RootElement.TryGetProperty "type" with
        | true, kind -> kind.ValueKind = JsonValueKind.String && kind.GetString() = "package"
        | _ -> false
    with :? JsonException ->
        false

/// The same for a project with this elm.json.
let forProject manifest (catalog: Catalog) = { catalog with IsLibrary = isLibrary manifest }

/// The packages that a project's elm.json names, for its tests too, or nothing when it has no such list.
let listed (manifest: string) : string list option =
    try
        use document = JsonDocument.Parse manifest
        let names (part: string) =
            match document.RootElement.TryGetProperty part with
            | true, value when value.ValueKind = JsonValueKind.Object ->
                // An application has those that it names itself in "direct", and a package has only those.
                let value =
                    match value.TryGetProperty "direct" with
                    | true, direct when direct.ValueKind = JsonValueKind.Object -> direct
                    | _ -> value
                Some [ for package in value.EnumerateObject() -> package.Name ]
            | _ -> None
        names "dependencies" |> Option.map (fun found -> found @ Option.defaultValue [] (names "test-dependencies"))
    with :? JsonException ->
        None

/// The name that a package's elm.json gives it.
let packageName (manifest: string) : string option =
    try
        use document = JsonDocument.Parse manifest
        match document.RootElement.TryGetProperty "name" with
        | true, name when name.ValueKind = JsonValueKind.String -> Some(name.GetString())
        | _ -> None
    with :? JsonException ->
        None

/// The name and the version of every package there is.
let packages (catalog: Catalog) : (string * string) list = [
    for id in catalog.Packages.Keys do
        match id.Split '@' with
        | [| name; version |] -> name, version
        | _ -> ()
]

/// The project may only import from these packages.
let withListed names (catalog: Catalog) = { catalog with Listed = names |> Option.map Set.ofList }

/// The id of a package has its version too.
let withoutVersion (package: string) = package.Split('@')[0]

let withRepeatedImports repeated (catalog: Catalog) = { catalog with RepeatedImports = repeated }

/// What the author of this text should hear that is no error, each with its code: N001 is only good to know, and N002
/// is a warning.
let noticesIn (rule: RepeatedImports) (text: string) : (string * Error) list =
    (Conditions.notice text |> Option.toList |> List.map (fun notice -> "N001", notice))
    @ (match rule with
       | RepeatedImports.LastCounts -> Imports.notices text |> List.map (fun notice -> "N002", notice)
       | RepeatedImports.Refused -> [])

let noticesFor (catalog: Catalog) text = noticesIn catalog.RepeatedImports text

let private told = Runtime.CompilerServices.ConditionalWeakTable<SourceFile, RepeatedImports * string list>()

/// The same for several files, in words. A file is only read again when it is another one.
let noticesUnder (rule: RepeatedImports) (sources: SourceFile seq) : string list = [
    for source in sources do
        match told.TryGetValue source with
        | true, (before, known) when before = rule -> yield! known
        | _ ->
            let found = [
                for code, notice in noticesIn rule source.Text do
                    Conditions.told source.Path (if code = "N001" then "notice" else "warning") notice
            ]
            told.AddOrUpdate(source, (rule, found))
            yield! found
]

let notices (catalog: Catalog) sources = noticesUnder catalog.RepeatedImports sources

/// Adds fresh tooling modules to an existing package in a separate catalog, never mutating pinned source files.
let generated (sources: SourceFile list) (catalog: Catalog) =
    (Ok catalog, sources)
    ||> List.fold (fun found source ->
        found
        |> Result.bind (fun catalog ->
            match Map.tryFind source.Id.Package catalog.Packages with
            | None -> invalidArg (nameof sources) $"Unknown package {source.Id.Package}."
            | Some package when package.Sources.ContainsKey source.Id ->
                invalidArg (nameof sources) $"Generated module {dotted source.Id.Name} already exists."
            | Some package ->
                Parser.parseModule source.Text
                |> Result.mapError (Diagnostics.syntax source.Path)
                |> Result.map (fun tree ->
                    let changed = {
                        package with
                            Sources = package.Sources.Add(source.Id, (source, tree))
                            Text = package.Text + "\n" + source.Text
                    }
                    { catalog with Packages = catalog.Packages.Add(source.Id.Package, changed) })))

// ---- What a module may see

/// The pinned library sources, with the trees that loading already made of them.
let internal trees catalog : (SourceFile * Module) list = [
    for KeyValue(_, package) in catalog.Packages do
        for KeyValue(_, source) in package.Sources do
            source
]

let internal sources catalog : SourceFile list = trees catalog |> List.map fst

/// The library modules that a program may import.
let offered catalog : ModuleId list = [
    for KeyValue(id, package) in catalog.Packages do
        for name in package.Exposed do
            { Package = id; Name = name }
]

/// The same with what each was read from.
let offeredSources catalog : (SourceFile * Module) list =
    offered catalog |> List.choose (fun id -> Map.tryFind id catalog.Packages[id.Package].Sources)

let private corePackage catalog = catalog.Profile.Primitives[Primitive.Int].Module.Package

/// A library that comes with the tool and is made of a module that elm/core keeps to itself.
let private borrowed catalog (package: string) : ModuleId list =
    if package.Split('@')[0] = "dotelm/flat-array" then
        [ { Package = corePackage catalog; Name = [ "Elm"; "JsArray" ] } ]
    else
        []

/// Of modules with one name, a library's or project's own goes before those of other libraries, and those before the
/// ones that come with the tool: a project that has a `Parser` need not know that elm/parser has one too. Every module
/// imports some of elm/core, so there a second module with the name is a mistake.
let private nearest catalog package (several: ModuleId list) =
    let comesWithTool (id: ModuleId) =
        [ "elm/"; "elm-explorations/"; "dotelm/" ]
        |> List.exists (fun start -> id.Package.StartsWith(start, StringComparison.Ordinal))
    let distance (id: ModuleId) =
        if id.Package = package then 0
        elif comesWithTool id then 2
        else 1
    if several |> List.exists (fun id -> id.Package = corePackage catalog) then
        several
    else
        let closest = several |> List.map distance |> List.min
        several |> List.filter (distance >> (=) closest)

/// Whether a module of the project may import from this package. What the compiler writes itself may from every one.
let private isListed catalog (home: ModuleId) package =
    match home.Name with
    | "Generated" :: _ -> true
    | _ -> catalog.Listed |> Option.forall (Set.contains (withoutVersion package))

/// The modules that this one can import, by name.
let private visible catalog (modules: Set<ModuleId>) (home: ModuleId) : Map<string list, ModuleId list> =
    let package = home.Package
    let exposedBy id = [ for name in catalog.Packages[id].Exposed -> { Package = id; Name = name } ]
    let found =
        match Map.tryFind package catalog.Packages with
        | Some own ->
            [ for KeyValue(id, _) in own.Sources -> id ]
            @ (own.Needs |> Seq.collect exposedBy |> List.ofSeq)
            @ borrowed catalog package
        | None ->
            [
                for id in modules do
                    if id.Package = package then id
            ]
            @ (catalog.Packages.Keys |> Seq.filter (isListed catalog home) |> Seq.collect exposedBy |> List.ofSeq)
    found |> List.groupBy _.Name |> Map.ofList |> Map.map (fun _ -> nearest catalog package)

let private imports catalog (source: SourceFile) (tree: Module) =
    let defaults = if source.Id.Package = corePackage catalog then [] else catalog.Profile.Defaults
    defaults, (defaults |> List.map _.Name) @ (tree.Imports |> List.map _.Value.Name)

let private isKernel (name: string list) =
    match name with
    | "Elm" :: "Kernel" :: _ -> true
    | _ -> false

/// The package that has this module, when the project does not list it.
let private unlisted catalog (home: ModuleId) (name: string list) : string option =
    if catalog.Packages.ContainsKey home.Package then
        None
    else
        catalog.Packages
        |> Seq.tryPick (fun (KeyValue(id, package)) ->
            if package.Exposed.Contains name && not (isListed catalog home id) then Some(withoutVersion id) else None)

let private edges catalog modules (source: SourceFile) tree =
    let collector = Diagnostics.Collector(source.Path, [])
    let visible = visible catalog modules source.Id
    let found =
        snd (imports catalog source tree)
        |> List.filter (fun name -> not (isKernel name.Value))
        |> List.choose (fun name ->
            let unavailable =
                catalog.Packages.Values |> Seq.tryPick (fun package -> Map.tryFind name.Value package.Unavailable)
            match unavailable, Map.tryFind name.Value visible with
            | Some dependencies, _ ->
                collector.Report
                    "R001"
                    name.Range
                    "a module whose dependencies are bundled"
                    ($"module '{dotted name.Value}' requires "
                     + String.concat " and " dependencies
                     + ", which are not bundled")
                    []
                |> ignore
                None
            | None, Some [ id ] -> Some id
            | None, Some several ->
                let homes = several |> List.map _.Package |> List.sort
                collector.Report
                    "R003"
                    name.Range
                    "one module with this name"
                    $"""'{dotted name.Value}' in {String.Join(", ", homes)}"""
                    []
                |> ignore
                None
            | None, None when (unlisted catalog source.Id name.Value).IsSome ->
                let package = (unlisted catalog source.Id name.Value).Value
                let advice = Suggestions.toInstall package
                collector.ReportWith
                    advice
                    "R001"
                    name.Range
                    "a module of a package that elm.json lists"
                    $"module '{dotted name.Value}' of {package}"
                |> ignore
                None
            | None, None ->
                let isHidden =
                    catalog.Packages
                    |> Map.exists (fun id package -> package.Sources.ContainsKey { Package = id; Name = name.Value })
                let found = if isHidden then "unexposed" else "unknown"
                let advice = Suggestions.forModule name.Value visible.Keys
                collector.ReportWith advice "R001" name.Range "visible module" $"{found} module '{dotted name.Value}'"
                |> ignore
                None)
    visible, { Value = List.distinct found; Diagnostics = collector.All }

/// The modules one depends on, given every module there is.
let internal dependencies
    catalog
    (modules: Set<ModuleId>)
    (source: SourceFile)
    (tree: Module)
    : StageResult<ModuleId list> =
    snd (edges catalog modules source tree)

/// The modules whose types may not be in what this one exposes to programs.
let private hidden (id: ModuleId) (package: Package) =
    if package.Exposed.Contains id.Name then
        package.Bound |> Set.map (fun name -> { id with Name = name })
    else
        Set.empty

/// Nobody can change a library that they only use.
let private repeatedImports catalog (library: Package option) =
    if library.IsSome then RepeatedImports.LastCounts else catalog.RepeatedImports

/// Everything checking one module may look at. `modules` is every module there is, `available` at least those it imports.
let internal context
    catalog
    (modules: Set<ModuleId>)
    (source: SourceFile)
    (tree: Module)
    (available: Map<ModuleId, Dependency>)
    (origins: Map<ModuleId, Map<OriginKey, Related>>)
    : StageResult<ModuleContext> =
    let visible, edges = edges catalog modules source tree
    let library = Map.tryFind source.Id.Package catalog.Packages
    let isPinned = library |> Option.exists _.Pinned
    let profile = catalog.Profile
    let isCore = source.Id.Package = corePackage catalog
    {
        Diagnostics = edges.Diagnostics
        Value = {
            Source = source
            Problems = edges.Diagnostics
            Damage = []
            VisibleModules =
                visible
                |> Map.toList
                |> List.choose (function
                    | name, [ id ] -> Some(name, id)
                    | _ -> None)
                |> Map.ofList
            Dependencies =
                edges.Value
                |> List.choose (fun id -> Map.tryFind id available |> Option.map (fun found -> id, found))
                |> Map.ofList
            Origins = origins
            Primitives = profile.Primitives
            PrimitiveScope =
                if isCore then
                    Map.ofList [ for KeyValue(_, name) in profile.Primitives -> name.Name, name ]
                else
                    Map.empty
            Defaults = fst (imports catalog source tree)
            AddedValues = library |> Option.bind (_.Added >> Map.tryFind source.Id) |> Option.defaultValue Map.empty
            TypeHeaders = profile.Headers
            KernelViews =
                library
                |> Option.bind (fun package -> Map.tryFind source.Id package.Views)
                |> Option.defaultValue Map.empty
            AllowOperators = isPinned
            AllowKernel = isPinned
            RepeatedImports = repeatedImports catalog library
            AllowPorts = library.IsNone
            AllowForeign =
                match library with
                | Some package -> not package.Pinned
                | None -> catalog.IsLibrary
            Hidden = library |> Option.map (hidden source.Id) |> Option.defaultValue Set.empty
            PortRules = profile.PortRules
            PortPayload = profile.PortPayload
        }
    }

let internal meanings catalog =
    let gifts = [
        for KeyValue(_, package) in catalog.Packages do
            for KeyValue(view, gift) in package.Gifts do
                view, gift
    ]
    {
        catalog.Profile.Meanings with
            Gifts = (catalog.Profile.Meanings.Gifts, gifts) ||> List.fold (fun all (view, gift) -> all.Add(view, gift))
    }
/// Types that are equal, and shown, by what one of their own functions lists.
let internal contents catalog = catalog.Profile.Contents

/// Equal for two catalogs exactly when they configure a module the same way, apart from what it imports: which modules
/// its imports mean, and the interfaces of those, are compared by themselves.
let internal policyKey catalog (id: ModuleId) : byte array =
    let text =
        match Map.tryFind id.Package catalog.Packages with
        | Some package -> package.Text
        | None ->
            $"library {catalog.IsLibrary}, repeated imports {catalog.RepeatedImports = RepeatedImports.LastCounts}"
    SHA256.HashData(Encoding.UTF8.GetBytes(catalog.Profile.Text + "\000" + text))
