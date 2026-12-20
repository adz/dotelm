/// Cached module assemblies, rebound together in a fresh collectible context after each build.
module Termacy.Elm.Compiler.Incremental

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Runtime.Loader
open Termacy.Elm
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate

type private ElmType = Termacy.Elm.Compiler.Checking.Type

/// All files of a linked program. Assembly names, not file paths, are the keys.
type Bundle =
    { Entry: string
      Assemblies: Map<string, byte array>
      References: Map<string, string list> }

type private Context(files: Dictionary<string, byte array>, shared: string -> Assembly option) =
    inherit AssemblyLoadContext("Elm", true)

    override this.Load(name) =
        match shared name.Name, files.TryGetValue name.Name with
        | Some assembly, _ -> assembly
        | None, (true, bytes) ->
            use stream = new MemoryStream(bytes, false)
            this.LoadFromStream stream
        | _ -> null

    interface IDisposable with
        member this.Dispose() = this.Unload()

/// Disposing releases the context; no values may be carried into a later version.
type Loaded internal (bundle: Bundle, previous: Loaded option) =
    let shared =
        match previous with
        | None -> Map.empty
        | Some previous ->
            let changed = HashSet<string>()

            for KeyValue(name, bytes) in bundle.Assemblies do
                match Map.tryFind name previous.Bundle.Assemblies with
                | Some old when obj.ReferenceEquals(bytes, old) || bytes.AsSpan().SequenceEqual(old.AsSpan()) -> ()
                | _ -> changed.Add name |> ignore

            let mutable more = true

            while more do
                more <- false

                for KeyValue(name, references) in bundle.References do
                    if not (changed.Contains name) && references |> List.exists changed.Contains then
                        changed.Add name |> ignore
                        more <- true

            previous.Assemblies
            |> Map.filter (fun name _ -> bundle.Assemblies.ContainsKey name && not (changed.Contains name))

    let context =
        new Context(
            Dictionary(bundle.Assemblies |> Seq.map (fun pair -> KeyValuePair(pair.Key, pair.Value))),
            (fun name -> Map.tryFind name shared)
        )

    let assembly = context.LoadFromAssemblyName(AssemblyName bundle.Entry)
    let image = Activator.CreateInstance(assembly.GetType("Image", true)) :?> ElmImage
    member internal _.Bundle = bundle

    member internal _.Assemblies =
        (shared, context.Assemblies)
        ||> Seq.fold (fun all assembly -> all.Add(assembly.GetName().Name, assembly))

    member _.Assembly = assembly
    member _.Image = image
    member _.Context = context :> AssemblyLoadContext

    interface IDisposable with
        member _.Dispose() = context.Unload()

let load bundle = new Loaded(bundle, None)

/// Unchanged assemblies outside the reverse dependency cone keep their JIT code and pure cached values.
let replace (previous: Loaded) bundle = new Loaded(bundle, Some previous)

type private References =
    { Globals: Set<GlobalName>
      Externals: Map<string, int> }

type private Description =
    { Core: Module
      Dependencies: Set<ModuleId>
      Labels: Set<string>
      Records: Set<string list>
      References: Map<GlobalName, References> }

type private Signature =
    {
        Quantified: TypeVariable list
        Keys: ElmType list
        Arguments: ElmType list
        Result: ElmType
        Alias: Form option
        /// A call goes straight to what an alias stands for, so an importer depends on that too: on its signature when it is in the
        /// same module, and otherwise on the stamp of its own.
        Behind: Signature option * obj
    }

type private Part =
    { Core: Module
      Bytes: byte array
      Methods: Map<GlobalName, Flat.Method>
      Layouts: Map<GlobalName, Flat.TypeLayout>
      Signatures: Map<GlobalName, Signature>
      Stamp: obj
      Uses: Map<GlobalName, Map<string, Site>>
      Dependencies: Map<ModuleId, obj> }

type private Bound =
    { Part: Part
      Assembly: Assembly
      Methods: Map<string, MethodInfo>
      Classes: Map<GlobalName, System.Type> }

type private LinkKey =
    { Name: string
      Roots: GlobalName list
      Main: GlobalName option
      Eager: GlobalName list
      Api: Map<ModuleId, obj>
      Uses: Map<string, ModuleId * string * SourceRange>
      AliasSources: Map<ModuleId, string * byte array> }

type Cache =
    private
        { Descriptions: Map<ModuleId, Description>
          Parts: Map<ModuleId, Part>
          Bound: Map<ModuleId, Bound>
          Link: (LinkKey * byte array) option
          Shapes: Set<string> * Set<string list>
          ShapeBytes: byte array option
          ShapeAssembly: Assembly option }

let empty =
    { Descriptions = Map.empty
      Parts = Map.empty
      Bound = Map.empty
      Link = None
      Shapes = Set.empty, Set.empty
      ShapeBytes = None
      ShapeAssembly = None }

let private homeName (id: ModuleId) =
    let name = String.Join(".", id.Name)

    if id.Package = "app" then
        name
    else
        id.Package.Split('@').[0].Replace('/', '_').Replace('-', '_') + "." + name

let private partName id = "Elm.Module." + homeName id
let private shapeName = "Elm.Shapes"

let private describe (core: Module) =
    let dependencies = HashSet<ModuleId>()
    let labels = HashSet<string>()
    let records = HashSet<string list>()

    let rec kind =
        function
        | ElmType.Named(name, items) ->
            if (TypeText.primitive name).IsNone && name.Module <> core.Id then
                dependencies.Add name.Module |> ignore

            List.iter kind items
        | ElmType.Function(argument, result) ->
            kind argument
            kind result
        | ElmType.Tuple items -> List.iter kind items
        | ElmType.Record(fields, tail) ->
            for KeyValue(name, field) in fields do
                labels.Add name |> ignore
                kind field

            if tail.IsNone then
                records.Add(List.ofSeq fields.Keys) |> ignore
        | _ -> ()

    let references (definition: Definition) =
        let globals = HashSet<GlobalName>()
        let externals = Dictionary<string, int>(StringComparer.Ordinal)

        let rec walk (expr: Expr) =
            kind expr.Type

            match expr.Form with
            | Form.Global(name, types) ->
                globals.Add name |> ignore
                List.iter kind types
            | Form.External(view, types) ->
                externals.TryAdd(view, expr.Site) |> ignore
                List.iter kind types
            | Form.Local(_, types)
            | Form.Constructor(_, types) -> List.iter kind types
            | Form.Lambda(parameters, _) ->
                for item in parameters do
                    kind item.Type
            | Form.Match(_, _, branches) ->
                for branch in branches do
                    for item in branch.Parameters do
                        kind item.Type
            | _ -> ()

            for child in Exprs.children expr.Form do
                walk child

        walk definition.Body

        for name in globals do
            if name.Module <> core.Id then
                dependencies.Add name.Module |> ignore

        definition.Name,
        { Globals = Set.ofSeq globals
          Externals = externals |> Seq.map (|KeyValue|) |> Map.ofSeq }

    let found =
        [ for definition in Definitions.ofModule core -> references definition ]
        |> Map.ofList

    for info in core.Types do
        for _, fields in info.Cases do
            List.iter kind fields

    for KeyValue(_, scheme) in core.Externals do
        kind scheme.Body

    { Core = core
      Dependencies = Set.ofSeq dependencies
      Labels = Set.ofSeq labels
      Records = Set.ofSeq records
      References = found }

let private signatures (stamp: ModuleId -> obj) (methods: Map<GlobalName, Flat.Method>) =
    // Type variables are numbered per lowering, so private edits can shift them. Compare by position, not by number.
    let canonical quantified =
        let ids =
            quantified
            |> List.mapi (fun index (variable: TypeVariable) -> variable.Id, index)

        let kind =
            Types.substitute (fun id ->
                match List.tryFind (fst >> (=) id) ids with
                | Some(_, index) -> ElmType.Variable index
                | None -> ElmType.Variable id)

        let form =
            function
            | Form.Global(name, types) -> Form.Global(name, List.map kind types)
            | Form.External(view, types) -> Form.External(view, List.map kind types)
            | Form.Constructor(constructor, types) -> Form.Constructor(constructor, List.map kind types)
            | other -> other

        quantified |> List.mapi (fun index variable -> { variable with Id = index }), kind, form

    let rec signature (item: Flat.Method) =
        let quantified, kind, form = canonical item.Definition.Value.Quantified

        { Quantified = quantified
          Keys = List.map kind item.Keys
          Arguments = List.map (fun (item: Parameter) -> kind item.Type) item.Parameters
          Result = kind item.Result
          Alias =
            match item.Definition.Value.Body.Form with
            | (Form.Global _ | Form.External _ | Form.Constructor _) as found -> Some(form found)
            | _ -> None
          Behind =
            match item.Definition.Value.Body.Form with
            | Form.Global(target, _) ->
                match Map.tryFind target methods with
                | Some own -> Some(signature own), null
                | None -> None, stamp target.Module
            | _ -> None, null }

    methods |> Map.map (fun _ item -> signature item)

/// The module ids returned are those whose IL was generated, not those whose cached bytes were loaded again.
let build
    name
    library
    contents
    (modules: Map<ModuleId, Module>)
    (roots: GlobalName list)
    (main: GlobalName option)
    (publicTypes: Map<ModuleId, Set<string>>)
    (cache: Cache)
    (valueMain: bool)
    : Result<Cache * Bundle * ModuleId list, string list> =
    Deep.run (fun () ->
        let descriptions =
            modules
            |> Map.map (fun id core ->
                match Map.tryFind id cache.Descriptions with
                | Some old when obj.ReferenceEquals(old.Core, core) -> old
                | _ -> describe core)

        let required = HashSet<ModuleId>()

        let rec require id =
            if descriptions.ContainsKey id && required.Add id then
                for dependency in descriptions[id].Dependencies do
                    require dependency

        for root in roots @ Option.toList main do
            require root.Module

        let labels =
            required |> Seq.collect (fun id -> descriptions[id].Labels) |> Set.ofSeq

        let records =
            required |> Seq.collect (fun id -> descriptions[id].Records) |> Set.ofSeq

        let shapes = labels, records

        let shapeBytes =
            match cache.ShapeBytes with
            | Some bytes when shapes = cache.Shapes -> bytes
            | _ -> Emit.shapes shapeName library labels records

        let files = Dictionary<string, byte array>()
        files[shapeName] <- shapeBytes
        let shared = Dictionary<string, Assembly>()

        let context =
            new Context(
                files,
                fun name ->
                    match shared.TryGetValue name with
                    | true, assembly -> Some assembly
                    | _ -> None
            )

        let mutable bound = Map.empty

        let shapeAssembly =
            match cache.ShapeAssembly with
            | Some assembly when shapes = cache.Shapes ->
                shared[shapeName] <- assembly
                assembly
            | _ -> context.LoadFromAssemblyName(AssemblyName shapeName)

        let mutable parts = Map.empty
        let compiled = ResizeArray<ModuleId>()

        let schemes =
            [ for KeyValue(_, home) in modules do
                  for KeyValue(view, scheme) in home.Externals -> view, scheme ]
            |> Map.ofList

        let rec make id : Result<unit, string list> =
            if parts.ContainsKey id then
                Ok()
            else
                let description = descriptions[id]
                let transitive = HashSet<ModuleId>()

                let rec dependency id =
                    if required.Contains id && transitive.Add id then
                        for other in descriptions[id].Dependencies do
                            dependency other

                for other in description.Dependencies do
                    dependency other

                let dependencies = transitive |> Seq.sort |> List.ofSeq
                let mutable failure = None

                for dependency in dependencies do
                    match make dependency with
                    | Error problems -> failure <- Some problems
                    | _ -> ()

                match failure with
                | Some problems -> Error problems
                | None ->
                    // A part is invalidated only by what its importers can see: the public surface of its direct imports.
                    let needed =
                        description.Dependencies
                        |> Set.toList
                        |> List.sort
                        |> List.filter required.Contains
                        |> List.map (fun id -> id, parts[id].Stamp)
                        |> Map.ofList

                    let part =
                        match Map.tryFind id cache.Parts with
                        | Some old when
                            old.Dependencies = needed
                            && (obj.ReferenceEquals(old.Core, description.Core)
                                || ((not old.Core.Conditions.IsEmpty
                                     || not description.Core.Conditions.IsEmpty
                                     || not old.Core.Invariants.IsEmpty
                                     || not description.Core.Invariants.IsEmpty)
                                    && old.Core.Definitions = description.Core.Definitions
                                    && old.Core.Types = description.Core.Types
                                    && old.Core.Exports = description.Core.Exports
                                    && old.Core.Externals = description.Core.Externals))
                            ->
                            Ok old
                        | _ ->
                            let imports =
                                [ for dependency in dependencies do
                                      for KeyValue(name, method) in parts[dependency].Methods -> name, method ]
                                |> Map.ofList

                            let layouts =
                                [ for dependency in dependencies do
                                      for KeyValue(name, layout) in parts[dependency].Layouts -> name, layout ]
                                |> Map.ofList

                            let methods, classes = bind context library imports layouts

                            let links =
                                { Emit.unlinked with
                                    Methods = methods
                                    Classes = classes
                                    Shapes = Some shapeAssembly
                                    Part = true }

                            let own = Map.ofList [ id, description.Core ]

                            let roots =
                                [ for definition in Definitions.ofModule description.Core -> definition.Name ]

                            Emit.linked
                                (partName id)
                                library
                                contents
                                own
                                schemes
                                imports
                                layouts
                                roots
                                []
                                None
                                links
                                Map.empty
                                false
                            |> Result.map (fun (bytes, program) ->
                                compiled.Add id

                                let methods =
                                    [ for method in program.Methods do
                                          if not method.Imported && method.Definition.IsSome then
                                              { Module = id; Name = method.Name }, method ]
                                    |> Map.ofList

                                let layouts =
                                    [ for KeyValue(name, layout) in program.Types do
                                          if name.Module = id then
                                              name, layout ]
                                    |> Map.ofList
                                // Only the surface an importer can name invalidates it; private code and private types do not.
                                let publicSignatures =
                                    signatures (fun id -> parts[id].Stamp) methods
                                    |> Map.filter (fun name _ -> description.Core.Exports.Contains name.Name)

                                let publicLayouts =
                                    match Map.tryFind id publicTypes with
                                    | Some names -> layouts |> Map.filter (fun name _ -> names.Contains name.Name)
                                    | None -> layouts

                                let uses = Dictionary<GlobalName, Map<string, Site>>()

                                for method in program.Methods do
                                    if not method.Imported then
                                        let name =
                                            { Module = method.Home.Id
                                              Name = method.Owner }

                                        method.Body
                                        |> Flat.iterate (fun code ->
                                            match code.Op with
                                            | Flat.Op.External(view, _, _) ->
                                                let had =
                                                    match uses.TryGetValue name with
                                                    | true, had -> had
                                                    | _ -> Map.empty

                                                if not (had.ContainsKey view) then
                                                    uses[name] <- had.Add(view, code.Site)
                                            | _ -> ())

                                let stamp =
                                    match Map.tryFind id cache.Parts with
                                    | Some old when old.Signatures = publicSignatures && old.Layouts = publicLayouts ->
                                        old.Stamp
                                    | _ -> obj ()

                                { Core = description.Core
                                  Bytes = bytes
                                  Dependencies = needed
                                  Methods = methods
                                  Signatures = publicSignatures
                                  Layouts = publicLayouts
                                  Stamp = stamp
                                  Uses = uses |> Seq.map (|KeyValue|) |> Map.ofSeq })

                    part
                    |> Result.map (fun part ->
                        parts <- parts.Add(id, part)
                        files[partName id] <- part.Bytes)

        and bind
            (context: Context)
            (library: Library.Library)
            (imports: Map<GlobalName, Flat.Method>)
            (layouts: Map<GlobalName, Flat.TypeLayout>)
            =
            let home id =
                match Map.tryFind id bound with
                | Some found -> found
                | None ->
                    let part = parts[id]

                    let reusable =
                        Map.tryFind id cache.Bound
                        |> Option.filter (fun old ->
                            shapes = cache.Shapes
                            &&
                            // Equal public signatures do not guarantee that private aliases and types still exist.
                            obj.ReferenceEquals(old.Part, part))

                    let found =
                        match reusable with
                        | Some old ->
                            shared[partName id] <- old.Assembly
                            { old with Part = part }
                        | None ->
                            let assembly = context.LoadFromAssemblyName(AssemblyName(partName id))

                            let methods =
                                assembly
                                    .GetType(homeName id, true)
                                    .GetMethods(
                                        BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly
                                    )
                                |> Array.map (fun method -> method.Name, method)
                                |> Map.ofArray

                            let classes =
                                part.Layouts
                                |> Map.toList
                                |> List.choose (fun (name, _) ->
                                    if library.Types.ContainsKey name || (TypeText.primitive name).IsSome then
                                        None
                                    else
                                        Some(name, assembly.GetType($"{homeName id}+{name.Name}", true)))
                                |> Map.ofList

                            { Part = part
                              Assembly = assembly
                              Methods = methods
                              Classes = classes }

                    bound <- bound.Add(id, found)
                    found

            let methods =
                imports
                |> Map.map (fun name (item: Flat.Method) ->
                    let methodName =
                        if item.IsValue then
                            (if item.Keys.IsEmpty then $"{item.Name}.get" else item.Name)
                        else
                            item.Name

                    (home name.Module).Methods[methodName])

            let classes =
                layouts
                |> Map.toList
                |> List.choose (fun (name, _) ->
                    if library.Types.ContainsKey name || (TypeText.primitive name).IsSome then
                        None
                    else
                        Some(name, (home name.Module).Classes[name]))
                |> Map.ofList

            methods, classes

        let mutable failure = None

        for id in required |> Seq.sort do
            match make id with
            | Error problems -> failure <- Some problems
            | _ -> ()

        match failure with
        | Some problems -> Error problems
        | None ->
            let method (name: GlobalName) = parts[name.Module].Methods[name]
            let reached = HashSet<GlobalName>()

            let uses =
                Dictionary<string, struct (Module * string * int)>(StringComparer.Ordinal)

            let rec reach name =
                if reached.Add name then
                    let home = descriptions[name.Module]
                    let references = home.References[name]

                    for KeyValue(view, site) in
                        (Map.tryFind name parts[name.Module].Uses |> Option.defaultValue Map.empty) do
                        uses.TryAdd(view, struct (home.Core, name.Name, site)) |> ignore

                    for target in references.Globals do
                        reach target

            for root in roots @ Option.toList main do
                reach root
            // Collection visitors call their listing even when no source expression names it.
            for KeyValue(_, listed) in contents do
                if
                    parts.ContainsKey listed.Module
                    && parts[listed.Module].Methods.ContainsKey listed
                then
                    reach listed

            let eager =
                [ for name in reached |> Seq.sort do
                      if (method name).IsValue && (method name).Keys.IsEmpty then
                          name ]

            let imports = reached |> Seq.map (fun name -> name, method name) |> Map.ofSeq
            let layouts = Dictionary<GlobalName, Flat.TypeLayout>()

            let rec needType =
                function
                | ElmType.Named(name, items) ->
                    List.iter needType items

                    match
                        Map.tryFind name.Module parts
                        |> Option.bind (fun part -> Map.tryFind name part.Layouts)
                    with
                    | Some layout when layouts.TryAdd(name, layout) ->
                        for _, fields in layout.Info.Cases do
                            List.iter needType fields
                    | _ -> ()
                | ElmType.Function(argument, result) ->
                    needType argument
                    needType result
                | ElmType.Tuple items -> List.iter needType items
                | ElmType.Record(fields, _) ->
                    for KeyValue(_, kind) in fields do
                        needType kind
                | _ -> ()

            for KeyValue(_, method) in imports do
                List.iter needType method.Keys

                for parameter in method.Parameters do
                    needType parameter.Type

                needType method.Result

            let layouts = layouts |> Seq.map (|KeyValue|) |> Map.ofSeq
            let uses = uses |> Seq.map (|KeyValue|) |> Map.ofSeq

            let key =
                { Name = name
                  Roots = roots
                  Main = main
                  Eager = eager
                  Api = parts |> Map.map (fun _ part -> part.Stamp)
                  Uses =
                    uses
                    |> Map.map (fun _ struct (home, owner, site) -> home.Id, owner, home.Sites[site])
                  // Alias initialisers are emitted again in the entry image, whose PDB must follow their source too.
                  AliasSources =
                    imports
                    |> Map.toSeq
                    |> Seq.choose (fun (_, item) ->
                        match item.Definition.Value.Body.Form with
                        | Form.Global _
                        | Form.External _
                        | Form.Constructor _ -> Some(item.Home.Id, (item.Home.Path, item.Home.SourceHash))
                        | _ -> None)
                    |> Map.ofSeq }

            let entry =
                match cache.Link with
                | Some(old, bytes) when old = key -> Ok bytes
                | _ ->
                    let methods, classes = bind context library imports layouts

                    let links =
                        { Emit.unlinked with
                            Methods = methods
                            Classes = classes
                            Shapes = Some shapeAssembly }

                    Emit.linked
                        name
                        library
                        contents
                        Map.empty
                        schemes
                        imports
                        layouts
                        (roots @ eager |> List.distinct)
                        roots
                        main
                        links
                        uses
                        valueMain
                    |> Result.map fst

            entry
            |> Result.map (fun entry ->
                let assemblies =
                    Map.ofList
                        [ yield shapeName, shapeBytes
                          for KeyValue(id, part) in parts do
                              yield partName id, part.Bytes
                          yield name, entry ]

                let references =
                    assemblies
                    |> Map.map (fun _ bytes ->
                        use stream = new MemoryStream(bytes, false)
                        use reader = new System.Reflection.PortableExecutable.PEReader(stream)

                        let metadata =
                            System.Reflection.Metadata.PEReaderExtensions.GetMetadataReader reader

                        [ for handle in metadata.AssemblyReferences do
                              let target = metadata.GetString(metadata.GetAssemblyReference(handle).Name)

                              if assemblies.ContainsKey target then
                                  target ])

                { Descriptions = descriptions
                  Parts = parts
                  Bound = bound
                  Link = Some(key, entry)
                  Shapes = shapes
                  ShapeBytes = Some shapeBytes
                  ShapeAssembly = Some shapeAssembly },
                { Entry = name
                  Assemblies = assemblies
                  References = references },
                List.ofSeq compiled))
