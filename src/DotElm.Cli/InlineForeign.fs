/// Reads .NET members requested by library source and makes ordinary, statically called boundary methods.
module internal DotElm.Cli.InlineForeign

open System
open System.IO
open System.Reflection
open System.Security
open System.Security.Cryptography
open System.Text
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources
open DotElm.Core
open DotElm.Programs

type private ElmType = { Name: string; Package: string; Arguments: ElmType list }

/// A case of a custom type in Elm. The method gets a function that makes it.
type private ElmCase = { Name: string; Of: ElmType; Fields: ElmType list }

type private Binding = {
    Package: string
    Module: string
    Name: string
    Path: string
    Line: int
    Member: string
    Operation: string
    Pure: bool
    Reason: string option
    Signature: string
    Types: ElmType list
    Cases: ElmCase list
}

let rec private elmType (element: JsonElement) = {
    Name = element[0].GetString()
    Package = element[1].GetString()
    Arguments = element.EnumerateArray() |> Seq.skip 2 |> Seq.map elmType |> List.ofSeq
}

let private elmTypes (element: JsonElement) (name: string) =
    element.GetProperty(name).EnumerateArray() |> Seq.map elmType |> List.ofSeq

let private elmCase (element: JsonElement) = {
    Name = element.GetProperty("name").GetString()
    Of = elmType (element.GetProperty "makes")
    Fields = elmTypes element "fields"
}

let private read (element: JsonElement) =
    let text name = element.GetProperty(name: string).GetString()
    {
        Package = text "package"
        Module = text "module"
        Name = text "function"
        Path = text "path"
        Line = element.GetProperty("line").GetInt32()
        Member = text "member"
        Operation = text "operation"
        Pure = element.GetProperty("pure").GetBoolean()
        Reason = text "reason" |> Option.ofObj
        Signature = text "signature"
        Types = elmTypes element "types"
        Cases = element.GetProperty("cases").EnumerateArray() |> Seq.map elmCase |> List.ofSeq
    }

let private core name (kind: ElmType) =
    kind.Name = name && kind.Package.StartsWith("elm/core@", StringComparison.Ordinal)

let private key (kind: ElmType) = $"{kind.Package} {kind.Name}"
let private keyOf (name: GlobalName) =
    let qualified = String.concat "." (name.Module.Name @ [ name.Name ])
    $"{name.Module.Package} {qualified}"

let rec private matches shape kind =
    match shape, kind.Arguments with
    | Bind.Empty, [] -> kind.Name = "()" && kind.Package = ""
    | Bind.Number _, [] -> core "Basics.Int" kind
    | Bind.Real _, [] -> core "Basics.Float" kind
    | Bind.Truth, [] -> core "Basics.Bool" kind
    | (Bind.Text | Bind.Name _), [] -> core "String.String" kind
    | (Bind.Object(name, _) | Bind.Held(name, _, _)), [] -> name = key kind
    | (Bind.Optional shape | Bind.Chosen shape), [ inner ] -> core "Maybe.Maybe" kind && matches shape inner
    | Bind.Many shape, [ inner ] -> core "List.List" kind && matches shape inner
    | Bind.Pair(first, second), [ left; right ] ->
        kind.Name = "tuple" && kind.Package = "" && matches first left && matches second right
    | Bind.Table(first, second), _ -> matches (Bind.Many(Bind.Pair(first, second))) kind
    | _ -> false

/// Prefer the overload with Elm's own widths when .NET has several numeric widths with the same Elm type.
let rec private conversionCost =
    function
    | Bind.Number kind when kind <> typeof<int64> -> 1
    | Bind.Real kind when kind <> typeof<double> -> 1
    | Bind.Name _ -> 1
    | Bind.Optional inner
    | Bind.Chosen inner
    | Bind.Many inner -> conversionCost inner
    | Bind.Pair(first, second)
    | Bind.Table(first, second) -> conversionCost first + conversionCost second
    | _ -> 0

let private knowsFailure (known: Map<string, Type>) kind =
    kind.Arguments.IsEmpty && Map.tryFind (key kind) known = Some typeof<Failure>

let private label binding = $"{binding.Path}:{binding.Line}: {binding.Module}.{binding.Name} ({binding.Member})"

let private checkPurity binding (call: Bind.Call) =
    if not binding.Pure then
        Ok call
    else
        match Purity.inspect call.Member with
        | Purity.Answer.Pure ->
            // Who only uses the library can't change it.
            if binding.Reason.IsSome && binding.Package = "app" then
                Say.asideLine $"{label binding}: warning: {Purity.needless}"
            Ok call
        | Purity.Answer.NotKnown _ when binding.Reason.IsSome -> Ok call
        | Purity.Answer.NotKnown(path, reason) ->
            Error(Purity.notKnown (Purity.describe path reason) "remove pure and declare a Task")
        | Purity.Answer.NotPure(path, reason) ->
            let details = Purity.describe path reason
            Error $"{Purity.notPureCode}: not pure: {details}. Remove pure and declare a Task."

let private select binding (inputs: ElmType list) output candidates =
    let fits (call: Bind.Call) =
        let given = Bind.inputs call
        given.Length = inputs.Length && List.forall2 matches given inputs && matches call.Output output
    let cost (call: Bind.Call) = Bind.inputs call @ [ call.Output ] |> List.sumBy conversionCost
    let possible = List.choose (Result.toOption) candidates
    match List.filter fits possible |> List.sortBy cost with
    | [ found ] -> Ok found
    | first :: second :: _ when cost first < cost second -> Ok first
    | _ :: _ as several ->
        let shown = several |> List.map (fun call -> string call.Member) |> String.concat "; "
        Error $"Several members have this Elm type: {shown}. Call the one you mean in a method of your own."
    | [] ->
        match possible |> List.map Bind.signature |> List.distinct |> List.sort with
        | [] ->
            let reasons =
                candidates
                |> List.choose (function
                    | Error reason -> Some reason
                    | Ok _ -> None)
                |> List.distinct
                |> String.concat "; "
            Error $"Declared {binding.Signature}, which does not fit: {reasons}."
        | types ->
            let offered = String.concat "; " types
            Error $"Declared {binding.Signature}, but .NET offers: {offered}. Change the annotation or the member."

let private clrName binding =
    match binding.Operation with
    | "new" -> binding.Member + "..ctor"
    | _ -> binding.Member

let private wanted binding total : Bind.Wanted = {
    Elm = binding.Name
    Method = clrName binding
    Pure = binding.Pure
    Total = total
    PureBecause = None
    NeverNull = false
    Effect = None
    Borrowed = false
}

let private shortName (kind: ElmType) = kind.Name.Substring(kind.Name.LastIndexOf '.' + 1)

/// The custom type that has the cases of a union, as the library's author can paste it.
let private definition (name: string) (cases: Bind.Case list) =
    let field (_, shape) =
        let text = Bind.elm shape
        if text.Contains ' ' && not (text.StartsWith "( ") then $"({text})" else text
    let one (case: Bind.Case) = String.concat " " (case.Name :: List.map field case.Fields)
    $"type {name}\n    = " + String.concat "\n    | " (List.map one cases)

/// The cases of a union in the order of Elm's type, when that has the same ones with the same fields.
let private inOrder binding error (kind: Type) (cases: Bind.Case list) =
    let own = binding.Cases |> List.filter (fun case -> case.Of = error)
    let fits (case: ElmCase) (other: Bind.Case) =
        case.Fields.Length = other.Fields.Length && List.forall2 matches (List.map snd other.Fields) case.Fields
    let named (case: ElmCase) = cases |> List.tryFind (fun other -> other.Name = case.Name)
    let isOwn (case: Bind.Case) = own |> List.exists (fun other -> other.Name = case.Name)
    let listed (names: string list) = String.concat ", " names
    let differences = [
        match cases |> List.filter (isOwn >> not) |> List.map _.Name with
        | [] -> ()
        | missing -> $"it has no {listed missing}"
        match own |> List.filter (named >> Option.isNone) |> List.map _.Name with
        | [] -> ()
        | more -> $".NET has no {listed more}"
        match own |> List.filter (fun case -> named case |> Option.exists (fits case >> not)) |> List.map _.Name with
        | [] -> ()
        | other -> $"the fields differ in {listed other}"
    ]
    if own.IsEmpty then
        Error(
            $"Its Task fails with {kind.FullName}. Declare a custom type with the same cases in the module "
            + $"{binding.Module}, without type parameters and invariants:\n\n{definition kind.Name cases}\n"
        )
    elif not differences.IsEmpty then
        let name = shortName error
        let reasons = String.concat "; " differences
        Error $"{name} does not have the cases of {kind.FullName}: {reasons}. This fits:\n\n{definition name cases}\n"
    else
        Ok(List.choose named own)

/// What the work can fail with, compared with the first type of the `Task`.
let private withProblem known binding error (call: Bind.Call) =
    match call.Work with
    | None when knowsFailure known error -> Ok call
    | None ->
        let failure = "an opaque Elm error type backed by DotElm.Core.Failure"
        Error $"Declare a Task with {failure}; found {binding.Signature}."
    | Some { Problem = Bind.Plain shape } when matches shape error -> Ok call
    | Some { Problem = Bind.Plain _ } ->
        Error $"Declared {binding.Signature}, but .NET offers: {Bind.signature call}. Change the annotation."
    | Some({ Problem = Bind.Cases(kind, cases) } as work) ->
        inOrder binding error kind cases
        |> Result.map (fun cases -> { call with Work = Some { work with Problem = Bind.Cases(kind, cases) } })

let private bind assemblies objectShapes known binding =
    let inputs = List.take (binding.Types.Length - 1) binding.Types
    let answer = List.last binding.Types
    let choose total output =
        Bind.candidates assemblies objectShapes (wanted binding total)
        |> Result.bind (select binding inputs output)
        |> Result.bind (checkPurity binding)
    let result =
        match answer.Arguments with
        | [ error; output ] when core "Platform.Task" answer ->
            if binding.Pure then
                Error "A .NET binding returning a Task must not say pure. Remove the claim."
            else
                choose false output |> Result.bind (withProblem known binding error)
        | _ when not binding.Pure ->
            Error(
                $"Expected a Task or a pure claim, but the annotation is {binding.Signature}. "
                + "Add pure if the function has no effects."
            )
        | [ error; output ] when core "Result.Result" answer && knowsFailure known error -> choose false output
        | _ -> choose true answer
    result |> Result.mapError (fun reason -> $"{label binding}: {reason}")

let private references (assemblies: Assembly list) =
    assemblies
    |> List.filter (fun assembly -> not (PurityEffects.isSharedPath assembly.Location))
    |> List.map _.Location
    |> List.distinct
    |> List.sort

/// The version of .NET that the wrappers are built for: what the library needs itself, and otherwise the oldest that
/// dotelm's programs work on.
let private framework (assemblies: Assembly list) =
    assemblies
    |> List.choose (fun assembly ->
        assembly.GetCustomAttribute<Runtime.Versioning.TargetFrameworkAttribute>()
        |> Option.ofObj
        |> Option.map (fun target -> Runtime.Versioning.FrameworkName target.FrameworkName)
        |> Option.filter (fun target -> target.Identifier = ".NETCoreApp")
        |> Option.map _.Version)
    |> List.fold max (Version(8, 0))

let private projectText (version: Version) paths =
    let entries =
        paths
        |> List.map (fun path -> $"    <Reference Include=\"{SecurityElement.Escape path}\" Private=\"false\" />")
        |> String.concat "\n"
    $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net{version.Major}.{version.Minor}</TargetFramework>
    <PathMap>$(MSBuildProjectDirectory)=/dotelm/inline</PathMap>
    <Nullable>enable</Nullable>
    <NuGetAudit>false</NuGetAudit>
  </PropertyGroup>
  <ItemGroup>
{entries}
  </ItemGroup>
</Project>
"""

/// The members were found in the .NET that dotelm runs on, which can have more than the one of the library.
let private olderNet (version: Version) reason =
    if version.Major >= Environment.Version.Major then
        reason
    else
        $"{reason}\nThis was built for .NET {version.Major}. A library with a .NET project for "
        + $"net{Environment.Version.Major}.0 can use what is newer, and its programs need that .NET too."

let private build folder source assemblies : Flow<Host, string, string> = flow {
    let platform = [
        typeof<DotElm.ElmAttribute>.Assembly
        typeof<Failure>.Assembly
        typeof<Task<string, string>>.Assembly
        typeof<Never>.Assembly
        typeof<Flow<unit, unit, unit>>.Assembly
        typeof<string list>.Assembly
    ]
    let referred = platform @ assemblies
    let version = framework referred
    let code = projectText version (references referred)
    let versions = referred |> List.map (fun found -> string found.ManifestModule.ModuleVersionId)
    let fingerprint = String.concat "\n" (source :: projectText version [] :: List.sort versions)
    let hash = SHA256.HashData(Encoding.UTF8.GetBytes fingerprint)
    let name = "DotElm.Inline." + Convert.ToHexString(hash).Substring(0, 24)
    let directory = Path.Combine(folder, "obj", "dotelm-inline", name)
    let project = Path.Combine(directory, name + ".csproj")
    let target = Path.Combine(directory, name + ".dll")
    let write path text = FileSystem.writeAllText path text |> Flow.mapError string
    let make = flow {
        do! write project code
        do! write (Path.Combine(directory, "Bindings.cs")) source
        let! found = Libraries.buildGenerated project directory |> Flow.mapError (olderNet version)
        let! bytes = FileSystem.readAllBytes found |> Flow.mapError string
        do! Files.writeAtomic target bytes |> Flow.mapError string
    }
    return! Native.madeOnce target make
}

/// Whether an assembly was made for the lines of a library, and so is in no project that a host refers to.
let isMade (path: string) = Path.GetFileName(path).StartsWith("DotElm.Inline.", StringComparison.Ordinal)

let private usedTypes (known: Map<string, Type>) (bindings: Binding list) =
    let rec keys (kind: ElmType) = key kind :: List.collect keys kind.Arguments
    let used = bindings |> List.collect (fun binding -> List.collect keys binding.Types) |> Set.ofList
    known |> Map.toList |> List.filter (fun (name, _) -> Set.contains name used)

let private objectShapes types =
    types |> List.map (fun (name, kind) -> Bind.csharp kind, fun found -> Bind.Object(name, found)) |> Map.ofList

/// When building a package as the project itself, Elm uses the identity `app` for its own types.
let private ownTypeAliases package (types: (string * Type) list) =
    if package = "app" then
        types
        |> List.choose (fun (name, kind) ->
            if name.StartsWith("app ", StringComparison.Ordinal) then Some(name.Substring 4, kind) else None)
    else
        []

let private make (known: Map<string, Type>) folder (package: string) regular bindings = flow {
    if package |> Seq.exists Char.IsWhiteSpace then
        return! Error $"{folder}/elm.json: The .NET binding needs a package name and version with no whitespace."
    let! references = Libraries.references folder
    let assemblies = regular @ List.map Assembly.LoadFrom references |> List.distinct
    let types = usedTypes known bindings
    let shapes = objectShapes types
    let results = List.map (fun binding -> binding, bind assemblies shapes known binding) bindings
    let failures =
        results
        |> List.choose (function
            | _, Error reason -> Some reason
            | _ -> None)
    if not failures.IsEmpty then
        return! Error(String.concat "\n" failures)
    else
        let modules =
            results
            |> List.choose (function
                | binding, Ok call -> Some(binding.Module, call)
                | _ -> None)
            |> List.groupBy fst
            |> List.map (fun (name, group) -> name, List.map snd group)
        return! build folder (Bind.inlineFile package (ownTypeAliases package types) modules) assemblies
}

let private hasDotnet folder =
    Project.sources folder
    |> Flow.map (List.exists (fun (source: SourceFile) -> source.Text.Contains "dotnet"))
    |> Flow.mapError string

let private packageId folder =
    Catalogs.package folder |> Flow.map (Option.map (fun (name, version) -> $"{name}@{version}"))

let private declaredTypes (assemblies: Assembly list) rootPackage =
    let marked =
        assemblies |> List.filter (fun assembly -> assembly.IsDefined(typeof<DotElm.ElmPackageAttribute>, false))
    let provided = Library.load marked
    provided.Types
    |> Map.toList
    |> List.collect (fun (name, kind) ->
        if Some name.Module.Package = rootPackage then
            [ keyOf name, kind; keyOf { name with Module = { name.Module with Package = "app" } }, kind ]
        else
            [ keyOf name, kind ])
    |> Map.ofList

let private makeAll project (library: Native.Own) regular (requests: Binding list) = flow {
    let inProject = requests |> List.exists (fun request -> request.Package = "app")
    let! own = if inProject then packageId project else Flow.succeed None
    let! ownCode = if inProject then ForeignPurity.assembly project else Flow.succeed None
    let! packages = library.Folders |> Flow.traverse packageId
    let byPackage =
        List.zip packages library.Folders
        |> List.choose (fun (package, folder) -> package |> Option.map (fun name -> name, folder))
        |> Map.ofList
        |> Map.add "app" project
    let standard = typeof<Failure>.Assembly :: Libraries.officialCode
    let assemblies = (standard @ List.map Assembly.LoadFrom (Option.toList ownCode @ regular)) |> List.distinct
    let known = declaredTypes assemblies own
    let! made =
        requests
        |> List.groupBy _.Package
        |> List.choose (fun (package, bindings) ->
            Map.tryFind package byPackage |> Option.map (fun folder -> make known folder package assemblies bindings))
        |> Flow.traverse id
    return Option.toList ownCode @ made
}

let private requestsOf (reply: string) =
    if reply.TrimStart().StartsWith("[", StringComparison.Ordinal) then
        use document = JsonDocument.Parse reply
        document.RootElement.EnumerateArray() |> Seq.map read |> List.ofSeq
    else
        // Catalog errors are reported by the command that asked for the project.
        []

let prepare project (library: Native.Own) regular : Flow<Host, string, string list> = flow {
    let folders = library.Folders @ (if library.IsLibrary then [ project ] else []) |> List.distinct
    let! candidates = folders |> Flow.traverse hasDotnet
    if not (List.contains true candidates) then
        return []
    else
        let! reply = Native.said project library Project.Part.Program [] "inline-foreign"
        match requestsOf reply with
        | [] -> return []
        | requests -> return! makeAll project library regular requests
}
