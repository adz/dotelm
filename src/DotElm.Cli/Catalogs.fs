/// Reads the files of the libraries: signatures, packages, and each library's own manifest and modules.
module DotElm.Cli.Catalogs

open System
open System.Collections.Generic
open System.IO
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources

/// The files of these kinds in a folder, or in all folders within it, by their place from `root`.
let private under root folder depth patterns : Flow<Host, FileSystemError, (string * string) list> = flow {
    let folder = Path.Combine(root, folder)
    let! there = FileSystem.directoryExists folder
    if there then
        let! found = patterns |> Flow.traverse (fun pattern -> FileSystem.getFiles folder pattern depth)
        return!
            Seq.concat found
            |> Flow.traverse (fun path ->
                FileSystem.readAllText path
                |> Flow.map (fun text -> Path.GetRelativePath(root, path).Replace('\\', '/'), text))
    else
        return []
}

[<Literal>]
let private Signatures = "library-signatures"

let private packagesIn (signatures: string) : (string * string) list =
    signatures.Split '\n'
    |> List.ofArray
    |> List.collect (fun line ->
        match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray with
        | [ "package"; name; version; "in"; folder ] -> [ $"{name}@{version}", folder ]
        | _ -> [])

/// The packages in these folders of signatures, by name with their versions.
let packages (root: string) (signatures: string list) : Flow<Host, string, Map<string, string>> =
    signatures
    |> Flow.traverse (fun folder -> under root folder SearchOption.TopDirectoryOnly [ "*.txt" ])
    |> Flow.map (
        List.concat
        >> List.collect (snd >> packagesIn)
        >> List.map (fun (id, _) -> id.Split('@')[0], id.Split('@')[1])
        >> Map.ofList
    )
    |> Flow.mapError string

/// The files that a catalog is built from: the signatures in these folders, and the packages that they are about.
let read (root: string) (signatures: string list) : Flow<Host, FileSystemError, Map<string, string>> = flow {
    let! signatures =
        signatures
        |> Flow.traverse (fun folder ->
            under root folder SearchOption.TopDirectoryOnly [ "*.txt" ]
            |> Flow.map (List.map (fun (path, text) -> Signatures + "/" + Path.GetFileName path, text)))
        |> Flow.map List.concat
    let! packages =
        signatures
        |> List.collect (snd >> packagesIn)
        |> Flow.traverse (fun (_, folder) -> under root folder SearchOption.AllDirectories [ "elm.json"; "*.elm" ])
    return Map.ofList (signatures @ List.concat packages)
}

/// The files that make up the library in a folder, by their place in it.
let filesOf (folder: string) : Flow<Host, string, Map<string, string>> =
    flow {
        let! beside = under folder "" SearchOption.TopDirectoryOnly [ "elm.json"; "*.bind.json" ]
        let! modules = under folder "src" SearchOption.AllDirectories [ "*.elm" ]
        return Map.ofList (beside @ modules)
    }
    |> Flow.mapError string

type private Manifest = { Name: string; Version: string; Exposed: string list; Dependencies: (string * string) list }

let private strings (element: JsonElement) = [ for item in element.EnumerateArray() -> item.GetString() ]

let private manifest (text: string) : Result<Manifest, string> =
    try
        use document = JsonDocument.Parse text
        let root = document.RootElement
        if root.ValueKind <> JsonValueKind.Object then
            Error "no object"
        else
            let exposed = root.GetProperty "exposed-modules"
            let exposedModules =
                if exposed.ValueKind = JsonValueKind.Array then
                    strings exposed
                else
                    [
                        for group in exposed.EnumerateObject() do
                            yield! strings group.Value
                    ]
            let dependencies = [
                for item in root.GetProperty("dependencies").EnumerateObject() -> item.Name, item.Value.GetString()
            ]
            Ok {
                Name = root.GetProperty("name").GetString()
                Version = root.GetProperty("version").GetString()
                Exposed = exposedModules
                Dependencies = dependencies
            }
    with
    | :? JsonException
    | :? InvalidOperationException
    | :? KeyNotFoundException as problem -> Error problem.Message

/// Whether a version satisfies a range written as `1.0.0 <= v < 2.0.0`.
let private satisfies (range: string) (version: string) =
    try
        match range.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray with
        | [ low; "<="; "v"; "<"; high ] ->
            let parsed = Version.Parse version
            Version.Parse low <= parsed && parsed < Version.Parse high
        | _ -> false
    with
    | :? FormatException
    | :? ArgumentException -> false

/// The module that a list for `dotelm bind` beside elm.json has written.
let private boundModule (file: string, text: string) : string option =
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

let private atItsStart = { Start = { Offset = 0; Line = 1; Column = 1 }; End = { Offset = 0; Line = 1; Column = 1 } }

/// An error in the elm.json of a library, which nobody but its author can correct.
let private wrong (folder: string) (code: string, expected: string, found: string) : Diagnostic = {
    Id = $"{folder}/elm.json:{code}:{expected}:{found}"
    Code = code
    Path = folder + "/elm.json"
    Range = atItsStart
    Expected = expected
    Found = found
    Hint =
        match code with
        | "R020" ->
            "Keep what dotelm bind writes unexposed; "
            + "expose your own module, such as a record of functions a test can replace."
        | _ -> "Correct the library, or remove it from dotelm.json."
    Related = []
}

/// What is wrong with what a library says of itself, beside packages with these names and versions.
let private wrongIn (files: Map<string, string>) (packages: string list) (library: Manifest) = [
    for name, range in library.Dependencies do
        match packages |> List.tryFind (fun id -> id.Split('@')[0] = name) with
        | Some found when satisfies range (found.Split('@')[1]) -> ()
        | Some found -> "K002", $"{name} {range}", found.Split('@')[1]
        | None -> "K002", $"{name} {range}", "no such package"
    if packages |> List.exists (fun other -> other.Split('@')[0] = library.Name) then
        "K002", "a new package name", library.Name
    for name in library.Exposed do
        if not (files.ContainsKey $"src/{name.Replace('.', '/')}.elm") then
            "K002", $"source for exposed module {name}", "no such file"
    for file, text in Map.toList files do
        match boundModule (file, text) with
        | Some name when List.contains name library.Exposed ->
            // It is .NET as it is. The library offers a module of its own, which a test can replace.
            "R020",
            "only modules written by hand exposed",
            $"exposed module {name}, which dotelm bind writes from {file}"
        | _ -> ()
]

/// What is wrong with what these libraries say of themselves, each beside the packages in the folder `root` and the
/// ones before it. Whether their code is right is another question. After the first library with something wrong it
/// looks no further, because the others can depend on that one.
let problems (root: string) (folders: string list) : Flow<Host, string, Diagnostic list> =
    let rec next packages folders = flow {
        match folders with
        | [] -> return []
        | (folder: string) :: others ->
            let! files = filesOf folder
            let library =
                match Map.tryFind "elm.json" files with
                | None -> Error("a package's elm.json", "no such file")
                | Some text ->
                    let expected = "a package's elm.json, with name, version, exposed-modules and dependencies"
                    manifest text |> Result.mapError (fun reason -> expected, reason)
            match library with
            | Error(expected, found) -> return [ wrong folder ("K002", expected, found) ]
            | Ok library ->
                match wrongIn files packages library with
                | [] -> return! next ($"{library.Name}@{library.Version}" :: packages) others
                | found -> return List.map (wrong folder) found
    }
    flow {
        let! signatures = under root Signatures SearchOption.TopDirectoryOnly [ "*.txt" ] |> Flow.mapError string
        let packages = signatures |> List.collect (snd >> packagesIn) |> List.map fst
        return! next packages folders
    }

/// The name and version in the elm.json of the library in this folder.
let package (folder: string) : Flow<Host, string, (string * string) option> =
    FileSystem.readAllText (Path.Combine(folder, "elm.json"))
    |> Flow.map (manifest >> Result.toOption >> Option.map (fun found -> found.Name, found.Version))
    |> Flow.mapError string

let private isPackage (manifest: string) : bool =
    try
        use document = JsonDocument.Parse manifest
        match document.RootElement.TryGetProperty "type" with
        | true, kind -> kind.ValueKind = JsonValueKind.String && kind.GetString() = "package"
        | _ -> false
    with :? JsonException ->
        false

/// Whether the project in this folder is a library, not an application.
let isLibrary (folder: string) : Flow<Host, string, bool> =
    flow {
        let path = Path.Combine(folder, "elm.json")
        let! there = FileSystem.fileExists path
        if there then return! FileSystem.readAllText path |> Flow.map isPackage else return false
    }
    |> Flow.mapError string

let private listedIn (manifest: string) : string list option =
    try
        use document = JsonDocument.Parse manifest
        let names (part: string) =
            match document.RootElement.TryGetProperty part with
            | true, value when value.ValueKind = JsonValueKind.Object ->
                let value =
                    match value.TryGetProperty "direct" with
                    | true, direct when direct.ValueKind = JsonValueKind.Object -> direct
                    | _ -> value
                Some [ for package in value.EnumerateObject() -> package.Name ]
            | _ -> None
        names "dependencies" |> Option.map (fun found -> found @ Option.defaultValue [] (names "test-dependencies"))
    with :? JsonException ->
        None

let private packageName (manifest: string) : string option =
    try
        use document = JsonDocument.Parse manifest
        match document.RootElement.TryGetProperty "name" with
        | true, name when name.ValueKind = JsonValueKind.String -> Some(name.GetString())
        | _ -> None
    with :? JsonException ->
        None

/// The names of the packages that a project may import from: those in its elm.json, and the libraries in the folders
/// that its dotelm.json names. Nothing when it has no elm.json, or one without a list: then it may from every one.
let listed (project: string) (folders: string list) : Flow<Host, string, string list option> =
    let manifest folder = flow {
        let path = Path.Combine(folder, "elm.json")
        let! there = FileSystem.fileExists path
        if there then
            let! text = FileSystem.readAllText path
            return Some text
        else
            return None
    }
    flow {
        let! own = manifest project
        match own |> Option.bind listedIn with
        | None -> return None
        | Some names ->
            let! others = folders |> Flow.traverse manifest
            return Some(names @ List.choose (Option.bind packageName) others)
    }
    |> Flow.mapError string
