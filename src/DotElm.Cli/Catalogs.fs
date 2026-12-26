/// Reads the libraries that a program may use. The compiler itself only gets their text.
module DotElm.Cli.Catalogs

open System
open System.IO
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler.Checking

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
        |> List.collect (snd >> Bootstrap.packagesIn)
        |> Flow.traverse (fun (_, folder) -> under root folder SearchOption.AllDirectories [ "elm.json"; "*.elm" ])
    return Map.ofList (signatures @ List.concat packages)
}

let private from root signatures : Flow<Host, Diagnostic list, Bootstrap.Catalog> = flow {
    let! files = read root signatures |> Flow.mapError (string >> Bootstrap.unreadable root)
    return! Bootstrap.create files
}

/// The libraries in the folder `root`.
let load root = from root [ Signatures ]

/// The same with the packages that only tests may use.
let loadWithTests root = from root [ Signatures; "verification-signatures" ]

/// The files that make up the library in a folder.
let private filesOf (folder: string) : Flow<Host, Diagnostic list, Map<string, string>> =
    flow {
        let! beside = under folder "" SearchOption.TopDirectoryOnly [ "elm.json"; "*.bind.json" ]
        let! modules = under folder "src" SearchOption.AllDirectories [ "*.elm" ]
        return Map.ofList (beside @ modules)
    }
    |> Flow.mapError (string >> Bootstrap.unreadable folder)

/// Adds the library in a folder.
let add (folder: string) (catalog: Bootstrap.Catalog) : Flow<Host, Diagnostic list, Bootstrap.Catalog> = flow {
    let! files = filesOf folder
    return! Bootstrap.extend (Path.GetFileName(Path.GetFullPath folder)) files catalog
}

/// Whether what these libraries say of themselves is right, each beside the packages in the folder `root` and the ones
/// before it. Whether their code is right is another question.
let areSound (root: string) (folders: string list) : Flow<Host, string, bool> =
    let rec next packages folders = flow {
        match folders with
        | [] -> return true
        | folder :: others ->
            let! files = filesOf folder
            let! id = Bootstrap.identity (Path.GetFileName(Path.GetFullPath folder)) files packages
            return! next (id :: packages) others
    }
    flow {
        let! signatures = under root Signatures SearchOption.TopDirectoryOnly [ "*.txt" ] |> Flow.mapError string
        let packages = signatures |> List.collect (snd >> Bootstrap.packagesIn) |> List.map fst
        return! next packages folders |> Flow.recover (fun _ -> Flow.succeed false)
    }

/// The libraries in the folder `root`, and those in these folders. A library comes after the ones that it uses.
let loadWith root (folders: string list) : Flow<Host, Diagnostic list, Bootstrap.Catalog> =
    (load root, folders) ||> List.fold (fun catalog folder -> catalog |> Flow.bind (add folder))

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
        match own |> Option.bind Bootstrap.listed with
        | None -> return None
        | Some names ->
            let! others = folders |> Flow.traverse manifest
            return Some(names @ List.choose (Option.bind Bootstrap.packageName) others)
    }
    |> Flow.mapError string

/// The same catalog for the project in this folder.
let forProject (folder: string) (catalog: Bootstrap.Catalog) : Flow<Host, Diagnostic list, Bootstrap.Catalog> =
    flow {
        let path = Path.Combine(folder, "elm.json")
        let! settings = Settings.read folder
        let! listed = listed folder settings.Libraries
        let catalog = catalog |> Bootstrap.withRepeatedImports settings.RepeatedImports |> Bootstrap.withListed listed
        let! there = FileSystem.fileExists path |> Flow.mapError string
        if there then
            let! manifest = FileSystem.readAllText path |> Flow.mapError string
            return Bootstrap.forProject manifest catalog
        else
            return catalog
    }
    |> Flow.mapError (Bootstrap.unreadable folder)
