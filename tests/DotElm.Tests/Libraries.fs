/// Checks the pinned libraries, and small applications beside them, the way a whole project is checked.
module DotElm.Tests.Libraries

open System
open System.IO
open System.Security.Cryptography
open System.Text
open DotElm.Compiler
open DotElm.Compiler.Checking

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
/// The compiler in Elm as a program. Making it takes a minute, so all tests wait for the same one.
let quickCompiler = lazy (DotElm.Cli.Native.compiler |> DotElm.Cli.Host.run |> Result.defaultWith failwith)

let files () =
    DotElm.Cli.Catalogs.read root [ "library-signatures" ]
    |> DotElm.Cli.Host.run
    |> Result.defaultWith (string >> failwith)

/// The library in a folder, beside the pinned ones.
let withLibrary folder = DotElm.Cli.Catalogs.loadWith root [ folder ] |> DotElm.Cli.Host.run

let build files =
    match Bootstrap.create files with
    | Ok catalog -> catalog
    | Error problems -> failwith (Diagnostics.text problems)

/// The pinned libraries, for every test that does not change them. Nothing here can be changed, so tests share it.
let catalog = lazy build (files ())
let private checkedLibraries =
    lazy
        (let snapshot, reply = Session.empty catalog.Value |> Session.update 0L []
         if not reply.Diagnostics.IsEmpty then failwith (Diagnostics.text reply.Diagnostics)
         snapshot,
         Session.modules snapshot
         |> Map.map (fun _ item -> Core.Lower.run (Bootstrap.meanings catalog.Value) reply.Interfaces item))

/// The libraries checked, ready for an application to be added.
let withLibraries () = fst checkedLibraries.Value

/// The core of the libraries and of these application modules, with their interfaces.
let coreOf (application: SourceFile list) =
    let libraries, core = checkedLibraries.Value
    let snapshot, reply = Session.update 1L (List.map Session.Replace application) libraries
    if not reply.Diagnostics.IsEmpty then failwith (Diagnostics.text reply.Diagnostics)
    let modules =
        Session.modules snapshot
        |> Map.map (fun id item ->
            match Map.tryFind id core with
            | Some known -> known
            | None -> Core.Lower.run (Bootstrap.meanings catalog.Value) reply.Interfaces item)
    modules, reply.Interfaces

let problemsOf files =
    match Bootstrap.create files with
    | Ok _ -> []
    | Error problems -> problems

/// Replaces the only occurrence of some text in one file.
let change path (before: string) (after: string) (files: Map<string, string>) =
    let text = files[path]
    let parts = text.Split before
    if parts.Length <> 2 then failwith $"'{before}' occurs {parts.Length - 1} times in {path}"
    files.Add(path, String.Join(after, parts))

/// Changes a library source and the hash that pins it, which only a test may do.
let changeSource signatures path before after (files: Map<string, string>) =
    let hash (text: string) = Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))
    let changed = change path before after files
    change signatures (hash files[path]) (hash changed[path]) changed

/// An application module, named by its own header.
let moduleOf (text: string) : SourceFile =
    let name =
        match (Parser.parsePartial text).Tree with
        | Some tree -> tree.Header.Value.Name.Value
        | None -> failwith "the header does not parse"
    { Id = { Package = "app"; Name = name }; Path = String.Join("/", name) + ".elm"; Text = text }

/// Checks every library module and these application modules.
let checkAll catalog (application: string list) : Session.Reply = Session.check (List.map moduleOf application) catalog

let errors (reply: Session.Reply) = reply.Diagnostics
let errorsIn (name: string) (reply: Session.Reply) =
    reply.Diagnostics |> List.filter (fun item -> item.Path = name.Replace('.', '/') + ".elm")
let contract (name: string) (reply: Session.Reply) =
    reply.Interfaces |> Map.pick (fun id contract -> if String.Join(".", id.Name) = name then Some contract else None)
let published (name: string) (reply: Session.Reply) =
    reply.Interfaces |> Map.exists (fun id _ -> String.Join(".", id.Name) = name)
