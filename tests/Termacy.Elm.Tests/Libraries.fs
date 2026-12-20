/// Checks the pinned libraries, and small applications beside them, the way a whole project is checked.
module Termacy.Elm.Tests.Libraries

open System
open System.IO
open System.Security.Cryptography
open System.Text
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
let files () = Bootstrap.read root

let build files =
    match Bootstrap.create files with
    | Ok catalog -> catalog
    | Error problems -> failwith (Diagnostics.text problems)

let problemsOf files =
    match Bootstrap.create files with
    | Ok _ -> []
    | Error problems -> problems

/// Replaces the only occurrence of some text in one file.
let change path (before: string) (after: string) (files: Map<string, string>) =
    let text = files[path]
    let parts = text.Split before

    if parts.Length <> 2 then
        failwith $"'{before}' occurs {parts.Length - 1} times in {path}"

    files.Add(path, String.Join(after, parts))

/// Changes a library source and the hash that pins it, which only a test may do.
let changeSource signatures path before after (files: Map<string, string>) =
    let hash (text: string) =
        Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes text))

    let changed = change path before after files
    change signatures (hash files[path]) (hash changed[path]) changed

/// An application module, named by its own header.
let moduleOf (text: string) : SourceFile =
    let name =
        match (Parser.parsePartial text).Tree with
        | Some tree -> tree.Header.Value.Name.Value
        | None -> failwith "the header does not parse"

    { Id = { Package = "app"; Name = name }
      Path = String.Join("/", name) + ".elm"
      Text = text }

/// Checks every library module and these application modules.
let checkAll catalog (application: string list) : Session.Reply =
    Session.check (List.map moduleOf application) catalog

let errors (reply: Session.Reply) = reply.Diagnostics

let errorsIn (name: string) (reply: Session.Reply) =
    reply.Diagnostics
    |> List.filter (fun item -> item.Path = name.Replace('.', '/') + ".elm")

let contract (name: string) (reply: Session.Reply) =
    reply.Interfaces
    |> Map.pick (fun id contract ->
        if String.Join(".", id.Name) = name then
            Some contract
        else
            None)

let published (name: string) (reply: Session.Reply) =
    reply.Interfaces |> Map.exists (fun id _ -> String.Join(".", id.Name) = name)
