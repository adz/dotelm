module Front

open System
open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))
let catalog () =
    let files =
        DotElm.Cli.Catalogs.read root [ "library-signatures" ]
        |> DotElm.Cli.Host.run
        |> Result.defaultWith (string >> failwith)
    match Bootstrap.create files with
    | Ok c -> c
    | Error p -> failwith (Diagnostics.text p)
let modules catalog (files: string list) =
    let sources = [
        for f in files ->
            {
                Id = { Package = "app"; Name = [ Path.GetFileNameWithoutExtension f ] }
                Path = f
                Text = File.ReadAllText f
            }
            : SourceFile
    ]
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    if not reply.Diagnostics.IsEmpty then failwith (Diagnostics.text reply.Diagnostics)
    Session.modules snapshot |> Map.map (fun _ item -> Lower.run (Bootstrap.meanings catalog) reply.Interfaces item)
let internal program files roots =
    let catalog = catalog ()
    let library = Library.load [ typeof<DotElm.Core.Order>.Assembly ]
    let modules = Shortcuts.run library (modules catalog files)
    let arity view = library.Functions[view].Filled
    Flat.build modules Map.empty arity [
        for (m: string, n) in roots -> { Module = { Package = "app"; Name = [ m ] }; Name = n }
    ]
