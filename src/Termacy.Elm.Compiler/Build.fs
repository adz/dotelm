/// From checked modules to a .NET assembly.
module Termacy.Elm.Compiler.Build

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.Generate

/// An assembly with what the roots reach. All modules must be free of errors. Otherwise, what the libraries do not provide.
let run (library: Library.Library) catalog (snapshot: Session.Snapshot) (interfaces: Map<ModuleId, Interface>) (roots: GlobalName list) : Result<byte array, string list> =
    let modules = Session.modules snapshot |> Map.map (fun _ item -> Lower.run (Bootstrap.operators catalog) interfaces item)
    Emit.run library (Bootstrap.contents catalog) modules roots
