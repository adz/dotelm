/// The parts of the compiler that are written in Elm, compiled by the compiler as it is now.
module DotElm.Tests.InElm

open System.IO
open System.Reflection
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries

let private program =
    lazy
        (let folder = Path.Combine(root, "src/DotElm.InElm/src")
         let entry home name = { Module = { Package = "app"; Name = [ home ] }; Name = name }
         let modules, _ =
             coreOf [
                 for path in Directory.GetFiles(folder, "*.elm") |> Array.sort -> moduleOf (File.ReadAllText path)
             ]
         let program =
             [ entry "Parsing" "parse"; entry "Graph" "components"; entry "Graph" "shortestCycle" ]
             |> Generated.image (Bootstrap.contents catalog.Value) modules
             |> Generated.Running
         program.Start()
         program)

let call home name (arguments: obj list) =
    let method = program.Value.Assembly.GetType(home: string).GetMethod(name: string)
    method.Invoke(null, BindingFlags.DoNotWrapExceptions, null, List.toArray arguments, null)
