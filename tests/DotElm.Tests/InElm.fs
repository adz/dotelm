/// The parts of the compiler that are written in Elm, compiled by the compiler as it is now.
module DotElm.Tests.InElm

open System.IO
open System.Reflection
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries

let private program =
    lazy
        (let files folder = Directory.GetFiles(Path.Combine(root, folder), "*.elm") |> Array.sort
         let files = Array.append (files "src/DotElm.InElm/src") (files "tests/DotElm.Tests/fixtures/in-elm/src")
         let entry home name = { Module = { Package = "app"; Name = [ home ] }; Name = name }
         let modules, _ = coreOf [ for path in files -> moduleOf (File.ReadAllText path) ]
         let program =
             [
                 entry "Parsing" "parse"
                 entry "Graph" "components"
                 entry "Resolve" "resolve"
                 entry "Checking" "check"
                 entry "Interfaces" "canonical"
                 entry "Lowered" "lowered"
                 entry "Lowered" "damaged"
                 entry "Joining" "join"
                 entry "Shortcuts" "shorten"
                 entry "Inlining" "inline"
                 entry "Flattening" "flatten"
                 entry "Needed" "only"
                 entry "Specialised" "run"
                 entry "Unwrapped" "run"
                 entry "Marks" "run"
                 entry "Finishing" "finish"
                 entry "Classes" "write"
                 entry "Provided" "read"
                 entry "Compiler" "compiled"
                 entry "Sampled" "said"
                 entry "Catalog" "read"
                 entry "Project" "check"
                 entry "Graph" "shortestCycle"
                 entry "ShownTypes" "declared"
                 entry "ShownTypes" "hint"
             ]
             // Finished, as its users have it, and because the tests wait for it.
             |> fun roots ->
                 Emit.finished "Program" Generated.library (Bootstrap.contents catalog.Value) modules roots None
         let program =
             match program with
             | Ok image -> Generated.Running image
             | Error problems -> failwith (String.concat "\n" problems)
         program.Start()
         program)

let call home name (arguments: obj list) =
    let method = program.Value.Assembly.GetType(home: string).GetMethod(name: string)
    method.Invoke(null, BindingFlags.DoNotWrapExceptions, null, List.toArray arguments, null)

/// The types of what a function takes, and of what it gives.
let typesOf home name =
    let method = program.Value.Assembly.GetType(home: string).GetMethod(name: string)
    [ for item in method.GetParameters() -> item.ParameterType ], method.ReturnType
