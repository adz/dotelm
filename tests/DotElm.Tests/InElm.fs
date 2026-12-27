/// The compiler in Elm as .NET code, with its tests in Elm beside it.
module DotElm.Tests.InElm

open System.IO
open System.Reflection
open DotElm.Cli
open DotElm.Tests.Libraries

let private elmIn folder =
    let folder = Path.Combine(root, folder)
    Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
    |> Array.sort
    |> Array.map (fun path ->
        let name = Path.GetRelativePath(folder, path).Replace('\\', '/').Replace(".elm", "").Replace('/', '.')
        source name (File.ReadAllText path))
    |> List.ofArray

let private program =
    lazy
        (let compiler, tests = elmIn "src/DotElm.InElm/src", elmIn "tests/DotElm.Tests/fixtures/in-elm/src"
         quickCompiler.Force() |> ignore
         let project = Path.Combine(root, "src/DotElm.InElm")
         let image =
             Assembled.withTexts "Program" project own (compiler @ tests) (textsOf tests)
             |> Result.defaultWith (Diagnostics.text >> failwith)
         let program = Generated.Running image
         program.Start()
         program)

let call home name (arguments: obj list) =
    let method = program.Value.Assembly.GetType(home: string).GetMethod(name: string)
    method.Invoke(null, BindingFlags.DoNotWrapExceptions, null, List.toArray arguments, null)
