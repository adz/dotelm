/// Questions about the functions of a program, answered by the compiler written in Elm.
module DotElm.Cli.Uses

open Axial
open DotElm.Cli.Sources
open DotElm.Programs

/// Asks the compiler about who uses what, with the function names after the wish as `wanted` has them.
let ask (project: string) (library: Native.Own) (sources: SourceFile list) (names: string list) =
    let texts = sources |> List.map (fun source -> source.Path, source.Text)
    let wish = "uses" + (if names.IsEmpty then "" else " " + System.String.Join(" ", names))
    // What a function can do outside the program is known from the .NET code of the libraries.
    Native.assembly project library Project.Part.Everything texts wish
    |> Flow.map (function
        | Ok(answer, _) -> Ok answer
        | Error(Native.Errors errors) -> Ok(Told.text errors)
        | Error(Native.Mistake reason) -> Error reason
        | Error Native.HasRules -> Error "The project has rules.")
    |> Flow.bind Flow.fromResult
