/// A finished program writes into values that nobody else has. It must give what one that always copies gives.
module DotElm.Tests.MarksTests

open System.IO
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries
open Xunit

let private text = File.ReadAllText(Path.Combine(root, "tests/elm/marks/Holders.elm"))
let private seeds = [ 1..150 ]
let private names = "special" :: [ for seed in seeds -> $"work{seed}" ]

let private answers emit =
    let started = seeds |> List.map (fun seed -> $"\n\n\nwork{seed} : String\nwork{seed} =\n    work {seed * 7919}\n")
    let modules = GenerateTests.lower [ GenerateTests.source "Holders" (text + System.String.Concat started) ]
    let roots: GlobalName list = [ for name in names -> { Module = GenerateTests.appModule "Holders"; Name = name } ]
    match emit "Program" Generated.library (Bootstrap.contents GenerateTests.catalog.Value) modules roots None with
    | Error(problems: string list) -> failwith (String.concat "\n" problems)
    | Ok image ->
        let running = Generated.Running(GenerateTests.verified image)
        running.Start()
        names |> List.map (fun name -> running.Show("Holders", name))

[<Fact>]
let ``a program that changes values in place gives what one that copies gives`` () =
    let copied, changed = answers Emit.run, answers Emit.finished
    for name, copied, changed in List.zip3 names copied changed do
        if copied <> changed then
            let lines (text: string) = text.Split "\\n"
            let version = Array.zip (lines copied) (lines changed) |> Array.findIndex (fun (one, other) -> one <> other)
            failwith $"Seed or program {name}, line {version}:\n{(lines copied)[version]}\n{(lines changed)[version]}"
