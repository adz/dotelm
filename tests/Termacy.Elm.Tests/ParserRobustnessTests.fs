module Termacy.Elm.Tests.ParserRobustnessTests

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks
open Xunit
open Termacy.Elm.Compiler

[<Fact(Timeout = 120000)>]
let ``seeded vendor truncations deletions and swaps always return within the time limit`` () =
    task {
        let worker =
            Task.Run(fun () ->
                let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../vendor"))

                let files =
                    Directory.GetFiles(root, "*.elm", SearchOption.AllDirectories) |> Array.sort

                Assert.Equal(49, files.Length)
                let random = Random(0x5EED19)
                let mutable visits = 0

                let visit path label source =
                    let timer = Stopwatch.StartNew()

                    try
                        match Parser.parseModule source with
                        | Ok _ -> ()
                        | Error diagnostics -> Assert.NotEmpty diagnostics
                    with error ->
                        failwith $"{path}, {label}: parser threw {error}"

                    Assert.True(
                        timer.Elapsed < TimeSpan.FromSeconds 2.,
                        $"{path}, {label}: parse took {timer.Elapsed}"
                    )

                    visits <- visits + 1

                for path in files do
                    let source = File.ReadAllText path

                    for cut in 0..96 do
                        let position = source.Length * cut / 96
                        visit path $"prefix {position}" (source.Substring(0, position))

                    for mutation in 1..48 do
                        let position = random.Next source.Length
                        visit path $"delete {position} (sample {mutation})" (source.Remove(position, 1))
                        let other = random.Next source.Length
                        let characters = source.ToCharArray()
                        characters[position] <- source[other]
                        characters[other] <- source[position]
                        visit path $"swap {position}/{other} (sample {mutation})" (String characters)
                    // Deleting either half of a real vendored astral character exercises
                    // malformed UTF-16 inside strings, character literals and comments.
                    for position in 0 .. source.Length - 1 do
                        if Char.IsSurrogate source[position] then
                            visit path $"delete surrogate {position}" (source.Remove(position, 1))

                Assert.True(visits >= 49 * 193))

        do! worker.WaitAsync(TimeSpan.FromSeconds 90.)
    }
