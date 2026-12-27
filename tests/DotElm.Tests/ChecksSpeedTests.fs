namespace DotElm.Tests

open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

// Other tests generate and JIT large images; their contention is not the resident feedback boundary.
[<CollectionDefinition("ChecksSpeed", DisableParallelization = true)>]
type ChecksSpeedCollection() = class end

[<Collection("ChecksSpeed")>]
type ChecksSpeedTests() =
    /// How long that takes is measured by tests/DotElm.Speed, in a process that has done nothing else.
    [<Fact>]
    member _.``one thousand rules beside a hundred thousand lines are proved, and kept when nothing changed``() =
        let application = DotElm.Speed.Workload.application |> List.map (fun (name, text) -> source name text)
        // Each is a question of its own for the solver: `n == n` would be settled without one, and so not remembered.
        let laws =
            [ for index in 0..999 -> $"p{index} : Int -> Bool\np{index} n = n < {index} || n >= {index}" ]
            |> String.concat "\n"
        let property = rules "Properties" ("module Properties exposing (..)\n" + laws)
        let known = Proving.Known []
        let first = Proofs.runWith known false own (property :: application)
        let second = Proofs.runWith known false own (property :: application)
        Assert.Equal(1000, first.Answers.Length)
        Assert.Equal(0, first.Reused)
        Assert.Equal(1000, second.Answers.Length)
        Assert.Equal(1000, second.Reused)
        Assert.All(
            second.Answers,
            fun answer -> Assert.True(answer.Verdict = Checks.Verdict.Proved, answer.Diagnostic.Found)
        )
