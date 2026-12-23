module DotElm.Tests.TestSurroundings

open System
open System.Collections
open DotElm.Programs

/// Makes the surroundings record from this test process's real environment variables.
let current () : Surroundings =
    let pairs = [
        for item in Environment.GetEnvironmentVariables() |> Seq.cast<DictionaryEntry> ->
            string item.Key, string item.Value
    ]
    Surroundings.ofPairs pairs
