module DotElm.Tests.TestSurroundings

open System
open System.Collections
open DotElm.Compiler
open DotElm.Programs

/// Makes the surroundings record from this test process's real environment variables.
let current () : Surroundings =
    let pairs = [
        for item in Environment.GetEnvironmentVariables() |> Seq.cast<DictionaryEntry> ->
            string item.Key, string item.Value
    ]
    Surroundings.ofPairs pairs

/// A clock on which no time passes, so that a quick answer depends on the work alone, however busy the computer is.
let calm: Elapsed.Elapsed = fun () -> 0L

/// How long a test waits for z3, as many times its budget. Among many tests, only starting it can take a second.
let patience = 30.

/// The solver for a question that must be settled.
let internal z3 () : ChecksZ3.Z3 = { Path = ChecksZ3.findZ3 (current ()).Z3; Timeout = 2000; Patience = patience }
