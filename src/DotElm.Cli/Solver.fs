/// Finds z3, the program that settles the questions of the prover.
module DotElm.Cli.Solver

open System
open DotElm.Programs

let private program = if OperatingSystem.IsWindows() then "z3.exe" else "z3"

/// Finds the z3 program like every bundled program: the override, then the repository
/// copy, then the copy a publish places beside the tool, then PATH.
let findZ3 (overridePath: string option) = Bundled.find overridePath "z3" program

/// The one notice a prove run shows when z3 was not found beside the tool.
let missingNotice (path: string) =
    if path = program then
        Some
            "z3 was not found beside the tool; run scripts/restore-z3.sh or set DOTELM_Z3 to its path before a full check."
    else
        None
