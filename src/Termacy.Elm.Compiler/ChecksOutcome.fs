/// Both proof backends answer the same checked-core question.
module internal Termacy.Elm.Compiler.ChecksOutcome

open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

type Outcome =
    | Valid
    | Counterexample of int64 array
    | Incomplete of GlobalName * Site * string
