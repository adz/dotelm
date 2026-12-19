# 06b. Tasks, programs and managers

**Done.** `Termacy.Elm.Core` has the scheduler, `Task`, `Program`, `Cmd`, `Sub`, and what elm/time leaves to the outside. Managers are described in
`library-signatures/profile.txt`, and elm/core's, elm/time's and elm/random's run unchanged. `BoundaryTests.fs` runs a task, a program
with commands and subscriptions, and a fixed cycle with no messages through one host, twice with equal results.
