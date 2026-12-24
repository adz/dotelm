# Mutation testing: how strong are your conditions?

`dotelm mutate --project DIR` makes small changes to your code and to its `requires`, `ensures`, `invariant` and
`checks/` properties, one at a time: a `<` becomes `<=`, a number moves by one, a condition loses one side of an `&&`,
a branch or case result is swapped. Each changed version is proved like your own code, and every answer is run in
compiled code to confirm it.

```text
src/Ticket.elm:48:55: arithmetic-bound: `((t).reopened + 1)` -> `(((t).reopened + 1) + -1)`: conditions too weak: changed behavior passed every checked condition and test
src/Ticket.elm:48:55: arithmetic-swap: `((t).reopened + 1)` -> `((t).reopened - 1)`: caught: a condition fails and its counterexample reproduces
```

| Answer | Meaning | What to do |
| --- | --- | --- |
| caught | a condition fails and the counterexample reproduces, or a test fails | nothing |
| conditions too weak | the change behaves differently, and still passes every condition and test | add or tighten a condition or test here |
| may be equivalent | no input tried told it apart from your code | often harmless; read it |
| unknown | the change leaves a condition undecided that was proved for your code | not evidence either way |
| invalid | the change does not compile | nothing; not counted |
| already fails | your code already fails these conditions | fix that first |
| PROVER BUG | answered proved but fails when run, or a counterexample does not reproduce | report it |

Above, a reopen that no longer counts passes: the invariant only bounds `reopened`, it does not say a reopen counts.

[Elm tests](test.md) in `tests/` run on every change that the conditions do not catch. A test that already fails on your own
code catches nothing and is listed as failing. Files of tests are not changed. A project with tests and no conditions
works too.

Options: `--count N` (1 to 2000, default 50) changes, `--seed N` picks which, `--full` uses the thorough prover,
`--format json` for tools. The same runs with the same seed give the same changes. The command exits 1 only on a prover
bug. The MCP server offers it as the `mutate` tool, with `count`, `seed` and `full`.

`dotelm check` makes the same kind of changes, 20 of them, where the code is new since the last check or where something
was missing then; `--all` spreads them over the whole program. It trusts the prover, where `mutate` also runs each of its answers
to look for prover bugs, so `check` is several times faster and never reports one.
