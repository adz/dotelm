# Prover implementation

User-facing answers, conditions, limits and release policy are in [checks.md](../docs/checks.md).

## Resident API and cache lifetime

`Checks.Checker(library, contents).Run(coreModules, quick = true)` returns answers and replay/reuse counts.
Keep one checker per resident project, call it serially, and retain immutable core modules. Answers are cached against
reached core modules and project type definitions, including source places. Unknown dependency discovery conservatively
depends on all modules. Unrelated value-module changes do not discard successful answers. No generated objects,
delegates or load contexts are cached. Quick unknowns can be replaced by `Run(coreModules)` without the quick aggregate
budget; schedule that off the feedback path.

A proof is kept beside that, by function (`ChecksKept.fs`). It rests on the rule, the function, everything these reach,
the invariants and types in them, and the ways to make a value of an opaque type. Source places and the numbers of local
names are left out, so a proof survives edits elsewhere in its module, and its answer gets the new place. Proofs by
induction are kept too, and the quick tier may use what the full one proved. Mutation testing starts from the proofs of
the unchanged program, except with an audit, which proves everything itself. Only proofs are kept: a counterexample, an
unknown, and that a condition can be met at all are worked out again.

`TestAdapter.Adapter` does the same for tests: it keeps the checked and lowered modules, so a mutant costs its own
change. A test gets ten times what the slowest one needed on the unchanged code, at least one second and at most the
usual limit, because a mutant may loop for ever.


`Build.PropertySession(catalog, assemblies).Run(snapshot, reply)` retains lowering and answers beside a public `Session`
snapshot/reply pair and returns source errors instead of checking broken modules.
Recreate it on catalog/binding changes.
`Build.properties` is the fresh-source convenience boundary. Cache lifetime is the session/checker, not a disk cache.

The checker emits typed list-of-Int input adapters, binds typed delegates in the compiler, and runs them without
reflective invocation. Images contain only checked dependencies, not unrelated eager/foreign code. If a shared image's
eager value faults, replay isolates each property's dependencies in a fresh image. Artifact generation is deterministic.

Provider status is resolved afresh on every resident request, after rule consistency and bounded coverage are checked;
cached caller results cannot outlive a change in a provider's answer.

## Solvers and work scheduling

The Microsoft.Z3 NuGet package was rejected: it ships Windows/macOS native libraries but not Linux's `libz3`.
Its managed context fails here with `DllNotFoundException`. The z3 program is used instead, pinned to 4.16.0.
The `scripts/restore-z3.sh` script restores the official release with a SHA-256 check. It is MIT-licensed, starts in
about 9 ms, and a killed process really stops. The in-process Boolean-diagram solver answers common laws at sampling
speed as the first tier, letting 1,000 fresh laws fit the 1 s gate. When its diagram budget runs out, the checker
falls back on z3 with 64-bit bit-vectors including overflow. That fallback answers the rules of the `account` fixture. z3 is a
separate process per query with a wall-clock timeout covering input transmission; on expiry the whole process tree is
killed and reaped. SMT terms are shared with `define-fun`, bounded to 1 MiB of term text and 20,000 terms, and z3 has a
256 MiB allocation limit. A query with a product, quotient or remainder of unknown numbers is first asked in linear
arithmetic over whole numbers, with sums that go round at 64 bits, and with any number that keeps the facts in
`ChecksFacts.fs` in place of each such result. No answer there but "unsatisfiable" counts: it means the rule holds for all
those numbers, the right one among them. A test tries every fact on every number of five bits. Function inputs are sampled with typed lambdas; the z3 tier models arbitrary total extensional
results, constrained by type rules. Counterexamples must still replay in compiled code; an abstract-function candidate
alone is not a failure. Reached recursive, indirect or function-valued-data computations run in a killable worker,
including mutually recursive calls. Direct nonrecursive functions passed to higher-order helpers remain supported.
Unknowns after sampling state the number of generated cases.

Each reached definition is compiled once; repeated references cost one compilation node, but retain the whole body's
evaluation cost. Variable-input universal properties also have a 200-expanded-expression evaluation-work bound.
Closed propositions try a bounded diagram before starting a replay worker. Rule-consistency searches need only one safe
compiled witness, not every input, so they use the compilation bound without that evaluation-work screen.
Quick checks order properties by input-word count, then compilation cost. Each gets up to eight samples and a bounded
diagram attempt before another sampler starts: worker startup must not spend the deadline before cheap answers finish.
Closed propositions need compiled replay only for a counterexample or when diagrams are incomplete.
Unsettled diagram queries share the remaining time in z3. These limits prevent expensive work rather than treating
a missed deadline as proof.
Full checks omit the aggregate quick limits. Time spent checking/lowering a fresh project is outside the resident
core-check boundary. User-visible work limits are listed in [checks.md](../docs/checks.md#limits).

A bounded symbolic tree proof is not yet attempted: the shared shape-tag encoding is for compiled generation only;
admitting it as an unbounded symbolic input would be unsound.

### Opening calls

`ChecksOpened.fs` is asked first in a full check, before a case runs. It has its own translation, and shares only the
table of primitives and `ChecksInduction.walks` with the older one.

- Z3 gets the program's types as datatypes, and whole numbers with a limit instead of 64 bits.
- A call of a function that calls itself becomes an uninterpreted function of its arguments. A function given as an
  argument becomes a part of the name, with the values it holds as further arguments. Such a function is opened only when
  it calls itself on a part of one argument (`walks`), because an equation such as `f x = 1 + f x` proves anything. Others
  are written out in place, which gives an answer only when it ends on every path.
- For each such function a second one, `_ends`, says whether the call ends without a fault. Every number that a term can
  have fits an Int, also where working it out is a fault: there it is 0. Two false proofs came from saying that a number
  fits while its sum did not.
- All questions of a round go to Z3 in a few scripts, with a check after each step. Promises come first, in rounds, and
  a promise is used only after an earlier round has proved it. Then come the rules, and by induction those still open.
- It only proves. Cases, the older prover and compiled replay find what is wrong.

`ChecksOpenedTests` holds rules that are false on purpose, and random rules that the compiled program judges as well. Run
that test with other seeds and more rules after a change to the translation.

The method is that of Liquid Haskell (opening where the case is known) and Inox (a check after each step), without what
they need for values that change or functions as unknowns.

On 24 December 2026, a program with 37 rules about lists and 11 promises went from 4 of 50 conditions proved in 12.5 s to
42 in 5.0 s.

## Measurements

On an Intel i5-10310U, 8 logical CPUs, Linux x86_64, .NET 10.0.13, 31-sample medians for 1,000 fresh Int identity laws
beside the standard 100,000-line application were 839.81 ms, and 48.97 ms with cached answers. Compiler/core were warm;
timing includes dependency discovery, adapters, emit/load/JIT, compiled sampling, symbolic checks and complete answers,
not source checking/lowering. The test enforces 1,000 ms for both medians. This is a simple-law throughput gate, not a
claim that 1,000 arbitrarily difficult properties can all be proved in a second. Speed tests run without other test
collections competing.

On the account properties (`tests/DotElm.Tests/fixtures/account`), the full tier settles four true rules
and eleven false rules with compiled counterexamples. A contended quick tier may exhaust its time or work budget and
says so; a full run replaces those unknowns. The two list rules stay bounded rather than proving arbitrary lists.
`Maybe.map` with a known function is answered. The two-unknown multiplication rule is refuted by compiled sampling
before any solver runs. The Boolean-diagram tier is measured in `ChecksSpeedTests`, and 1,000 rules at once
in `tests/DotElm.Speed`.
z3 is measured on the account rules because that is where the diagram tier runs out of work.

### Why there are two solvers

Measured on 23 December 2026, to see whether the diagrams could go. z3 alone passes the 180 prover tests and proves or
refutes nothing wrongly. On projects of up to 24 rules it is as fast. With more rules, `prove --full` takes longer:

| Rules | Both | z3 alone |
| --- | --- | --- |
| 50 | 1.3 s | 1.6 s |
| 200 | 2.0 s | 3.4 s |
| 1,000 | 5.4 s | 12.3 s |

It also leaves one false rule of the `attacks` fixture unproved instead of refuted, because only the diagrams can tell
that a recursion stops for the inputs in question. So the diagrams stay. The full tier asks its questions one at a time;
asking them side by side would be the way to try this again.
