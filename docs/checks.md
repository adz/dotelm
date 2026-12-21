# Checks on functions

A property is an exposed definition whose result is `Bool`, in a module with a `checks` or `tests` component in its source
path. Its arguments are universally quantified. Use concrete annotations; a polymorphic property is unknown, not silently
specialised. Expose only the laws, not Bool-returning helpers.

```elm
module Arithmetic exposing (increment)

increment : Int -> Bool
increment n =
    if n < 9223372036854775807 then
        n + 1 > n
    else
        True
```

## Answers and their basis

- **Proved (Q001):** the model has no input returning False or faulting. This rests on the checked core's meaning, the compiler
  and runtime implementing it, the reviewed primitive implementations in `DotElm.Core`, and the reduced ordered Boolean
  diagram implementation. It is not an independently certified proof. There is no assumption that Int arithmetic is unbounded:
  every Int is 64 bits; add/subtract/negate retain overflow conditions and multiplication uses a signed 128-bit intermediate.
- **Fails (Q002):** concrete arguments returned False or raised `ElmFault` in compiled code, including eager dependencies.
  Deterministic boundary/random sampling precedes symbolic solving. Shrinks are accepted only when they still fail; the final
  arguments are replayed. A symbolic counterexample that does not reproduce is **unknown**, explicitly marked as a prover bug.
- **Tested, not proved (Q004):** compiled sampling ran and found no failure, but no proof was established. The bounded-list form
  says so explicitly ("proved up to 3 list elements"). Passing samples alone is never a proof.
- **Still checking (Q005):** the quick tier ran out of time or work before an answer. The resident service and the MCP server run
  a full check by themselves and replace this with Q001, Q002 or Q004 without delaying the next edit.
- **Not checked (Q006):** nothing ran, and the diagnostic says why and what to change.
- **Unknown (Q003):** the prover found an internal inconsistency, such as a symbolic counterexample that did not reproduce.
  It is a prover bug to report, not a result to act on.

Inputs include Int, Bool, String, unit, tuples, closed records, nonrecursive custom types, Maybe and Result.
String inputs have a small compiled vocabulary and an unrestricted opaque symbolic value: a rule may ignore or forward text,
but sampling a few strings cannot prove an arbitrary text comparison. The model handles constants,
functions with direct calls, strict applications, lets, records, constructors, pattern decisions, conditionals, comparisons,
structural equality and checked add/subtract/multiply/negate. Division, remainder, modulus and power can be refuted by compiled
sampling but do not yet have symbolic models. String, Char and Float literals are modelled as values a rule does not look at:
equal literals are equal, different String or Char literals are different, and anything else about Float stays unknown. Float,
text operations/Char, custom equality projections, and recursion can be unknown as
inputs or operations. Recursive data is also sampled in compiled code, in a killable worker. Shapes are ordered by total
non-nullary constructors and list cells, up to size 3 in full checks and size 1 in quick checks. The shared bound covers the
whole argument tuple, including mutually recursive/parameterised types and recursion through lists, Maybe, records and tuples.
Scalar assignments include equal and neighbouring integers. Alongside raw shapes, recursive inputs use exposed concrete
factories from the defining module: seed values (also in quick mode), then full-mode chains of functions with at most one same-type argument and generated
data arguments. Their size counts public construction steps; they run under the same killable replay limits. Counterexamples
print these calls as qualified Elm expressions. Function-valued inputs use small compiled Elm lambdas (one key tuple and two results). Every generated output must satisfy its
type's rules; invalid or faulting guards discard the function, including during shrinking. A fault is not a witness that a
ruled type is inhabited. Symbolically a supplied function can return any type/rule-valid value, with congruence for equal
inputs. Proofs explicitly assume passed functions are total (terminate and do not fault), as well as pure and extensional;
this is a basis of the caller proof, not a termination proof of arbitrary supplied code. A sampled lambda never limits a
symbolic proof to that finite family. Unsupported function domains/recursive results remain unknown, as do symbolic function
models not reproduced by the sampled concrete functions.
No finite value, no value within the bound, and enumeration work
limits are separate unknowns. Recursive sampling is never an induction proof; an unknown names cases run and size reached.
Enumeration is limited to 512 shapes and 20,000 parts. Recursive inputs rejected before sampling still report zero cases
and size zero. Full sampling tries at most 4,096 cases and has a 2,000 ms
per-property aggregate deadline, in addition to the worker's per-evaluation timeout. Quick sampling keeps its shared deadline.
Shrinking retries every smaller generated shape after payload changes, to a fixed point or 1,024 compiled shrink attempts;
every accepted shrink and the final example must still fail in compiled code. A bounded symbolic tree proof is not yet attempted: the shared shape-tag
encoding is for compiled generation only, and admitting it as an unbounded symbolic input would be unsound. Replacing a reviewed primitive binding disables its model. A full check is still deliberately incomplete.

## Function contracts

Put `requires CONDITION` and `ensures CONDITION` before a top-level definition's body. Conditions are `Bool` expressions
seeing the arguments and module names; `ensures` also sees `result`. The checker proves each postcondition without faulting,
assuming all preconditions and argument invariants. It also checks precondition safety and joint satisfiability; contradictory
or unsupported premises cannot produce vacuous proofs. See [language.md](language.md) for layout and scope.

Every syntactic use in project definitions, including private definitions and contract predicates, has a precondition
obligation. Branches, matches and lets retain their context. A function used as a value or partially applied is checked for
all remaining arguments; an unproved obligation is never silently dropped. A failing condition is replayed in compiled code,
with arguments and the call's source range. Preconditions also guard result-rule obligations, after the arguments' type rules.
Answers name `Module.function/ensures1` or `Module.caller/requires1 of Module.function`, in source order, and quote the condition at its source line.
Values may have ensures; requires-only functions emit caller obligations, not synthetic postcondition answers. Review and lock
entries retain every condition, including preconditions with no callers; function hover includes their source text.

Full checks can abstract a currently proved provider into arbitrary results satisfying its promises, without expanding its
body. This additional basis uses z3 and supports scalar and nonrecursive data results. Repeated calls obey congruence.
Abstract counterexamples are not program failures: only real compiled replay can report those. A provider's contracts,
result rules and reached precondition obligations must be proved first, transitively; changes invalidate conditional answers.
Recursive/list-valued summaries are not established by this abstraction and remain explicitly unknown.

## Primitives

Proofs know the meaning of these elm/core kernel functions and nothing else implemented in .NET. Every exact one is
compared with the compiled runtime on both Int extremes, the values around them and 256 random values, by a test that
fails if a primitive is added here without being compared.

| Kernel function | In proofs |
| --- | --- |
| `Elm.Kernel.Basics.add` | exact on 64-bit Int; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.sub` | exact on 64-bit Int; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.mul` | exact on 64-bit Int, through a 128-bit product; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.idiv` | exact: by 0 gives 0, by -1 negates (a fault on the smallest Int), otherwise truncates toward 0 |
| `Elm.Kernel.Basics.modBy` | not modelled: a property that uses it is tested by running it, never proved |
| `Elm.Kernel.Basics.remainderBy` | not modelled: a property that uses it is tested by running it, never proved |
| `Elm.Kernel.Basics.pow` | not modelled: a property that uses it is tested by running it, never proved |
| `Elm.Kernel.Basics.not` | exact |
| `Elm.Kernel.Basics.and` | exact |
| `Elm.Kernel.Basics.or` | exact |
| `Elm.Kernel.Basics.xor` | exact |
| `Elm.Kernel.Utils.equal` | exact on the values a proof models |
| `Elm.Kernel.Utils.notEqual` | exact on the values a proof models |
| `Elm.Kernel.Utils.lt` | exact on Int, signed |
| `Elm.Kernel.Utils.gt` | exact on Int, signed |
| `Elm.Kernel.Utils.le` | exact on Int, signed |
| `Elm.Kernel.Utils.ge` | exact on Int, signed |
| `Elm.Kernel.List.cons` | exact |

## Opaque values

Hidden-constructor and foreign types are opaque values in a proof. A value of such a type is produced by a reviewed core
function. The model gives each evaluation a fresh opaque token. A token equals itself; equality between different tokens
is unknown, because two evaluations may return equal values. Disequality is never inferred from different tokens. Repeated references to one top-level value, such as `Cmd.none`, share the token. The compiler
contains no effect or program names; opacity is decided by whether the type's constructors are exported, and only reviewed
core functions may produce opaque values. A property in `checks/` over an `update : Msg -> Model -> ( Model, Cmd Msg )` in
`src/` can therefore prove laws about the model while the command is only ever compared to itself. Unsupported foreign
functions that would return opaque values are still unknown. Foreign opaque values with no Elm constructors cannot be
generated as inputs; hidden-constructor Elm data can be generated and checked against its rules.

Lists are generated to length 3. Even a successful symbolic check of every encoded list is **unknown: bounded**, not proved
for arbitrary lists. Pattern-based laws and bounded recursive library traversals can be checked this way; evaluation and
Boolean-diagram work limits may still leave a traversal unknown.
Full checks additionally prove directly self-recursive Bool laws by structural induction on one list/custom-type argument,
or by a nonnegative strictly decreasing Int argument. Every recursive call must qualify; arguments are still evaluated,
with overflow checked, and must meet the same entry assumptions. Constructor cases use arbitrary opaque subterms, not a
bounded list masquerading as an unbounded input. Only valid base/step obligations add a proof; step models never become
program counterexamples. Induction tries at most eight arguments and sixteen constructor cases, with the existing expression
and solver limits and a two-second step-query budget. It does not yet infer contracts for recursive data-producing functions,
mutual recursion, increasing counters, or the library traversal lemmas needed for general map/filter/fold laws. These stay
unknown. No unbounded-memory or unbounded-Int assumption is added.

A state-machine induction is written as two ordinary laws: the initial state satisfies the invariant, and every input/state
pair satisfying it preserves it for one step. Proving these establishes finite-step preservation; it does not establish
termination, liveness, environmental assumptions, or that the invariant describes all reachable states.

## Rules on types

Put `invariant PATTERN -> CONDITION` immediately after an opaque custom type, at column one. Several invariants may guard
a type. They are named `Type.invariant1`, in source order; result obligations are `Module.function/Type.invariant1`.
Ordinary Bool helpers and application types named `Rule` or `Contract` have no special meaning.

All rules of a type are assumed together of every argument of that type, and each is proved separately of results. A rule
must guard an opaque type declared in its own module; a transparent or foreign-declared type is an error, never silently
ignored. If the rules of a type contradict one another, nothing may be proved for it, because no value satisfies them all.
Compiled input guards count admissible cases separately from generated attempts, including in the isolated worker and shrinking.
Answers report how many met the assumptions; zero is stated as “none met the assumptions”, never described as passing cases.

Every exposed function that can produce the guarded type — directly, or inside Maybe, Result, tuples, records and lists —
must keep the rule, assuming it of every such argument; lists are checked up to a bound and reported as proved up to 3. A
value has to keep it too. Cross-module callers are checked against their real implementations, including compiled replay.
Pure forwarding expressions may compose currently proved contracts without expanding provider implementations; arguments must
be assumed-valid parameters, constants, safe data wrappers or other proved forwarding calls, not arbitrary scalar computations
or freshly constructed guarded values. All rule consistency and coverage checks still apply.
A caller cannot be proved while any provider contract it relies on is refuted or unknown, transitively. A failing caller gets
its own compiled counterexample when possible; otherwise the diagnostic leads with the failing provider and rule, or names
the unknown prerequisite. Provider status is resolved afresh on every resident request, after rule consistency and bounded
coverage are checked; cached caller results cannot outlive a change in a provider's answer.

Step rules may take the message and the before-model and compare the after-model, as ordinary multi-argument Bool laws.
The review lists each type's rules and each step's touched model fields and effect producers; a weak-rule audit in the
background flags rules that accept anything and code changes no rule notices. `dotelm prove --review FILE --since REF`
writes it compared with the project at the git commit REF: rules and conditions removed or changed (each with its text
before and after), conditions no longer proved, new unknowns, and what steps may now touch. Without `--since` every rule is listed
as new. The review informs and never blocks a build.

## Resident API and limits

`Checks.Checker(library, contents).Run(coreModules, quick = true)` returns answers and replay/reuse counts. Keep one checker per
resident project, call it serially, and retain immutable core modules. Answers are cached against the reached core modules and
the project type definitions, including source places. Unknown dependency discovery conservatively depends on all modules.
Unrelated value-module changes do not discard successful answers. No generated objects, delegates or load contexts are cached.
Quick unknowns can be replaced by `Run(coreModules)` without the quick aggregate budget; schedule that off the feedback path.
`Build.PropertySession(catalog, assemblies).Run(snapshot, reply)` retains lowering and answers beside a public `Session`
snapshot/reply pair and returns source errors instead of checking broken modules. Recreate it on catalog/binding changes.
`Build.properties` is the fresh-source convenience boundary. Cache lifetime is the session/checker instance, not a disk cache.

The checker emits typed list-of-Int input adapters, binds typed delegates in the compiler, and executes them without reflective
invocation. Images contain only the checked dependency definitions, not unrelated eager/foreign code. If a shared image's eager
value faults, replay isolates each property's dependencies in a fresh image. Artifact generation remains deterministic.

Work bounds are explicit: 128 core nesting and symbolic evaluation levels, 20,000 expanded expressions before compiled sampling and during symbolic execution, 256 input-type expansions (instantiated types, not just type names),
512 symbolic input bits, 30,000 Boolean nodes and 120,000 memoised decisions per property. Quick requests also have an 850 ms
aggregate soft deadline and a 15,000-unit compilation-work bound (at most 200 reached expressions and eight input words per property, plus input
adapter cost). Each reached definition is compiled once; repeated references cost one compilation node, but retain the whole
body's evaluation cost. Variable-input universal properties also have a 200-expanded-expression evaluation-work bound.
Closed propositions instead try a bounded diagram before starting a replay worker. Rule-consistency searches need only one
safe compiled witness, not every input, so they use the compilation bound without that evaluation-work screen.
Quick checks order properties by input-word count, then compilation cost. Each gets up to eight samples and a bounded diagram
attempt before another sampler starts: worker startup must not spend the deadline before cheap answers finish. Closed
propositions need compiled replay only for a counterexample or when diagrams are incomplete. Unsettled diagram queries
share the remaining time in z3. These limits prevent obviously expensive work rather than pretending a missed deadline proves
anything. Full checks omit the aggregate quick limits. Time spent checking/lowering a fresh project is outside the resident core-check boundary.

The Microsoft.Z3 NuGet package was rejected: it ships Windows/macOS native libraries but not Linux's `libz3`, and its managed
context fails here with `DllNotFoundException`. The z3 program is used instead, pinned to 4.16.0 and restored by
`scripts/restore-z3.sh` from the official release with a SHA-256 check; it is MIT-licensed, starts in about 9 ms, and a killed
process really stops. The in-process Boolean-diagram solver is kept as the first tier: it answers the common laws at sampling
speed, which is what lets 1,000 fresh laws still fit the 1 s gate. When it exhausts its diagram budget, the checker falls back
to z3 with 64-bit bit-vectors that include overflow; that fallback is what answers the account rules in milestone 9b. z3 is a
separate process per query with a wall-clock timeout covering input transmission; on expiry the whole process tree is killed and reaped.
SMT terms are shared with `define-fun`, bounded to 1 MiB of term text and 20,000 terms, and z3 has a 256 MiB allocation limit.
Function inputs are sampled with typed lambdas; the z3 tier models arbitrary total extensional results, constrained by the
type rules. Counterexamples must still replay in compiled code; an abstract-function candidate alone is not a failure.
Reached recursive, indirect or function-valued-data computations run in a killable worker, including mutually recursive calls.
Direct nonrecursive functions passed to higher-order helpers remain supported. Unknowns after sampling state the number of generated cases.

On an Intel i5-10310U, 8 logical CPUs, Linux x86_64, .NET 10.0.13: 31-sample medians for 1,000 fresh Int identity laws beside the
standard 100,000-line application were 839.81 ms, and 48.97 ms with cached answers. The resident compiler/core were warm; timing
includes dependency discovery, adapters, emit/load/JIT, compiled sampling, symbolic checks and complete answers, not source
checking/lowering. The test enforces 1,000 ms for both medians. This is a simple-law throughput gate, not a claim that 1,000
arbitrarily difficult properties can all be proved in a second. Speed tests run without other test collections competing.

On the milestone 9b account properties (`tests/DotElm.Tests/fixtures/account`), the full tier settles four true rules
and eleven false rules with compiled counterexamples. A contended quick tier may exhaust its time or work budget and says so;
a full run replaces those unknowns. The two list rules stay explicitly bounded rather than proving arbitrary lists. `Maybe.map` with a known function is answered. The two-unknown
multiplication rule is refuted by compiled sampling before any solver runs. The Boolean-diagram tier is measured in
`ChecksSpeedTests`; z3 is measured on the account rules because that is where the diagram tier runs out of work.

## Release builds

`dotelm build --project DIR --out FILE --release` runs the full check first and builds only when every condition,
type rule and check is proved:

- A property that fails blocks the build, with the input that breaks it.
- A property that is not proved (tested, still checking, not checked) blocks the build unless
  `release-exceptions.json`, beside `elm.json`, lists it with a reason:

  ```json
  [{ "property": "Bst.insert/Tree.invariant1", "reason": "search order proved by hand in review 12" }]
  ```

  The build output names every property released this way. A person reviews this file; tools never add to it.
- An entry for a property that is now proved, or no longer exists, blocks the build until it is removed, so the
  list only keeps what is still needed.

Builds without `--release` are not gated: during development an unproved property is a warning.

## Command

`dotelm prove --project DIR [--full] [--format text|json] [--library DIR]... [--libraries DIR]` checks `src/`, `checks/` and
`tests/` as separate source roots. Module names must be unique across them. The default uses the quick budget; `--full` removes
the aggregate quick limits. Unlike the resident API, each CLI invocation starts fresh. Hosts can schedule full requests in the
background; this command does not start a resident proof worker.

Exit 0 means every discovered property was proved; 1 means a refutation, unknown, or Elm source error; 2 means an invalid request
(including no properties). Text and version-1 JSON use the compiler diagnostic fields: path, range, expected, found and hint.
Q001 (proved), Q002 (fails), Q004 (tested, not proved), Q005 (still checking) and Q006 (not checked) are the structured
status codes; Q002 includes the Elm counterexample arguments and compiled failure in `found`. Q003 remains only for prover bugs.
