# 05c. elm/core primitives and its unmodified tests

**Done.** elm/core's unmodified suite passes as generated code. Checked against unchecked arithmetic was not measured by
itself; [running speed](../../docs/running-speed.md) compares it with C#'s checked instructions.

**Needs:** 05b. **Read:** `AGENTS.md`, `docs/core.md`, `docs/language.md`, `docs/kernel-types.md`, `docs/plan.md`; vendored
core Elm/kernel sources and all core tests. **Own:** pure C# kernel library, reviewed implementation/projection bindings,
local Elm test support and execution/benchmark tests. Start with failing tests; `mise run check` must pass before commit.

Implement each pure core external view with its fixed scheme: numeric/text/character/bitwise/list/immutable-array/debug
operations. Supply generic semantic projection hooks, not compiler branches for collection names. Mutable builders never
escape as immutable arrays. Implement equality, comparison and display without runtime reflection. Effectful
core views remain explicit unresolved boundary requirements until 06b, not no-op implementations.

Write only the small `Test`, `Expect`, `Fuzz` API actually used by vendored tests, in ordinary local Elm. Supply the unused
`Test.Runner.Node` imports and imported JSON type interfaces without executing JSON kernels or Node. Run `Main.tests`, not
an invented host-only substitute. Enumerate all discovered tests; fuzz each property with 100 reproducible generated cases
plus range endpoints. Reports include seed/input; deliberately failing local fixtures prove the runner fails the command.

**Tests first / done**

- Entire unmodified elm/core suite, including collection equality independent of insertion/construction history, Unicode
  String traversal and large arrays. No omitted test modules. Vendor checksums remain identical.
- Extra Int overflow cases for **every** operation and conversion; non-overflow boundaries, `modBy` with a negative/MinValue
  divisor, 32-bit logical shifts returning positive values above Int32.MaxValue. Float NaN/signed-zero comparisons, negative
  half rounding and exact number formatting thresholds get handwritten expected results.
- Deep equality/display, differing closures versus identical references, nested function-equality faults, culturally hostile
  locales, surrogate-splitting slices, supplementary Chars and expanding String casing. Snapshot full fault text/data and
  bounded display markers. Array update must not mutate an aliased original.
- Remove/swap an implementation binding or semantic projection: link/equality tests fail, not silently use CLR behaviour.
  A missing effectful view reports a real link error only if its module participates; unused type imports require no kernel.
- Release benchmark: alternate checked and benchmark-only unchecked tight arithmetic, same work/answers away from overflow,
  31 samples after warmup; record machine, medians/ranges, allocations and checked/unchecked ratio. Unchecked code never
  enters production. Also report full compiled-wrapper cost separately. This completes milestone 4's proof.
