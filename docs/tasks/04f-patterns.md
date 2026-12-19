# 4f. Pattern usefulness and exhaustiveness

**Needs:** 04d. **Parallel with:** 04e. **Own:** `Coverage.fs`, coverage tests and project entries.
**Read:** task 04; `checker.md` Patterns and Independent errors; corpus P; shared contracts.

**Entry:** `Coverage.check : Candidate -> Diagnostic list`.
Use committed resolution/inference with fixture contexts; do not import the other builder's unfinished catalog.

- Typed pattern-matrix specialisation/usefulness over nominal constructors and finite products, with list/tuple/record,
  alias and literal patterns. Detect useless rows **against all preceding useful rows**, not just an identical predecessor.
- Check cases, parameter vectors (including lambdas) and destructuring bindings. Reject refutable binding patterns; accept
  single-constructor products with exhaustive subpatterns. No arbitrary union unfolding or target-domain enumeration.
- Stable missing witnesses and primary ranges follow corpus P. Limit displayed witnesses, not the proof. Abstract imported
  unions do not leak their constructors. A redundant branch is an error, not an optional warning.
- Skip only coverage obligations whose subject/pattern types are poisoned. Still check the patterns when a branch body has
  an independent type error. Preserve original branch order; core will construct its own decision tree later.
- Memoise repeated matrix states and use explicit work stacks for unbounded input spines. Never answer “exhaustive” because
  a search budget was exhausted. Read only immutable candidate data; no retained coverage cache between calls.

**Tests first / done**

- Every P match accepts/rejects as specified; exact C001/C002 text/JSON fields, witnesses and ranges. Assert the positive
  functions' full schemes as well: Maybe Bool cases return `number`, list cases `List a -> number`, and `unbox` has
  `M.Box a -> a`. Positive pattern coverage cannot hide a wrong inferred subject type.
- Nested constructors, crossed tuple matrices, 40-way unions, literal duplicates, default after complete constructors,
  exact-list/cons overlap, whole-value aliases and opaque types. Include a pattern useful only for a nested constructor
  field: a tag-only implementation must fail the tests.
- A bad body plus a missing pattern reports both roots after combining inference and coverage lists. A bad constructor
  pattern does not produce a bogus missing witness or redundant row. Multiple separate cases each report their own error.
- Repeated/concurrent calls return the same list and do not change the input. Test large flat lists/branch sets and recursive
  nominal types without overflowing the process stack. `mise run check` passes in this worktree alone.
