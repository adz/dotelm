# 4d. Infer complete module bodies

**Needs:** merged 04b and 04c. **Own:** `Infer*.fs`, source inference tests and project entries.
**Read:** task 04; `checker.md` Inference and Independent errors; corpus I and S's local-error cases; shared contracts.

**Entry:** `Infer.run : ResolvedModule -> StageResult<Candidate>`.
Use committed resolver/solver implementations with hand-authored dependency contexts; no dependency on the future catalog.

- Infer every expression and pattern, including private helpers, constructor applications, record constructors, negation,
  updates and grouped infix calls. Check operator targets have at least two function arguments (the result may itself be a
  function). Integer patterns are Int, integer expressions are constrained numeric, decimals Float, conditions Bool.
- Use dependency SCCs, monotypes during recursion, level-based let generalisation afterwards, and fresh schemes at each use.
  Skolem-check annotations for generality/entailment. Generalise destructured bindings safely; never generalise captured
  lambda variables. Pattern arity/name errors are already resolved, not a reason to repeat their diagnostics.
- Implement expected-type-directed descent where useful for exact errors: the wrong element of a list/record is the primary
  site, not the whole surrounding declaration. Keep independent argument/field/branch obligations alive after a failure.
- Trail/rollback failed obligations and retain poison provenance. Never erase known remaining arguments of an annotated
  function because its first argument is wrong; never generalise an invalid result into a usable scheme. A blocked reference
  causes no invented mismatch, while independent healthy expressions still check.
- Freeze every node and pattern type, binder scheme, explicit variable scope, scheme-to-body quantifier correspondence and
  instantiation arguments. This is the contracted `Candidate`, not a syntax tree plus a bag of pretty-printed types.
  No mutable arena, unchecked annotation or free solver cell escapes. Retain valid recursive groups for core.

**Tests first / done**

- Entire corpus I through parse -> resolve -> infer: exact positive principal schemes and exact negative diagnostic fields,
  not just success/failure. Include application-bound polymorphism, capture unsoundness, rigid annotations, row reuse,
  constraint intersections and generative unions. Compare the positive schemes with 04a's reference observations.
- The three-error annotated call in S reports all three exact T001s. `broken = missing; use = broken True` adds no false type
  error; an unrelated wrong `String.length False` does. A single failed multi-field obligation cannot contaminate another.
- Two independent top-level identities do not share variables; an actual recursive SCC does. Recursive use at a
  different type is accepted with an annotation and rejected without one. Reordering independent definitions preserves schemes, and annotation type variables are fresh
  across separate annotations. Nested let/function scope tests detect both over- and under-generalisation.
- In every successful candidate, all AST nodes have types, every referenced local has its binding entry, no poison remains,
  every polymorphic use has its instantiation, and every scheme parameter maps to the correct module variable. Repeat runs
  are structurally equal and concurrent calls do not interfere. Check 10,000-term operator and `else if` spines with explicit
  work stacks where needed; the parser's nesting limit does not bound these flat inputs. No process stack overflow.
  `mise run check` passes without coverage/catalog stubs.
