# 4b. Names, declarations, operators and binding groups

**Needs:** 04a. **Parallel with:** 04c. **Own:** `Resolve*.fs`, resolution tests and their project entries.
**Read:** task 04; `checker.md` Resolution, Operators, Recursion; corpus R and P's recursion cases; shared contracts.

**Entry:** `Resolve.run : ModuleContext -> Module -> StageResult<ResolvedModule>`.
Fixture tests supply immutable contexts and dependency interfaces; do not depend on the future catalog or inference engine.

- Implement Elm namespaces, qualified aliases, exposing/opacity, ambiguity, local no-shadowing, explicit/default imports,
  annotation attachment, package visibility, duplicate checks, alias expansion, type arities and constructor schemes.
  Primitive identities and permissions come from context, not names found in source text.
- Produce the resolved tree/IDs exactly as contracted. Inferable same-module values are `Reference.Local`, never fabricated
  imported schemes. Local operator targets use `ResolvedOperator.Function = Local ...`, even without annotations.
- Group flat operators linearly with imported precedence/associativity; reject conflicts before type inference. Preserve
  operator identity and ranges. `(op)` resolves to its function. No binary-target arity guess: record the obligation for 04d.
- Compute nested and top-level resolved dependency SCCs; distinguish complete inference edges from zero-delay recursion
  edges. Reject eager cycles and alias-only cycles; accept functions and delayed values. Check nominal recursion without
  infinitely expanding aliases. Bad references/patterns/annotations carry root IDs and do not abort unrelated declarations.
- Check authorised legacy header additions and port rules from fixture contexts; no runtime, fixed effect names or foreign
  parser syntax. Resolve all ordinary source bodies, not just exports. Return context problems once, by diagnostic ID.

**Tests first / done**

- All corpus R verdicts, exact names, constructor schemes, grouped trees and error goldens. In particular opaque `Token`
  cannot be constructed, a closed record alias keeps argument order, and a repeated canonical import is not ambiguous.
- Accepted `Box` / record constructor schemes; accepted delayed `Stream`; rejected annotated eager `ones` has exact G002.
  Test annotation scope, recursive destructuring, independent SCCs, shared source ranges and >10,000 flat infix operands.
- Additional goldens: adding a constructor to an opaque export does not expose it; aliases cannot hide record fields;
  import aliases which share a spelling with an exposed type do not collide across namespaces (the HTTP package uses this).
  Import collisions are not resolved using type expectations or source ordering.
- Resolve a module with three unrelated missing names and one good constructor use: exactly three root errors; preserve the
  good result. Exercise context damage metadata with hand-built fixtures: proven damaged binders and genuinely uncertain
  lookups are poisoned, not diagnosed again. No blanket failure value and no speculative type error. `mise run check` passes in this worktree alone.
