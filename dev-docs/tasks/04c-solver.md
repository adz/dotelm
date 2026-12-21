# 4c. Call-local type solver

**Needs:** 04a. **Parallel with:** 04b. **Own:** `Solve.fs`, solver tests and their project entries.
**Read:** task 04; `checker.md` Inference and Independent errors; `checker-contract.md` Solve signatures; corpus I.

Implement exactly the contracted `Solve` API. Its arena is a private implementation component of **one inference call**,
not a stage output, process singleton or snapshot. Other stages never receive it.

- First-order unification, occurs checks, levels, fresh instantiation, rigid skolems/escape protection, constraint entailment
  and generalisation. `generalise` returns the public scheme plus its arena-parameter correspondence. Never default a
  generalised `number` to `Int`. Ordinary value definitions have no value restriction.
- Constrained-variable meet and structural propagation, including `compappend`, work in either unification order. No implicit
  Int/Float conversion, comparability for Bool/records/unions, or safe-equality class.
- Closed/open and open/open record unification with shared tails, disjoint fields, duplicate exclusion, record-only tails and
  tail occurs checks. A row variable used bare remains a record remainder. No width subtyping or type-changing updates.
- `unify` may mutate its arena on success. A caller can bracket an obligation with checkpoint/rollback; rollback restores
  links, ranks, levels, constraints and fresh allocation bookkeeping. It must undo a failure **after** several successful
  field unifications as well as immediate failures. Frozen values never change after subsequent solving.
- `freeze` fully follows links and flattens rows. Scheme variables, module variables and fresh instantiations cannot alias by
  coincident integer IDs. Poison is provenance, not a generalisable universal type. Failures are data, not process exceptions.

**Tests first / done**

Use the oracle-checked source examples in I to author constraints **by hand**; these tests need no unfinished resolver.
Generalise identity (`a -> a`), increment (`number -> number`), field projection (`{ r | x : a } -> a`), and combined append /
comparison (`compappend -> compappend -> Bool`). Test two independent instantiations versus a shared monomorphic lambda.

- The constraints from `self x = x x` fail with the exact frozen equation `a = a -> b`; Bool at Int fails Int/Bool;
  Bool comparison fails comparable/Bool; rigid `a` versus Bool cannot specialise a false annotation.
- Every lattice meet, nested comparable tuples/lists, lists of functions append successfully but are not comparable, row-tail
  cycles reject, and closed `{x:Bool}` differs from `{x:Bool,y:String}`. Reversing operands preserves verdict and scheme.
- After a failed multi-field unification and rollback, a different valid obligation succeeds with its original levels/classes.
  A previously frozen result is unchanged. Run two arenas interleaved and concurrently; their answers are independent.
- A level tied to the environment is not generalised; deeper unconstrained variables are. A skolem cannot escape into an
  outer monotype. Repeat tests with fresh IDs shifted to expose scope-ID collisions. `mise run check` passes independently.
