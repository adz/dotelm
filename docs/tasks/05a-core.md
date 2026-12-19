# 05a. Typed core — milestone 4

**Needs:** completed milestone 3 and backend trial. **Read:** `AGENTS.md`, `docs/core.md`, `docs/checker-contract.md`,
`docs/language.md`, `docs/kernel-types.md`; checker consumers and trial core/lowering. **Own:** core types, lowering,
printer/validation and tests. All 05/06 tasks are serial; finish this task before 05b. Builders run `mise run check` before
committing; no vendor changes, skipped tests or unfinished later-stage stubs.

Done; [core.md](../core.md) describes the result. The evaluator in the tests is also the reference for generated code in 05b.

Build an independently owned target-neutral core and a small lowering/printing surface. Preserve schemes, explicit scopes,
instantiations, recursive groups, nominal definitions, external identities and debug sites. Lower sugar and patterns to
strict operations and decision trees. Add catalog evaluation/projection metadata, not effect/program name tests. Validate
scope, node types, projection dominance, constructor arity and decision exits without doing inference again. Reject invalid
input as an internal compiler diagnostic with an Elm site, never guessed IR. Freeze this core interface for 05b/05c.

**Tests first / done**

- Golden core for nested union/list/tuple/record/alias patterns, crossed alternatives and shared branches. A test-only evaluator
  compares independently specified results; a subject with a counted external call is evaluated once, and untaken branches
  do not execute. Projection before tag testing must be detected by a deliberately invalid core fixture.
- Record constructor arguments differ from ordinal field order; record/update RHSs call distinguishable counted functions.
  Assert values **and** call order/count. Infix short circuit skips a fault; an ordinary Boolean function application does not.
- Application-bound identity at Bool/String; a captured monomorphic variable; a number definition used at Int/Float; bare row
  reuse; opaque nominal types from different modules. Assert explicit quantifier/use correspondence, not just printer text.
- Renumber checker variables/bindings consistently and move irrelevant comments: canonical semantic core is unchanged apart
  from its separate site map. Drop/mis-scope an instantiation: validation fails. No checked surface or source-text handle
  survives lowering; a consumer test constructs/prints core without loading parser/checker state.
