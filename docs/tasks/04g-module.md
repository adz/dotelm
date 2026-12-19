# 4g. Public interfaces and complete module checking

**Needs:** merged 04e and 04f. **Own:** `Interfaces.fs`, `Checker.fs`, integration/interface tests and project entries.
**Read:** task 04; `checker.md` Interfaces, Independent errors and Core; all acceptance corpus sections; shared contracts.

**Entries:** `Interfaces.create`, `Interfaces.canonical`, `Interfaces.surface`, `Checker.checkModule` exactly as contracted.

- Compose resolution -> inference -> coverage, gathering/deduplicating all diagnostics by root ID. A failure returns a blocked
  surface, not a typed success or an old interface. All successful nodes are fully typed and poison-free. Export only selected
  local declarations/constructors/operators, not imported names. Preserve per-module source origins separately.
- Construct the complete public checking contract and its referenced nominal closure. Alias expansion and constrained/row
  variables must survive module boundaries. Hide private nominal representations, but never pretend a transparent alias is
  opaque. Include visible constructor details, record-constructor argument order, operator fixity and targets.
- Canonicalise checking interfaces as versioned deterministic bytes, with alpha-renamed scheme variables and ordinal maps;
  exclude locations, private implementation/foreign-view implementation IDs and allocation order. Ordinary definition versus
  external implementation is not itself a change of Elm checking type. Copy outgoing buffers; no caller can mutate a cache.
- Keep a source-location index with canonical identities for diagnostic origins. The checking fingerprint must not change
  merely because an exported definition moves; the location index must. Core receives the entire successful contracted tree,
  not the original syntax with unresolved semantic work left over.

**Tests first / done**

- Rerun **every** corpus program through `Checker.checkModule`; accepted schemes and complete rejected text/JSON lists match
  the independent goldens. Run every source module in `vendor/*/src` in a test driver ordered by source dependencies, with
  complete resolution/inference/coverage. This is the first whole-module proof; a body-only inference pass is not enough.
- Check the stale vendored JSON test using precise local `Test`/`Expect` fixture interfaces: it is rejected for the actual
  String/error mismatches. Do not skip it, weaken equality, or implement the milestone-4 test library in this task.
- Exact canonical bytes repeat across processes/runs and alpha-renamed equivalent fixtures. Bytes stay equal for comments,
  moved declarations, local renames, private body edits and a hidden union's constructor-body edit. They differ for exported
  scheme/constraint/alias/arity changes, exposed constructor sets/order, record-constructor parameter order and operator fixity.
- Cross-module accepted/rejected pairs prove no accidental constructor leakage, scheme sharing, closed-row subtyping, alias
  opacity or loss of constrained variables. Public functions may mention a private nominal type without exposing its name.
- Contract-consumer tests walk the successful result as a fake core reader: every value/constructor/field operation has its
  required type/identity/instantiation, and no raw precedence/name/coverage work remains. `mise run check` passes.
