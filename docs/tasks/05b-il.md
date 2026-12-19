# 05b. Runtime values and verified IL

**Done**, with these changes: recursion goes about 100,000 calls deep, not a million, for the reason in [core.md](../core.md);
places are constants beside each operation and not a separate map; the bootstrap and contract assemblies belong to 06a.
[Running speed](../running-speed.md) has the measurements.

**Needs:** 05a. **Read:** `AGENTS.md`, `docs/core.md`, `docs/language.md`, `experiments/backend/RESULTS.md` and its emitter,
lowering and harness. **Own:** C# runtime values and helpers, IL generator/link-image/bootstrap and tests.
Do not copy trial limitations into production. Begin with failing end-to-end tests; run `mise run check` before committing.

Implement the representation table, record classes and label interfaces, generic helpers and polymorphic bindings. Generate
direct calls, closures, partial applications and constructor functions with correct capture/evaluation order. Implement self
loops with simultaneous replacement, and continuing on a fresh stack for every other recursion. Emit deterministic persisted IL,
contract/bootstrap artifacts and source fault maps. A public pure export has a normal synchronous .NET facade; compiler-side
binding supplies a typed factory, and application execution uses no reflection. Link symbolic externals against fixture
implementations here, not fake production kernels. Reload whole images; no live-value migration or module cache.

**Tests first / done**

- Compile through the checker/core, not only handwritten IR: a million self-tail steps swapping arguments, mutual recursion,
  closure-mediated calls and 1,000,000 non-tail calls. Repeat through a foreign callback.
  In a child process, recursion without end gives an Elm fault and the host carries on; expected numeric answers are independent.
- Generic closures capturing different types, partial application at every arity, polymorphic lets and distinct nominal
  types. Instantiate one open-row accessor/update at two layouts, with other fields sorting before/after its named field;
  cross module boundaries and assert all untouched fields and originals survive. Compile negative .NET shape/type clients.
- Independently test every checked integer boundary, negative integer power, MinValue literal/division/remainder, division
  by zero, Float conversion bounds/NaN and both numeric instantiations. Assert complete source-aware faults. These tests
  use primitive IR/fixture bindings; full wrapper execution belongs to 05c.
- ILVerify **every distinct** image, including generic/record/deep-recursion paths; no exemptions. Repeated fresh-process
  generation gives identical PE/bootstrap/maps. A private hidden-layout change alters ABI bytes but not checking bytes.
- 200 collectible image replacements: old callbacks still call old code, new runs call new code; after explicit disposal
  weak contexts collect. Verify no factory, handler registry or host delegate roots old assemblies. Compare
  speed and allocation with the trial's four programs: more than 1.2 times slower needs an explanation, and is not accepted silently.
