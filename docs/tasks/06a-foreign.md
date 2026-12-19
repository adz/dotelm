# 06a. Foreign declarations, typed dispatch and preflight

**Needs:** 05c. **Read:** `AGENTS.md`, `docs/boundary.md`, `docs/core.md`, `docs/checker-contract.md`,
`docs/kernel-types.md`; parser and checker declaration/interface code. **Own:** foreign syntax/checking metadata, generated
contracts/requests/adapters, generic runtime registry/preflight and tests. Serial prerequisite for 06b. Tests first;
run `mise run check` before commit. Publish the implemented public boundary here; later libraries may not use internals.

Add library-only `foreign module`, opaque bodyless types, `effect type`, and bodyless signatures. Keep ordinary Elm's dangling
annotation rules and existing diagnostics. Extend checking metadata without changing rank-1 inference or contaminating its
canonical public fingerprint with implementation layouts. Generate ordinary foreign call interfaces and inert effect
requests from alias-expanded outer results, including extensions of an imported family. Freeze ABI/version rules and typed
registration/runner dispatch. Implement manifest closure validation before any Elm initialisation or native I/O. Generated
facades, metadata and bootstrap must be deterministic. Provide a small documented public API, not a generic object message bus.

**Tests first / done**

- Positive/negative parse/check fixtures for every new declaration; application spoofing fails. The entire old checker/
  parser corpus is unchanged. Aliased effect results dispatch; callbacks and effects nested inside ordinary records do not
  become operations. Another package's same-spelled type remains nominally distinct.
- A synthetic family with unrelated names and three generic parameters; its operation takes a polymorphically instantiated
  Elm callback. A generated generic handler applies/stores it via the safe protocol. Compile deliberate F#/C# implementation
  mismatches, and wrong record shapes: their builds must fail.
- Count native actions: constructing/partially applying operations causes zero; interpreting uses the registered handler.
  Generated dispatch contains no reflective generic construction, `DynamicInvoke` or member lookup. Check emitted IL calls.
- Missing handler only inside a later continuation/dead branch, transitive native dependency, missing root runner, duplicate
  registration, ABI mismatch and an unsupported kernel all fail preflight **together**, with complete deterministic text/
  structured goldens. Module initialiser, handler, timer, socket and database sentinels remain untouched.
- Rename all synthetic types/operations, regenerate and run unchanged algorithms. Fresh-process output bytes match; changing
  an external scheme invalidates an old native binding. No effect/program module names enter compiler implementation.
