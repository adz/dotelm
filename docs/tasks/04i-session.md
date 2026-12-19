# 4i. Immutable incremental checking sessions

**Needs:** 04h. **Own:** `Session*.fs`, graph/snapshot tests and project entries.
**Read:** task 04; `checker.md` Recursion, Independent errors, Interfaces; corpus S; shared Session/Bootstrap contracts.

Implement the exact `Session.empty`, `Session.update`, `Session.check` boundary and contracted statistics. This is the real
project/source-graph driver; replace the integration tests' temporary topological test driver where appropriate.

- Combine catalog-supplied pinned sources with application edits; check every pinned body on the initial cold pass, never
  manufacture public library interfaces from annotations alone. `empty` has pending pinned inputs, not prechecked type caches.
- An immutable snapshot holds source/parse results, forward/reverse source graph, current checked/blocked module results,
  public bytes, origin indexes, diagnostic roots and dependency-interface input versions. No stage-global registry, mutable
  solver cache, hidden disk read during inference, or history-dependent result. Persistent maps/structural sharing are fine.
- Recheck changed modules, then importers only when their public contract/status changes; stop at an unchanged interface.
  Handle imports changing, module additions/removals, parse failures, cycles, package/profile changes and good/bad recovery.
  Return all current diagnostics, not only diagnostics from the files processed this time. No-op content does no work.
- Reject every cyclic source-import SCC (self-import too), with exact G001 cycle/origin diagnostics. Check independent local
  code with blocked cyclic dependencies rather than bailing out on the whole project. Source graph edges and trusted nominal
  signature references are different. Use `parsePartial` and its explicit damage roots to check intact declarations, without
  inventing missing syntax or exposing a successful partial interface.
- Publish an immutable versioned reply with actual work counters. `Session.check` is the cold/no-cache reference. Refresh
  related-origin ranges at reply time independently of cached type diagnostics. Do not retain all historical revisions.

**Tests first / done**

- All S snapshot fixtures, exact positive inferred interfaces, exact rejected diagnostics and actual invalidation counters.
  Private A edit in A -> B -> C checks A only; public edit checks B and C only as far as interface changes require. Disconnected
  errors survive every reply. Profile changes cannot leave trusted signatures stale.
- Good -> bad -> good; old-good signatures never validate a currently broken exporter. Unknown/removed modules and parse
  failures block dependent uses without false follow-ons, while unrelated bad declarations still report their exact errors.
- Independent module cycles and self-cycles have the exact G001s from P; a separate T001 in a cyclic module still appears.
  Moving an exported definition updates an importer's related range even when the importer was not inferred again.
- For each edit, compare with a **fresh** full check, excluding work counts/version only: full text/JSON and canonical inferred
  interfaces equal. Deterministic generated edit sequences cover imports, exposed lists, types, fixities and failures.
- Keep snapshot N and fork two independent successors concurrently; both match cold answers, and N's results remain byte-for-
  byte unchanged. Statistics are checked against instrumented stage calls, not fabricated lists. `mise run check` passes.
