# 4j. Resident compiler and enforced speed limits

**Needs:** 04i. **Own:** CLI check/service code, protocol tests, deterministic workload generator and performance runner.
**Read:** task 04; `plan.md` Speed limits; `checker.md` Interfaces; corpus S; Session/diagnostic contracts.

## Resident operation

- `termacy-elm serve --project ROOT --pipe NAME` runs an explicitly started local named-pipe compiler process. A thin
  single-owner queue calls `Session.update`; no application web server, watcher or language server. Client disconnects never
  partially mutate a snapshot. Keep only the current published snapshot; in-flight readers may hold older immutable ones.
- `termacy-elm check --project ROOT --pipe NAME --format text|json` reads input files at the client, sends replacements/removals
  relative to a status reply and prints the returned diagnostics. `--fresh` instead uses `Session.check` in
  a fresh process; same source/configuration gives the same answer. Check errors exit nonzero, protocol errors distinctly.
  Source enumeration/loading is explicit; no background network or package-version solving.
- Use newline-delimited version-1 JSON over the pipe, UTF-8, one request/reply per line. Read-only `{"protocol":1,"op":"status"}`
  returns `protocol`, current `version` (initially 0), and sorted `sources` identities/paths/content digests. Edit fields are
  `protocol`, `op:"edit"`, `version` (current + 1), `reloadCatalog` (bool), `edits`; replace supplies `package`, dotted `module`,
  project-relative `path`, complete `text`; remove supplies identity. The first edit supplies all application source files;
  pinned library sources come from the catalog and are checked during initial load. Reload is an
  explicit `Bootstrap.load` followed by `Session.Reconfigure`, never an inference side effect. A stale client re-reads status
  and recomputes its delta. Reply fields: `protocol`, `version`, `diagnostics` (the Diagnostics.json array),
  `types` (scheme strings of the application modules this edit
  reached; the others are unchanged), `work` (actual stage counts/identities). Document concrete
  wire examples with complete golden tests. Reject invalid JSON, protocol versions and versions other than current + 1 **before**
  changing the snapshot: request errors Q001 `Invalid JSON.`, Q002 `Unsupported protocol version.`, Q003 `Stale version.`, Q004 with the catalog's own errors.
  The envelope is `{"protocol":1,"requestError":{"code":"Q003","message":"Stale version."}}` plus LF (likewise other codes).

## Fixed workload (not padding)

Generate exactly **100 application modules × 1,000 LF-terminated lines = 100,000 lines**, excluding package dependencies:
Root, Branch00–08 and Leaf000–089 (ten leaves per branch). Each branch imports Root; each leaf imports its branch. Root exports
an alias `Payload` and its maker; branch/leaf public wrappers use/forward this type so a transparent alias change propagates
through **all 100 modules**. Other declarations are private but checked and linked into the module's value-dependency graph.

Use a fixed-seed deterministic mix of nominal unions, nested Maybe/Result/list cases, closed/open records and updates,
constrained operators, unannotated higher-order functions, polymorphic lets and recursive functions; not 99,000 comments,
unused import lines or repeated identity-only declarations. Reach exactly 1,000 lines using live small declarations, not
blank padding. Check in generator parameters and structural-count assertions; 04a's oracle validates all distinct templates.

Measure four alternating edit/revert scenarios: (1) private Leaf000 body 1 <-> 2; (2) the same leaf gets a single annotated
Int/Bool error <-> repaired; (3) Root's Payload gains/loses a Bool field, updating its maker so both revisions are valid;
(4) Root's value field changes Int <-> String with its maker, provoking a fixed, independently specified set of branch errors.
No source edits are needed in importers in scenario 3. Assert exact types, exact error sets/ranges in 2/4 and real work counts;
scenario 3 must infer all 100 modules. Invalid answers must not be the fast path that “passes” the benchmark.

## Gates / done

- Dedicated **Release** runner, resident service already loaded and JIT-warmed; 10 warmups then **31 samples per scenario**,
  alternating versions. Time at the already-connected client immediately before writing the complete edit request until the
  complete matching reply has been read and decoded. Include IPC, parse, resolution, inference, coverage, graph/interface
  comparison and serialization. Exclude generation, initial load, process/JIT startup and oracle/cold verification only.
- Time the single edit round trip with a known acknowledged version; the CLI's optional status/enumeration phase is input
  discovery, not checking, and is reported separately. There is no extra untimed graph/type work between status and the edit.
- Enforce medians **<=100 ms** for 1/2 and **<=500 ms** for 3/4 in `mise run check`, without an opt-out/slow-machine multiplier.
  Record cold-load time separately, median/p95/min/max, allocations/GCs, counts, CPU, RAM, OS, runtime, build configuration,
  generator seed and source digest in machine-readable results. Commit the measured baseline outside docs, not session notes.
- Outside each timed interval compare diagnostics and canonical interfaces to a fresh full check of that exact revision.
  Alternate two genuinely different versions, not a no-op or cached historical result. Inspect retention over 200 edits;
  memory must stabilise after collection rather than retaining every syntax tree/arena.
- Protocol tests stream multiple valid/invalid requests through one process, assert the exact R/T/C diagnostics and exact
  scheme strings, recover after malformed/stale requests, and compare to one-shot output. Concurrent clients cannot publish
  mixed revisions. No output generation or runtime execution is involved in any checker speed measurement.

If a gate fails, report its measurements and fix/profile it; do not reduce line count, fan-out, language mix, error checking or
measurement scope. These are acceptance limits on this documented workload, not a worst-case bound for arbitrary HM programs.
