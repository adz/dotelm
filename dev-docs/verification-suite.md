# Verification suite: design for `dotelm test`

**What was built differs in three ways.** Approval keeps no candidates, run ids or manifests: `approve` runs the tests and
writes the files, and git shows the change. Failing arguments are not stored, because the seed is fixed unless given. A
passed fuzz test does not need a release exception. The user's view is in [test.md](../docs/test.md).

Implementation design, not an existing command: unchanged Elm tests, useful counterexamples and explicit approvals.
No new Elm syntax, runtime reflection, compiler knowledge of effects, or network dependency is introduced.

## Starting point

- `Project.checks` reads `src/`, `checks/` and `tests/`; ordinary builds read only `src/`.
  Project source directories and test dependencies in `elm.json` are not resolved today.
- `tests/elm/support/{Test,Expect,Fuzz}.elm` is a shim: fixed examples, no shrinking/store, not elm-explorations/test.
  `GenerateTests.fs` checks more than 300 elm/core tests and deliberately broken unit/fuzz cases through it.
- `Checks` already generates/shrinks/replays Bool laws in killable workers, with dependency-aware caching and honest proof status.
- `ReleaseGate.fs` gates file-output builds, but pipe builds bypass it and unknown-verdict bugs can be exempted.
  `Inspect.fs` scans application sources; named proofs read all three roots and start a fresh property session.
  Its JSON is not the CLI proof report, and inspect currently exits zero for any successful tool response.
- Mutation is explicit and reports weakness without blocking, except for prover bugs. Preserve that policy.

## Commands and discovery

```text
dotelm test --project DIR [--test ID] [--seed N] [--count N] [--full] [--format text|json]
    [--library DIR]... [--assembly FILE]... [--libraries DIR] [--pipe NAME]
dotelm approve --project DIR --run ID --snapshot ID [--snapshot ID]...
```

`test` runs unit/fuzz/snapshot leaves and the existing Bool laws and contract obligations in one report.
`--test` selects an exact root/leaf ID; reports are partial, including reached obligations. Unfiltered runs include all obligations.
No selection means every exposed value of the resolved package type `Test.Test` under `tests/`.
Other packages' same-named types are not tests. Workers expand trees; IDs are module/value/label paths, not lines or entry names.
Duplicate label paths within a root are suite errors, not overwritten results; empty groups are explicitly empty.
Separate exposed aggregate roots remain separate suites, even when they refer to the same child value.
Discovery faults are failures of their root; every other independently discoverable root still runs.
No tests/obligations, an empty filter, invalid options or unresolved dependencies are request errors, never green runs.
Hints use `test --test ID`. Ordinary builds stay fast and ungated; `--release` invokes verification.

## Package and runner boundary

1. Baseline compatibility is elm-explorations/test 1.2.1, named by vendored elm/core's test manifest.
   Tests using its `Test`, `Expect`, `describe`, `test`, `fuzz`, `fuzz2` and other public APIs stay unchanged.
   The existing shim remains a compiler fixture; it is never installed as the real package or silently substituted.
2. The distribution bundles the approved upstream 1.2.1 release, unmodified, with its licence and pinned signatures.
   Commands reading `tests/` load it without an option; ordinary builds, runs, checks and resident application snapshots
   do not read, parse or check it. The compiler fixture shim is not installed.
   `Test.Html.*` requires elm/html and elm/virtual-dom, which are not bundled; imports report those missing dependencies
   explicitly rather than loading broken modules. Local extra libraries still use `Bootstrap.add` in dependency order.
   The command does not download, solve versions, edit manifests or search arbitrary machine directories.
3. Keep upstream package sources unchanged. A content-pinned, versioned runner bridge in test tooling uses the public
   runner where sufficient. For generator traces, typed arguments and private runner state, it adds generated wrappers
   and instruments a separate in-memory test core image, after ordinary checking/lowering.
   This bridge understands the pinned test library, not the compiler's parser, checker, lowering or IL generator.
   Validate private representation/signature assumptions before transformation; a mismatch cannot fall back to the shim.
   Preserve upstream expectation, skip, focus and generator semantics; differential fixtures cover the supported API.
4. Typed core supplies test root identities and all concrete adapter types. Generate direct calls and argument codecs,
   just as compiled Bool replay uses generated adapters. Never discover or invoke tests with reflection, parse
   `Debug.toString`, or rely on a test type's runtime name. Library selection and test instrumentation live in CLI/tooling.
   Any generally needed emit/codec facility has a type-driven interface, with no test or effect names in compiler stages.
5. Use isolated workers, not in-process user execution. Kill and reap the process tree on deadline,
   memory/output exhaustion, or cancellation. Discovery, generation, evaluation, shrinking and final replay are bounded.
   Start with existing evaluation limits: 5 seconds, 256 MiB and 16 KiB diagnostic output per evaluation;
   fuzzing has a separate 2-second generation/evaluation budget per leaf plus a 2-second shrink budget.
   Each phase uses the lesser of its own and remaining aggregate budget. Report the exhausted phase; never compare prefixes.
   Workers get no application environment; trusted foreign libraries are not a security sandbox.

## Properties, generation and replay

- Default seed is 0; default fuzz count is 100 admitted cases. Accept signed 32-bit seeds and counts 1–100,000.
  Always report seed, count, generator/bridge version, size schedule and limits. Boundary examples are counted separately.
  Seed each pinned elm/random stream by FNV-1a32 of u32-LE ID byte length, UTF-8 leaf ID, then i32-LE seed;
  interpret its modulo-2^32 result as signed Int32. Golden vectors fix behavior; filtering/order cannot change cases.
- Explicit `Fuzz` generators keep their domains, weights, maps, dependent choices and filters. Shrink generator choices,
  regenerating dependent values and rechecking filters, rather than inventing values outside the generator's domain.
  Record rejected attempts; exhausting the attempt/budget limit before the requested admitted count is not success.
- Add optional `DotElm.Fuzz.fromType` through the test companion library and generated, type-directed adapters.
  Derive bounded-size scalars, tuples, records, lists and recursive custom types, reusing Checks input descriptions.
  Opaque types use permitted constructors/factories and compiled invariant guards. Unsupported foreign/function values
  or types with no admitted values get an explicit diagnostic; never manufacture invalid inputs or claim a proof.
- A fuzz leaf is a property whose predicate is its expectation succeeding without a fault. The bridge retains its
  typed argument tuple, predicate and generator domain. Where expectation semantics can be lowered faithfully to Bool,
  submit that predicate to `Checks`; other expectations remain sampled, with the unsupported operation named.
  Proving a restricted generator's property does not prove a universal Bool law over the argument type.
  A Bool law in `checks/` may discharge the same fuzz predicate only with checked predicate identity, domain inclusion
  and safety assumptions. Never match merely by labels. A sampled fuzz success is Q004, never Q001.
  Unit execution remains required even if a related property is proved; fuzz replay/generation still tests the compiled path.
- Store failures in `.dotelm/test/failures/`, ignored by Git by default. Entries contain schema and generator versions,
  stable property ID, type fingerprints, exact typed argument bytes, choice trace, originating seed, dependency hash,
  failure kind and printable Elm arguments. The display string is not the replay format.
  Codecs preserve Int width, Float bits, constructors and record order without runtime reflection.
- Replay stored arguments before fresh generation, even after a predicate edit when the type remains compatible.
  Replay them directly: generator changes must not change saved arguments. Run invariant/domain guards first;
  incompatible entries are reported as stale, never silently counted as passing, and require regeneration.
  A previously failing case that now passes is reported as fixed; retain its entry as a regression input.
  Corrupt/unreadable stores and failed writes are explicit verification failures, not lost evidence.
  Write atomically; bound entries/bytes and report capacity exhaustion rather than silently evicting live failures.
- Shrink each failing tuple in a deterministic well-founded order: structure, then payload size and scalar magnitude.
  Accept a candidate only after compiled replay reproduces the same failure kind in the same leaf.
  Revisit structural candidates after payload changes; cap at 1,024 attempts and the shrink deadline.
  Report a locally minimal case only after exhausting its admissible smaller candidates; otherwise say “best found;
  shrinking stopped at LIMIT”. No promise of a globally smallest value for arbitrary generators.
  Replay the final arguments in a fresh worker before publishing them. Failure to reproduce is V009, never success.
- Share the typed failure store with Bool counterexamples through explicit property IDs and compatible codecs.
  Existing Q002 must still have compiled confirmation. Solver-only candidates and bounded proofs are not saved as
  confirmed failures. A crash/timeout is a failing execution, but never promoted to an invented Boolean counterexample.
  Test worker failure evidence and proof-model inconsistencies retain their different codes and bases.

## Snapshots and approval

- Companion `test-support/src/DotElm/{Fuzz,Snapshot}.elm` plus `test-support/elm.json` uses ordinary Elm, never vendor edits.
  `DotElm.Snapshot.text label string` and `value label value` return expectations; labels are unique within each leaf.
  Store approved files beside the test: `tests/Orders.snapshots/<encoded-leaf-id>/<encoded-label>.snap` for Orders.elm.
  Include format/version, full test identity and type fingerprint in metadata; IDs cannot escape that directory.
- Text comparison is exact UTF-8 content, including whitespace and final newlines; show escaped line endings in diffs.
  Value snapshots use a versioned canonical typed encoding with ordinal record fields, constructor names, and exact
  Float representation. Reject functions/foreign values without an explicit user projection to stable data or text.
  Never snapshot addresses, locale-sensitive output, or a truncated pretty-printer. Bound complete content at 1 MiB;
  exceeding that is a failure with a projection hint, not a match of prefixes.
- A missing baseline is V007; a difference is V008. Both fail and show a bounded diff, full artifact paths and next command.
  Testing writes only candidate artifacts under `.dotelm/test/candidates/<run-id>/`, never approved files.
  A manifest records selected IDs, complete candidate bytes, old baseline hashes, source/library/configuration hashes,
  seed and execution completeness. A leaf that crashed or did not finish cannot supply approvable candidates.
- Only explicit `approve --run ... --snapshot ...` creates/replaces approved files; no implicit initial approval,
  `--update`, auto-approval in CI, or MCP approval tool. Approval lists exactly what changed.
  Revalidate dependencies and old baselines, rerun selected leaves and compare full candidates before atomic replacement.
  A changed source, changed candidate, concurrent approval, unsafe/symlink path or stale manifest rejects the request.
  Approval does not turn the earlier report green: rerun `test`. Report obsolete baselines without deleting them.
  Failure-store writes have no authority to change snapshots.

## One report and release policy

A shared report model serves CLI text/JSON and MCP, with adapters from Checks and MutationTesting.
New commands use version 2; migrate prove/mutate/inspect explicitly in slice 10, documenting the default-version change
and retaining `--report-version 1` for existing CLI integrations. Legacy rendering wraps the same evidence, not another runner.
The envelope contains `version`, `scope`, source/configuration fingerprints, options, `complete`, `results`,
counts by kind/status, replayed/generated/admitted/rejected/reused counts, artifacts and `next` actions.
Each result has stable ID, kind, status, code, path, full range, expected, found, hint, evidence basis and dependencies;
optional fields hold seed, arguments, shrink bounds, diff and release exception reason. Order by source and stable ID.
Timing/resource measurements are optional telemetry outside deterministic evidence. Missing data is explicit, not zero.
Text and JSON have identical facts and decisions; failure output leads with smallest arguments or the snapshot diff.
Proposed codes (register in `Codes.fs` with exact diagnostic tests):

| Code | Meaning | `build --release` |
| --- | --- | --- |
| V001 | Executed unit passed / approved snapshot matched | Accept; not a universal proof |
| V002 | Expectation failed | Block, no exception |
| V003 / V004 | Crash / timeout or resource exhaustion | Block, no exception |
| V005 / V006 | Test not run / explicit skip or focused-out test | Block, no exception |
| V007 / V008 | Snapshot absent / changed | Block until explicit approval and rerun |
| V009 | Final replay inconsistent | Block as harness bug |
| V010 | Invalid/stale approval request | No approval; cannot authorize release |
| V011 / V012 | Invalid suite or persistence / harness infrastructure failure | Block |
| Q001 | Property proved | Accept, retaining basis and assumptions |
| Q002 / Q003 | Refuted / prover inconsistency | Block, no exception |
| Q004 / Q005 / Q006 | Tested not proved / still checking / not checked | Reviewed proof exception only |
| Q007 | Weak-rule advisory | Informational, alongside the actual proof result |

Unproved fuzz properties need reviewed release exceptions just like Bool laws/contracts; sample counts never grant release.
Cancellation marks remaining tests V005 and `complete=false`. Focus/skip remain visible, never “passed”.
Solver-budget exhaustion remains a proof unknown; compiled execution timeouts are V004 and cannot be exempted.
`test` exit 0 means all selected executable tests completed successfully, with sampled-property/proof warnings allowed;
1 means any refutation, failed/skipped/incomplete execution, source or infrastructure error; 2 means invalid request.
Proof-only unknowns are warnings here, not passed tests; `prove` retains its stricter all-proved exit policy.
`approve` exits 0 only for the explicitly requested completed changes, 1 for rejected evidence/I/O, 2 for invalid arguments.
The MCP `test` tool accepts `test`, `seed`, `count`, `full` and returns the identical envelope through `Inspect.call`.
MCP reports ordinary failures as structured evidence, not JSON-RPC errors; invalid arguments are request errors.
`inspect ... test` applies the same 0/1/2 policy as the direct command, not current inspect's unconditional success.
Release runs the complete, unfiltered suite and full proofs against the exact build snapshot before output/load.
Release accepts `--format json` for the same envelope; msbuild rendering uses the same blocking diagnostics.
No tests is allowed for a release with no test declarations; discovery/type errors and empty declared suites still block.
Exceptions retain human-edited `release-exceptions.json`: missing reasons and stale/now-proved IDs block;
refutations and harness bugs cannot be exempted. Include every exception and every zero count in release evidence.
Reject `--release --pipe` until resident builds use the same gate; never let it bypass verification.
A blocked release writes/loads no new assembly. Approval and mutation are never implicitly invoked by a build.
Mutation stays informational except bugs; test kills use shared evidence but never write stores or snapshot candidates/baselines.

## Reruns after an edit

- One resident verification session owns immutable source snapshots, lowered core, test discovery and evidence dependencies.
  Extend scanning to all verification roots, with separate library configuration; do not pollute ordinary `run` scope.
- Recheck edits through `Session`; invalidate test results on reached implementation bodies, not only public interfaces.
  Register discovery dependencies on complete test roots. Generated/indirect calls conservatively depend on all reachable
  modules; uncertain discovery depends on the whole project. Removed leaves disappear and stale exceptions are checked.
- Reuse only complete successful evidence for unchanged dependencies, runner/codec versions, options, seed/count,
  snapshot bytes and failure-store contents. New saved failures replay even for an otherwise unchanged property.
  Predicate, invariant, factory and proof-provider changes invalidate their dependants transitively.
- Snapshot edits rerun comparisons and affected leaves; approval invalidates corresponding cached comparisons.
  Seed/count changes rerun fuzzing, not unrelated units. Catalog/binding changes recreate the entire verification session.
  Never cache workers, delegates or load contexts. Fresh and resident reports must agree, including ranges after edits.
- Do not present an old snapshot's answer as current while a new run is pending. Cancel superseded work and tag results
  by snapshot. `--full` completes proofs off the quick feedback path; release waits for current full evidence.

## Invariants and the tests that establish them

| Invariant | First regression test; prove sensitivity by breaking the guarded behavior once |
| --- | --- |
| A failing test is never reported passed | `VerificationTests`: broken unequal and fuzz leaves beside a passing leaf; assert IDs, V002, exit 1 in text/JSON/MCP |
| A fuzz failure replays with identical arguments | `FuzzReplayTests`: persist, restart, change seed/generator, compare typed bytes before any fresh sample |
| Crash/timeout is failure, not skip | `TestWorkerTests`: fault, endless recursion, worker death and oversized output in every phase; server survives |
| Same seed produces the same cases | `FuzzTests`: golden traces across fresh/resident, filters, changed scheduling and selected leaves |
| Snapshots change only through approve | `SnapshotTests`: hash baseline directory after pass/fail/crash/build/mutation; stale approval and symlink attacks reject |
| No runtime reflection | `TestAdapterTests`: inspect emitted IL for reflective calls, run typed adapters and verify IL; AOT host integration fixture |
| Compiler has no effect names/special cases | `TestAdapterTests`: arbitrary library/program-type names compile with no adapters; source guard keeps test/effect dispatch outside compiler stages |
| Cached evidence equals fresh evidence | `VerificationSessionTests`: private body, type rule, snapshot, failure-store and provider edits compared with fresh runs |

## Slices in build order

Each slice starts red, proves test sensitivity, adds implementation/diagnostics/docs, then runs the test project; never weaken shims.
No builds/tests during this design task. Below, `Cli/` means `src/DotElm.Cli/`, `Compiler/` means `src/DotElm.Compiler/`;
named F# tests live in `tests/DotElm.Tests/`; each slice registers its files. Companion paths are specified above.

1. **Report contract.** Add `Cli/Verification.fs` and `VerificationReportTests.fs`; register both project files and V codes.
   First red: a mixed unit/fuzz/snapshot/proof report round-trips and renders identical decisions. Risk: v1 compatibility.
2. **Real package bridge.** Add `Cli/TestAdapter.fs`, `tests/elm/compatibility/` and `TestAdapterTests.fs`; extend `Project.fs`.
   First red: unchanged upstream API fixture loads 1.2.1 locally, distinguishes its Test type, rejects missing/mismatched
   dependencies, and retains typed fuzz arguments. Risk: private runner layout and kernel bindings; settle these before runner work.
3. **Isolated unit runner.** Add `Cli/TestWorker.fs`, `Cli/TestSuite.fs`, `TestWorkerTests.fs` and worker dispatch in Program.
   First red: failing leaf, root discovery crash, skip/focus and looping sibling cannot produce a green suite. Risk: eager roots.
4. **Deterministic fuzzing.** Add `Cli/TestFuzz.fs`, companion `DotElm.Fuzz`, and `FuzzTests.fs`; reuse typed Checks input helpers.
   First red: golden traces, dependent filters and type-derived recursive inputs. Risk: preserving actual package generator semantics.
5. **Durable replay and shrinking.** Add `Cli/TestFailures.fs` and `FuzzReplayTests.fs`; extend codecs/worker protocol.
   First red: restart with new seed replays identical tuple first; capped shrinking never claims minimality. Risk: opaque values,
   Float bits, corrupt stores and atomic concurrent writes. Include fixed cases and incompatible schema tests.
6. **Proof connection.** Extend TestAdapter and the generic property-session boundary in `Compiler/Build.fs`; add `FuzzProofTests.fs`.
   First red: restricted-range fuzz proof cannot prove an unrestricted law; unsupported expectations stay Q004. Risk: unsound domains.
7. **Snapshots and explicit approval.** Add `Cli/TestSnapshots.fs`, companion `DotElm.Snapshot`, `SnapshotTests.fs` and approve dispatch.
   First red: missing/changed baseline fails without writes, then selected approval works; stale source/race rejects. Risk: path safety.
8. **CLI/MCP surfaces.** Add Program/Inspect/Mcp dispatches and `VerificationTests.fs`; update checks/inspect/codes guides.
   First red: identical evidence/exits across text, JSON and MCP, including bad requests. Risk: inspect's current exits.
9. **Release integration.** Extend `Cli/ReleaseGate.fs`, Program and `CliOutputTests.fs`; update `docs/checks.md`.
   First red: every policy-table row, stale exceptions and pipe bypass; blocked release preserves output. Risk: TOCTOU.
10. **Existing report migration.** Adapt prove/mutate/inspect through Verification; extend `VerificationReportTests.fs` and their guides.
    First red: v2 CLI/MCP parity and requested v1 output preserve every existing verdict and mutation exit. Risk: client breakage.
11. **Resident reruns.** Add `Cli/VerificationSession.fs`, `VerificationSessionTests.fs`; extend resident protocol and Inspect.
    First red: fresh/resident equivalence for each invalidation category, including superseded work. Risk: hidden dependencies.
12. **Mutation integration.** Extend `Compiler/MutationTesting.fs` with generic execution-evidence callbacks and CLI orchestration.
    First red in `MutationTests.fs`: only a test/snapshot catches a mutant, with no persistent writes. Risk: baseline contamination.

## Rejected alternatives

- Ship the tiny shim as elm-explorations/test: a subset silently misrepresents compatibility.
- Download packages during testing: breaks offline/reproducible execution and expands this task into a package manager.
- Enumerate tests or call methods by reflection: violates the runtime boundary and loses typed replay.
- Save seeds alone or shrink pretty-printed arguments: generator edits change replay, and strings lose type information.
- Call bounded sampling “proved” or silently approve first snapshots: both manufacture confidence without evidence.
- Rerun everything or cache by source interface alone: respectively too slow and unsound for implementation-only edits.

## Open

- Which upstream elm-explorations/test versions beyond baseline 1.2.1 must the first shipped command support?
