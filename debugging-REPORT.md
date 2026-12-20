# Debugging report

Implemented deterministic embedded portable PDBs for release, development and MSBuild images.
Core sites provide executable sequence points; bindings provide local/argument names.
Documents carry snapshot SHA-256 checksums; overlong columns saturate without losing line numbers.
Private edits refresh entry-alias symbols and compiler bindings without rebuilding unchanged importers.
Optimised-away Elm frames retain an explicitly labelled origin in ElmFault traces.
Rejected sidecar/API plumbing, sequence-point nops and disabling inlining.

Verification:
- Release solution build: zero warnings/errors, warnings treated as errors.
- Entire Termacy.Elm.Tests project: 493 passed, zero failed/skipped.
- PDB read-back checks documents, checksums, lines, locals, arguments and deterministic output.
- Real C# caller, Elm callback and task traces tested; release and development variants pass.
- Comment edits, alias edits, long expressions and seeded warm/cold image comparisons pass.
- Guards were broken deliberately: absent symbols, stale hashes, incorrect literals,
  Bytes equality, backwards folding, Unicode classification and JSON alternatives all failed tests.
- C# MSBuild example: three tests passed; its release image has 282 sequence points
  and seven independently verified document checksums.
- No interactive debugger was tried; breakpoint metadata is verified, UI binding is not.

Performance:
- Isolated 1001-line edit, 12 warm samples: median 49.447 ms without emission symbols,
  55.163 ms with them (+5.716 ms, 11.6%); ranges overlap substantially on this shared machine.
- All six compared images, including release, have identical executable IL; optimisation flags unchanged.
- Dedicated 100,000-line speed suite passed unchanged limits: private 9.5 ms, private error 9.7,
  public 492.1/500 ms, public errors 432.0/500, typing 26.3/100, edit-to-running 48.6/100.
- Service memory: 1072 MB then 1289 MB after 200 further edits, within its growth limit.

Compatibility:
- node tests/janitor-oracle.mjs passes against the pinned official kernels, with bounded loop probes.
- Preserve official Bytes equality (even differing content/length) and ASCII classification.
- Isolated low-surrogate foldr/any/all terminate instead of preserving the official endless loop.
- json pr-9/22 browser collections and pr-22/32 private virtual-DOM equality are distinguished
  from the supported JSON/Elm APIs; oracle and compiled cases cover their relevant boundaries.
- docs/core.md and docs/debugging.md state these choices and optimised-trace limitations.

No vendor edits, pushes, weakened tests/limits or remaining processes started by this job.
