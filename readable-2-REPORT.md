# Readability pass 2

Reference: 138bb62. No push; vendor/ and corpus held/ untouched.
Done: ensures-only polymorphism diagnostic fix (ChecksContracts.fs, CLI regression tests).
ChecksContracts.fs: named predicate/postcondition/safety/entry/call stages; typed call uses;
immutable preparation state; named proof-local range. Every function is at most 60 lines.
Validation after refactor: solution build, 135 affected tests, 19 identical assembly images.
Checks.fs (partial): named property preparation, quick sampling/diagram/solver scheduling,
full sampling/proof/replay steps; ProofInputs/PropertyPreparation/ProofRequest records;
typed proof attempts; search/work/replay limits named once. RunCore 795 -> 378 lines.
Removed a type traversal that had no effects. Scheduling, bounds and diagnostics retained.
Validation: solution build, 135 affected tests, 19 identical assembly images.
Cause: empty requires conjunction generated an unnecessary satisfiability obligation;
unsupported polymorphic input generation then hid the actual postcondition limitation.
Both CLI regression cases failed before the fix and pass after it. Original
prove-attacks3-poly same and prove-attacks3 wrongFirst now name only the actual limitation.
Validation: warnings-as-errors solution build; 37 affected tests passed;
19 example/case assemblies byte-for-byte identical to the reference compiler.
Comparison command: scripts/compare-emitted.py OUTPUT --compare REFERENCE [--cases CASES].
Capture REFERENCE with --cli pointing to a built 138bb62 CLI; use sibling output directories
so generated source paths (embedded in debug information) stay identical.
Syntax-tree measurement (F#/C#, including locals): functions over 60 lines 108 -> 105;
source lines over 120 columns 491 -> 478. ChecksContracts: 2 -> 0 oversized functions.
Gate: tools/Readability uses SDK F# and C# syntax trees; checks local functions too.
Line widths cover F#, C#, Python, shell and Elm outside vendor/build outputs.
One exception list, tools/readability-exceptions.json; --tighten can only reduce budgets
and occurrence counts. New/longer/duplicated exceptions fail. No packages downloaded.
mise run check includes the gate and self-tests (not invoked as a combined command here).
Measured gate 3.68 s. Oversized-function/line fixture failed; corrected fixture passed.
Speed / cases: baseline is readable-1 report; fresh middle/end measurements pending.
Left: Checks replay construction, RunRules and contract propagation; ChecksSymbolic,
ChecksZ3, ChecksTranslate,
RulesReview, Emit, Flat, Lower, Parser, Resolve, Bootstrap,
CoreCheck, Incremental, remaining src, C# client, test helpers.
Bugs found: empty-requires consistency obligation above. Uncertain names: none yet.
Temporary validation artifacts: /tmp/readable-2. /home remains above 1.5 GB free.
