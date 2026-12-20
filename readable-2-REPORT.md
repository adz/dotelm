# Readability pass 2
Reference: 138bb62. No push; vendor/ and corpus held/ untouched. /home stays above 1.5 GB free.
Done: ChecksContracts.fs, ChecksSymbolic.fs, ChecksZ3.fs, ChecksTranslate.fs, RulesReview.fs; partial Checks; tools/gate.
RulesReview: pure producer/field analysis, typed touch locations/mutations, named snapshot and background steps;
4 oversized functions -> 0. Signing and wire formats unchanged. Build, 657 tests and byte comparisons pass.
ChecksTranslate: one evaluator owns each question's state; named contract/global/conditional/update/binding/match
steps, typed literals, named work/depth/bit bounds. All functions <=60 (3 oversized -> 0).
Rejected threading path/caches/counters through every case. Five literal tests also pass on 138bb62;
a deliberately broken literal comparison failed its guard. All 657 current tests and both byte comparisons pass.
ChecksZ3: typed sorts/status, term-sharing state, separate algebra/script/query/model steps; all functions <=60.
Validation: solution build, 652 tests, 383 helper and 19 project images identical.
ChecksSymbolic: separate scalar algebra, model decoding and query steps; named integer width/budget text.
Its functions are <=60 lines; solution build, 652 tests and both byte comparisons passed.
ChecksContracts: named predicate/postcondition/safety/entry/call stages, typed call uses, immutable state;
all functions <=60 lines. Checks: named preparation, quick sample/diagram/solver and full sample/proof/replay;
request/input records, typed proof attempts, named bounds. RunCore 795 -> 378 lines; no-op type walk removed.
Bug (separate commit): an empty requires conjunction generated a spurious consistency check, hiding
ensures-only polymorphism. Both CLI regressions failed before/pass after; original same and wrongFirst fixed.
Each compiler refactor: warnings-as-errors solution build, 135 affected tests, 19 byte-identical example/case images.
Expanded comparison: all 652 current test-project tests passed (650 with reference compiler; new CLI bug tests
only on current). 383 emitted/verified/loaded helper images byte-identical to 138bb62. Corrupting one fails.
HTTP tests reuse one free port only under comparison so both compilers receive identical source URLs;
ordinary tests still allocate ports, and every real-server assertion remains unchanged.
Commands: scripts/compare-emitted.py OUTPUT --compare REFERENCE [--cases CASES]; capture REFERENCE
with --cli pointing to a built 138bb62 CLI. Sibling outputs keep generated debug-document paths identical.
scripts/compare-test-emitted.py OUTPUT --reference-compiler BUILT_REFERENCE --dotnet DOTNET;
repeat against that capture with a fresh OUTPUT and --reuse-reference PREVIOUS_OUTPUT.
Coverage: helpers and 19 project builds, not internal prover/replay temporary assemblies.
Syntax tree (F#/C#, locals included): functions >60 lines 108 -> 96; source lines >120 columns 491 -> 476.
ChecksContracts oversized functions 2 -> 0. Checks still has 5 (down from 6).
Gate: SDK F#/C# syntax trees; widths also cover Python/shell/Elm; vendor and build output excluded.
One list: tools/readability-exceptions.json. --tighten only reduces sizes/counts; new/longer/duplicated entries fail.
mise run check includes gate/self-tests; combined check not invoked here. Gate 3.68 s, no downloads.
Oversized-function/line fixture fails, corrected fixture passes. Gate unit self-tests pass.
Middle: whole test project, speed gates and cases ran separately, without overlapping our commands.
Speed medians ms (readable-1 baseline | middle | end):
private edit 10.2 | 8.8 | pending; private error 8.7 | 9.3 | pending;
public edit 373.0 | 337.9 | pending; public errors 322.2 | 309.5 | pending;
typing 23.4 | 25.6 | pending; edit-to-running 45.1 | 46.3 | pending.
Cold process/service ms 2622/1293 | 2576/1301 | pending; memory MB 1532/1167 | 1369/1179 | pending.
Scores: right/missed and median/worst seconds; all wrong/silent counts zero, other categories unchanged.
| Case/mode | Before | Middle | End |
|---|---|---|---|
| contracts quick | 30/2 1.47/2.28 | 30/2 1.50/2.31 | pending |
| contracts full | 32/0 1.86/3.05 | 32/0 1.86/3.01 | pending |
| etna-bst quick | 8/7 1.07/1.12 | 8/7 1.06/1.08 | pending |
| etna-bst full | 15/0 2.43/2.74 | 15/0 2.50/2.75 | pending |
| etna-rbt quick | 0/3 1.06/1.07 | 0/3 1.05/1.07 | pending |
| etna-rbt full | 8/0 2.18/2.23 | 8/0 2.15/2.22 | pending |
| liquid quick | 14/0 0.83/1.18 | 14/0 0.83/1.19 | pending |
| liquid full | 14/0 0.83/2.00 | 14/0 0.82/1.99 | pending |
| own quick | 47/13 1.06/1.42 | 47/13 1.04/1.43 | pending |
| own full | 74/0 2.42/4.29 | 74/0 2.68/4.21 | pending |
Own full median needs a fresh reference run to distinguish noise from regression.
Left: Checks replay construction, RunRules, contract propagation;
Emit, Flat, Lower, Parser, Resolve, Bootstrap, CoreCheck, Incremental, remaining src,
C# client and remaining test-helper readability. No other bugs found; no uncertain names yet.
Artifacts: /tmp/readable-2. End validation pending.
