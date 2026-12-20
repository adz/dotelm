# Readability pass 2
Reference: 138bb62. No push; vendor/ and corpus held/ untouched.
STOPPED: /home fell to 1,450,979,328 bytes free, below the 1.5 GB threshold, after the final speed build.
Done: ChecksContracts.fs, ChecksSymbolic.fs, ChecksZ3.fs, ChecksTranslate.fs, RulesReview.fs; partial Checks.fs; tools/gate.
Contracts: named predicate/postcondition/safety/entry/call stages, typed call uses, immutable preparation state.
Symbolic/Z3: separate algebra, script/query and model decoding; typed solver sorts/status and named bounds.
Translate: per-question evaluator owns state; named contract/global/conditional/update/binding/match steps,
typed literals and named limits. Rejected threading path/caches/counters through every case.
Review: pure producer/field analysis, typed touch locations/mutations, named snapshot/background stages.
Every function in those five files is <=60 lines. Signing and review wire formats are unchanged.
Checks (partial): named preparation, quick sample/diagram/solver, full sample/proof/replay; request/input records,
typed attempts and named bounds. RunCore 795 -> 378 lines; removed a type walk with no effects.
Bug (own commit): an empty requires conjunction generated a spurious consistency check, hiding ensures-only
polymorphism. Both CLI regressions failed before/pass after; original same and wrongFirst now explain only the limitation.
Five literal tests pass on the reference too; deliberately breaking distinct-literal equality fails its guard.
Validation per refactor: solution build, affected tests, byte comparison. Later files each ran all current tests.
Final: warnings-as-errors solution build passed; all 676 solution tests passed (657 in the main test project).
Formatting passed. Gate/self-tests passed after the last code change. Final speed build passed; final gates NOT RUN.
Middle: whole test project, speed gates and cases ran separately, without overlapping our commands.
Comparisons: 383 emitted/verified/loaded helper images and 19 example/case images byte-identical to 138bb62.
Corrupting an image fails comparison. HTTP comparison runs reuse one free port for identical Elm source URLs;
ordinary tests allocate ports, and all real-server assertions remain unchanged.
Commands: scripts/compare-emitted.py OUTPUT --compare REFERENCE [--cases CASES]; capture REFERENCE
with --cli pointing to a built 138bb62 CLI. Sibling outputs keep generated debug-document paths identical.
scripts/compare-test-emitted.py OUTPUT --reference-compiler BUILT_REFERENCE --dotnet DOTNET;
repeat against that capture with a fresh OUTPUT and --reuse-reference PREVIOUS_OUTPUT.
Coverage: helper images and 19 project builds, not internal prover/replay temporary assemblies.
Syntax tree (F#/C#, locals included): functions >60 lines 108 -> 96; lines >120 columns 491 -> 476.
ChecksContracts/Symbolic/Z3/Translate/Review oversized functions 2/1/1/3/4 -> 0; Checks 6 -> 5.
Gate: SDK F#/C# syntax trees; widths also cover Python/shell/Elm; vendor and build outputs excluded.
One list: tools/readability-exceptions.json. --tighten only reduces sizes/counts; new/longer/duplicated entries fail.
mise run check includes gate/self-tests; combined check not invoked here. Gate 3.68 s, no downloads.
Oversized-function/line fixture fails, corrected fixture passes. Gate self-tests pass.
Speed medians ms (readable-1 baseline | middle; final gates blocked by disk threshold):
private edit 10.2 | 8.8; private error 8.7 | 9.3; public edit 373.0 | 337.9;
public errors 322.2 | 309.5; typing 23.4 | 25.6; edit-to-running 45.1 | 46.3.
Cold process/service ms 2622/1293 | 2576/1301; memory MB 1532/1167 | 1369/1179.
Scores: right/missed and median/worst seconds; all wrong/silent counts zero, other categories unchanged.
| Case/mode | Before | Middle | End |
|---|---|---|---|
| contracts quick | 30/2 1.47/2.28 | 30/2 1.50/2.31 | 30/2 1.48/2.30 |
| contracts full | 32/0 1.86/3.05 | 32/0 1.86/3.01 | 32/0 1.86/2.87 |
| etna-bst quick | 8/7 1.07/1.12 | 8/7 1.06/1.08 | 8/7 1.05/1.16 |
| etna-bst full | 15/0 2.43/2.74 | 15/0 2.50/2.75 | 15/0 2.46/2.75 |
| etna-rbt quick | 0/3 1.06/1.07 | 0/3 1.05/1.07 | 0/3 1.04/1.08 |
| etna-rbt full | 8/0 2.18/2.23 | 8/0 2.15/2.22 | 8/0 2.17/2.20 |
| liquid quick | 14/0 0.83/1.18 | 14/0 0.83/1.19 | 14/0 0.82/1.18 |
| liquid full | 14/0 0.83/2.00 | 14/0 0.82/1.99 | 14/0 0.81/1.99 |
| own quick | 47/13 1.06/1.42 | 47/13 1.04/1.43 | 47/13 1.04/1.58 |
| own full | 74/0 2.42/4.29 | 74/0 2.68/4.21 | 74/0 2.41/4.17 |
Fresh reference own full: 74/0 2.46/4.46; end 2.41/4.17, so the middle median increase did not persist.
Left: Checks replay construction, RunRules, contract propagation; Emit, Flat, Lower, Parser, Resolve, Bootstrap,
CoreCheck, Incremental, remaining src, C# client and remaining test-helper readability; final speed-gate execution.
No other bugs found; no uncertain names. Artifacts: /tmp/readable-2.
