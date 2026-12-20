# Readability pass 2

Reference: 138bb62. No push; vendor/ and corpus held/ untouched.
Done: ensures-only polymorphism diagnostic fix (ChecksContracts.fs, CLI regression tests).
Cause: empty requires conjunction generated an unnecessary satisfiability obligation;
unsupported polymorphic input generation then hid the actual postcondition limitation.
Both CLI regression cases failed before the fix and pass after it. Original
prove-attacks3-poly same and prove-attacks3 wrongFirst now name only the actual limitation.
Validation: warnings-as-errors solution build; 37 affected tests passed;
19 example/case assemblies byte-for-byte identical to the reference compiler.
Comparison command: scripts/compare-emitted.py OUTPUT --compare REFERENCE [--cases CASES].
Capture REFERENCE with --cli pointing to a built 138bb62 CLI; use sibling output directories
so generated source paths (embedded in debug information) stay identical.
Functions over 60 lines: measurement pending (syntax-tree gate next).
Speed / cases: baseline is readable-1 report; fresh middle/end measurements pending.
Left: readability pass over Checks, ChecksSymbolic, ChecksZ3, ChecksTranslate,
ChecksContracts, RulesReview, Emit, Flat, Lower, Parser, Resolve, Bootstrap,
CoreCheck, Incremental, remaining src, C# client, test helpers; 60/120-line gate.
Bugs found: empty-requires consistency obligation above. Uncertain names: none yet.
Temporary validation artifacts: /tmp/readable-2. /home remains above 1.5 GB free.
