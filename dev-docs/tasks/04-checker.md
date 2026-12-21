# 4. Checker — milestone 3

**Read:** `AGENTS.md`, `docs/plan.md`, `docs/language.md`, `docs/architecture.md`, `docs/checker.md`,
`docs/checker-contract.md`, `docs/checker-tests.md`, `docs/kernel-types.md`. Then the part assigned below.

The checker design is decided in those documents. The exact F# boundary is `checker-contract.md`; do not independently invent
one. If the pinned Elm oracle disproves a language assertion, record its evidence and correct the assertion before building
on it. Do not make Elm accept an invalid test just to fit our design. Every part begins with tests and ends with its own
`mise run check`; no skipped tests, incomplete production stubs or edits to `vendor/`.

## Assignment and merge order

```text
04a contracts + oracle
       ├── 04b resolution ─┐
       └── 04c solver ─────┴── 04d inference
                                  ├── 04e trusted catalog ─┐
                                  └── 04f coverage ────────┴── 04g interfaces + module integration
                                                               └── 04h parser recovery input
                                                                    └── 04i immutable sessions
                                                                         └── 04j service + speed gates
```

Two builders may take **04b/04c**, then **04e/04f**, simultaneously, each in a separate worktree based on the same completed
prerequisites. Neither pair needs its partner's unfinished implementation. Do not start the next wave against work-in-progress
code. Assign one integration owner per merge. Follow the workspace branch/worktree rules; this task does not create branches.

Each part owns the implementation/test files it adds. Shared types, diagnostic formatting and type printing belong to 04a;
changes to those need agreement and a coordinated commit before parallel work continues. Builders add only their own project
compile entries, preserving F# ordering; the integration owner merges those additions explicitly. Never take the other
builder's entire project file. No parallel task changes parser implementation; 04h is a serial recovery-API change after
existing parser fixes. An actual parser defect needs its own failing test and fix, not a compensating checker rule.

04b tests construct dependency interfaces directly. 04c tests solve independently specified, program-derived constraints.
04d uses 04b/04c but fixture contexts, not 04e. 04e tests resolution/inference without the not-yet-merged coverage pass; 04f
uses fixture contexts, not the unfinished catalog. **04g reruns the entire corpus through the complete module checker.**
No part claims the milestone proof early merely because its own stage tests pass.

## Final proof

- Every module in `vendor/*/src` passes resolution, inference and pattern checking with the reviewed catalog; all source bodies
  are checked. Exclude vendored `tests/` from this positive proof, not from parser tests. The stale JSON test gets an explicit
  rejection regression using local test-library interfaces.
- Corpus accepted programs have the exact Elm-0.19.1 schemes; rejected programs have complete, exact text/JSON diagnostic lists,
  with independent errors retained and dependent noise absent.
- Cold and warm answers agree; the compiler service stays running; actual invalidation matches the public interfaces.
- Task 04j's nontrivial generated 100,000-line application meets **100 ms private-edit / 500 ms public-edit** gates.

**Not now:** core lowering, generation, executing kernels, a language server, foreign syntax/ABI, effect interpretation or
milestone 8's code cache. The backend trial remains a separate prerequisite for milestone 4, not this checker.
