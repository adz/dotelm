# 1. Skeleton

**Read:** `AGENTS.md`, `docs/architecture.md` (Stages only).

**Build**

- `src/DotElm.Compiler` (F#), `src/DotElm.Runtime` (C#, no dependencies), `src/DotElm.Cli` (F#, command
  `dotelm`), and `tests/DotElm.Tests`.
- One common test framework from NuGet, with versions pinned centrally and lock files on.
- `mise run check`: build with warnings as errors, then run all tests.
- A test that checks every file listed in `vendor/*/SHA256SUMS`, and fails if a file is missing, changed or not listed
  (`SHA256SUMS` and `SOURCE.txt` are not listed).

**Done when**

- `mise run check` passes from a clean clone.
- Changing one byte in a copy of a vendored file makes the checksum test fail. Show this, then undo it.

**Not now:** any compiler code, or interfaces for later stages.
