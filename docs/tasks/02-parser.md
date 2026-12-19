# 2. Parser

**Needs:** task 1. **Read:** `AGENTS.md`, `docs/language.md` (Accepted).

**Build**

- A syntax tree for Elm 0.19 modules, with a start and end position on every node.
- `parseModule : string -> Result<Module, Error>`, and a printer used by the tests.
- Comments kept where a formatter or documentation tool could find them.
- `port module`, and the `effect module` headers found in `vendor/`.

**Done when**

- Every `.elm` file in `vendor/` parses, tests included.
- For each of those, parse, print and parse again gives the same tree, ignoring positions.
- At least 25 broken programs give a tested error with the right line and column: indentation, unclosed brackets and strings, a
  missing `else`, `=` for `==`, tabs, and a missing `->` among them.
- Nesting 10,000 brackets deep gives an answer or an error, never a crash of the process.

**Not now:** foreign modules, name resolution, operator precedence that needs another module (keep operator chains flat).
