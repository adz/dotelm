# 2. Parser

**Needs:** task 1. **Read:** `AGENTS.md`, `docs/language.md` (Accepted).

**Build**

- A **typed** syntax tree for Elm 0.19 modules: F# unions and records with a case for each kind of declaration, expression,
  pattern and type, and a start and end position on every node. Later stages match on it exhaustively, so there are no generic
  nodes, and no kinds held as strings.
- `parseModule : string -> Result<Module, Error list>`. After an error, carry on at the next top-level declaration, so one run
  reports every independent error. One mistake must not cause a string of false ones.
- A printer for the tests. It writes Elm from the typed tree alone, never from saved source text or tokens, so anything the
  parser dropped or misread shows up as a difference.
- Comments kept where a formatter or documentation tool could find them.
- `port module`, and the `effect module` headers found in `vendor/`.

**Done when**

- Every `.elm` file in `vendor/` parses, tests included.
- For each of those, parse, print and parse again gives the same tree, ignoring positions.
- Tests check the tree itself for each construct: nested `let`, `case` and `if`, lambdas, operator chains, record update and
  access, every pattern and type form, and application binding tighter than operators.
- Three broken declarations between good ones give exactly three errors.
- At least 25 broken programs give a tested error with the right line and column: indentation, unclosed brackets and strings, a
  missing `else`, `=` for `==`, tabs, and a missing `->` among them.
- Nesting 10,000 brackets deep gives an answer or an error, never a crash of the process.

**Not now:** foreign modules, name resolution, operator precedence that needs another module (keep operator chains flat).
