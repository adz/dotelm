# 4h. Retain intact declarations after parse errors

**Needs:** 04g and the completed parser fixes; do not overlap work on parser implementation. **Own:** the parser's partial-report
entry, recovery/checker integration tests. **Read:** task 04; parser contract in `checker-contract.md`; Independent errors in
`checker.md`; existing parser recovery/error tests. Do not change the accepted syntax or existing error messages.

**Entry:** `Parser.parsePartial : string -> ParseReport`, exactly as contracted. `Parser.parseModule` remains the existing
`Result<Module, Error list>` wrapper: any parse error still returns `Error`, never a misleading successful partial tree.

- Refactor the existing parse/recovery implementation to retain successfully parsed top-level declarations/imports and header.
  Omit a damaged declaration as before; return damage metadata alongside it. Reuse the parser's actual head/binders if parsed,
  not a second regexp lexer. Uncertain names/import scopes are explicit, never guessed. Header failure may block the module.
- Convert original parser errors once to P001 checker diagnostics, preserving exact expected/found/hint/ranges. Populate the
  module context's problems and damage roots. Resolve proven damaged names to poison; an uncertain lookup cannot justify a
  speculative unknown-name/type error. Intact local declarations still resolve/infer/check patterns independently.
- `Checker` cannot publish an interface for any damaged module. Its importers receive a blocked surface (or no surface when
  uncertain), not exports from the surviving subset. Do not invent a type-checkable AST for a broken expression or let body.
- This is top-level declaration recovery, not a new error-tolerant expression language. Within an omitted declaration the
  parser's one root error is the available evidence; claims about other intended expressions would be guesses.

**Tests first / done**

- All parser round-trip, accepted syntax and exact rejection tests remain unchanged and pass through `parseModule`.
  For a valid identity module, `parsePartial.Tree` equals that tree; complete checker scheme remains `a -> a`.
- `broken = @`, `use = broken True`, `bad : Int`, `bad = True` (ordinary multiline module): exactly P001 at the lexer error
  and T001 at the last True, no R001 at `use`. P001 fields are `Elm token` / `'@'` / `Remove the unexpected character.`;
  preserve its existing zero-width lexer range. T001 is the corpus's Int/Bool golden with the new exact source range.
- Three damaged declarations between valid ones produce the same three parser roots plus an independently wrong intact
  annotation's T001. Accepted intact declarations have their exact expected schemes in the candidate, but no public success.
- Damaged type/import heads, destructuring heads, known and unknown binder sets, header failure and malformed exposing lists
  do not create false follow-on lookup, arity or coverage diagnostics. A wholly independent local mismatch still reports.
- Combined diagnostics and surviving typed definitions repeat deterministically; no source replay/heuristic repair, weakened
  parser test or vendor edit. `mise run check` passes before the session task uses this entry point.
