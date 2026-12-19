# 4a. Contracts and independent fixtures

**Needs:** parser. **Read:** task 04 and its named documents. **Own:** `CheckingTypes.fs`, `TypeText.fs`, `Diagnostics.fs`,
parser report data types (no parser implementation), fixture marker/oracle tooling and their tests. This is the serial prerequisite for both builders.

- Implement the shared records/unions in `checker-contract.md`, plus `TypeText.scheme`, `TypeText.mono`, `Diagnostics.text`
  and `Diagnostics.json` with those exact signatures. Do not add placeholder implementations for later stages.
- Keep scheme-scoped variables distinct from typed-module variables. Canonical display uses constraints, open rows and
  qualified nominal identities, never mutable cells or allocation IDs. Related locations retain their optional origin key.
- Build the marker fixture reader and pin/reproduce the official Elm 0.19.1 oracle observations described in corpus A.
  Validate the corpus's language assertions, especially import precedence/default replacement, record-alias constructors,
  annotated recursion, constrained prefixes and type-changing updates. Store reference verdicts/types independently.
  A reference disagreement is a defect in the design to correct with evidence, not permission to derive expected output
  from Termacy. Tests run offline from checked-in oracle fixtures; fetching/setup is a separate explicit command.
- Give the test assembly friend access to internal checker components; the CLI uses only public session/catalog/rendering APIs.
- Freeze shared signatures before parallel work. The implementation file compiles actual data types and renderers only;
  the later entry-point signatures remain contracts in docs until their implementations exist.

**Tests first / done**

- Corpus A: `bad : Int; bad = True` is rejected by Elm and has the complete specified diagnostic JSON/text when supplied to
  our renderer. Its `1` counterpart accepts with `Int`; identity has `a -> a`; `1` has `number`; `1e0` has `Float`.
- Exact renderings of nested arrows, nominal applications, closed/open rows, two constrained variables of the same class,
  row-variable reuse and aliases already expanded to records. Alpha-equivalent schemes print identically; differently
  constrained schemes do not. Rendering an input must not mutate it.
- Exact range/escaping/ordering/related-origin goldens, Unicode columns versus UTF-16 offsets, empty diagnostics and duplicate
  root-ID deduplication. Do not reconstruct expected offsets with the compiler's lexer.
- A small contract-construction test instantiates resolved and typed nodes and quantifier/instantiation tables; an exhausted
  pattern match on each union makes missing cases visible at build time. `mise run check` passes without fake later stages.
