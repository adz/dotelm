# Elm source debugging

`Emit` embeds portable PDBs in the assemblies it returns. Release and development builds use the same writer, as does
`build/Termacy.Elm.targets`. Copying or loading an assembly preserves its symbols. .NET can resolve surviving stack frames
and source breakpoints through the embedded PDB without a sidecar. `termacy-elm build --out` and the MSBuild targets write whole source paths, since an editor sets a breakpoint by the whole
path; `--short-paths`, which the targets pass when `ContinuousIntegrationBuild` is true, keeps equal sources giving equal bytes
in any folder. Keep the original Elm sources available at the document
paths; checksums describe the UTF-8 source snapshot, not a file reread after an edit.

Executable expressions have sequence points; calls restore their own site after evaluating arguments. Source bindings and
parameters have names, including closure arguments. Synthesised temporaries stay unnamed. Generated facades and closure
entry methods carry their own definition's location, but wrappers for imported code do not copy dependency documents:
those would become stale when an unchanged importer survives an implementation-only edit. Alias initialisers emitted in the
entry image include their source checksum and path in its cache key. Compiler-side reflected bindings are reused only for
unchanged module images: an equal public signature does not establish that a private alias or type still exists. Columns
beyond the symbol API's 16-bit range saturate at its last representable columns; line numbers remain exact.

Assemblies remain optimised. The JIT can inline an Elm function and remove its physical frame. `ElmFault.StackTrace`
therefore prefixes the exact fault site as `Elm source: path:line N (definition)` before the ordinary .NET stack trace.
That prefix is explicitly an origin, not a fabricated stack frame. Real surviving frames use PDB locations, including
callbacks invoked from C# and from the task interpreter. No inlining is disabled and no sequence-point `nop`s are emitted.
Other exception types have only the surviving physical frames, as with optimised C#.

`DebuggingTests` reads the PDBs through `System.Reflection.Metadata`, checks source hashes, executable lines, local/argument
names, deterministic bytes, comment-only edits and warm/cold development equivalence. It also calls emitted functions from
a C# fixture and inspects real stack frames in callbacks. `BoundaryTests` checks task callbacks in release and development
images. `DebuggingTests.Measurements` reports warm 1001-line edits; setting `TERMACY_DEBUG_MEASURE` writes IL fingerprints and
assemblies for comparison outside the timed section. Breakpoints were tried by hand with
netcoredbg: one set by the whole path of an Elm file stops there and shows arguments. Code stays optimised, so stepping can skip
lines and a local that the JIT removed has no value.

## Community compatibility cases

The references are `elm-janitor/core` branch `pr-1137` (which includes Bytes equality and Unicode classification changes), and
`elm-janitor/json` branches `pr-9`, `pr-22` and `pr-32`. The compatibility reference remains the pinned official Elm packages
in `vendor/`, not the patched branches. `node tests/janitor-oracle.mjs` executes those official JavaScript kernels in bounded
VM contexts, without editing them or installing browser objects. The compiled Elm cases live in `PrimitiveTests` and
`PackageTests`.

- **Bytes equality:** official Elm compares DataViews by enumerable properties, so even differing bytes or lengths are equal.
  That answer is silently wrong, so it is not copied: here Bytes are equal when they hold the same bytes.
- **pr-1137:** official backwards string traversal loops forever on a leading isolated low surrogate. The oracle limits
  each probe to 100 ms. .NET consumes that UTF-16 unit once, produces U+FFFD when a Char is needed, and terminates for
  `foldr`, `any` and `all`. This and Bytes equality are the two exceptions to following official behaviour.
- **Non-ASCII classification:** official `Char.isUpper`, `isLower`, `isAlpha` and `isAlphaNum` are ASCII predicates. Preserve
  false for Greek letters; do not adopt the janitor Unicode predicate change. Casing conversions remain Unicode operations.
- **json pr-9/22:** proposed TouchList, HTMLCollection and NodeList decoding concerns browser-only host values. There is no
  DOM collection ABI in this .NET runtime. Preserve ordinary JSON array acceptance and indexed-object rejection; the oracle
  confirms the official helper rejects those proposed extra host types.
- **json pr-22/32:** the repaired list/array comparison is `_Json_equality`, a private virtual-DOM optimisation helper, not
  Elm's `(==)`. No virtual-DOM helper exists here. The oracle preserves the official helper's surprising equality of distinct
  linked alternative lists, while distinguishing map argument arrays. Compiled tests exercise ordered alternatives, empty
  lists, map arguments and failure propagation. They do not claim to expose that browser-private helper as an Elm API.
