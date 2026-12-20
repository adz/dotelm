# Elm source debugging

`Emit` embeds portable PDBs in the assemblies it returns. Release and development builds use the same writer, as does
`build/Termacy.Elm.targets`. Copying or loading an assembly preserves its symbols. .NET can resolve surviving stack frames
and source breakpoints through the embedded PDB without a sidecar. Keep the original Elm sources available at the document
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
assemblies for comparison outside the timed section. No interactive debugger has been tried; breakpoint binding is supported
by the document/sequence-point metadata, not yet demonstrated in a debugger UI.

