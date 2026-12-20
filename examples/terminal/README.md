# Streaming diagnostics, in Elm

`app/src/Main.elm` turns version-1 compiler JSON into `path:line:column: code: expected …; found …` lines.
By default it reads one JSON document per input line, producing output before asking for the next line.
`--whole` accepts a finite, possibly pretty-printed document. Invalid JSON exits 1 (and streaming continues);
unknown arguments exit 2. Compiler diagnostics themselves do not change the exit code.

`library` is an ordinary Elm/.NET package, not compiler functionality. `Terminal` describes arguments,
line input (`Nothing` at EOF), whole input, and writes to either output as `Task String …` values.
`Terminal.command` turns `Task String Int` into a runnable command whose result is the exit code.
I/O failures exit 1; a closed output pipe exits quietly with 0, without draining input.
`ITerminal` separates the work from the world; `SimulatedTerminal` records output, errors, and read counts.
`SystemTerminal` uses UTF-8 streams and flushes every write. It bypasses `Console.Out`, which silently
ignores broken pipes. Input memory is bounded by the current line/document, not the entire stream.
`readAll` is deliberately opt-in and cannot finish on an endless input.

## Build and run

From the repository root, with a .NET 10 SDK, Python 3, and the Native AOT prerequisites (clang and zlib headers):

```sh
dotnet build src/Termacy.Elm.Cli -c Release
dotnet publish examples/terminal/host -c Release -o /tmp/terminal-jit
dotnet publish examples/terminal/host -c Release -r linux-x64 -p:PublishAot=true \
  -p:RuntimeFrameworkVersion=10.0.15 -p:RestoreLockedMode=false -o /tmp/terminal-aot
python3 examples/terminal/verify.py /tmp/terminal-jit/elm-diagnostics /tmp/terminal-aot/elm-diagnostics
python3 examples/terminal/measure.py /tmp/terminal-jit/elm-diagnostics /tmp/terminal-aot/elm-diagnostics
dotnet test examples/terminal/tests
```

The pinned native runtime is patched: this repository's SDK defaults to 10.0.13, whose AOT package
has advisory GHSA-p3jp-9v83-76w9. Do not disable auditing. RID/native restores change lock-file graphs;
`RestoreLockedMode=false` allows that restore. Restore the ordinary solution afterwards with
`dotnet restore -p:RestoreLockedMode=false`; do not commit platform-specific lock-file changes.
For a self-contained JIT comparison use the same RID/runtime with `--self-contained true` instead of
`PublishAot`. Measurements exclude symbol files, use 21 warm-cache process runs after three warmups,
and include decoding, one output line, and exit, not just OS process creation.
A framework-dependent deployment excludes the installed .NET runtime; a self-contained comparison does not.

Linux x64 reference measurement (warm cache, shared machine; timings are observations, not limits):

| Release deployment | Median start/work/exit | Payload, no symbols |
| --- | ---: | ---: |
| Framework-dependent JIT, installed runtime 10.0.13 | 76.02 ms | 306,723 bytes |
| Self-contained JIT, runtime 10.0.15 | 67.85 ms | 82,886,643 bytes |
| Native AOT, runtime 10.0.15 | 3.88 ms | 2,344,928 bytes |

The same-runtime native comparison is about 17.5× faster to complete this tiny command and 35× smaller.
These figures do not predict sustained throughput or cold-disk startup.

The host imports `build/Termacy.Elm.targets`, sets `ElmMain`, and directly constructs the generated `Image`.
Native publishing consumes the compiled Elm assembly; neither the compiler nor a loader ships in the result.
In managed builds only, the host's build-only project reference builds the compiler first; build it explicitly
before native/self-contained publishing. Where commands must use a dotnet wrapper, also pass
`-p:ElmDotnet=/absolute/path/to/wrapper` so the target's nested compiler invocation uses it.

For example, feed the real compiler's JSON output (one complete document, not JSON fragments) to the command:

```sh
dotnet src/Termacy.Elm.Cli/bin/Release/net10.0/termacy-elm.dll check --fresh --project examples/terminal/app --format json \
  --library examples/terminal/library --assembly examples/terminal/library/bin/Release/net10.0/Example.Terminal.dll \
  | /tmp/terminal-aot/elm-diagnostics
```

## AOT boundary

This linked command needs no run-time IL generation or reflection-based discovery. `Host.Load(Stream)`
cannot work with Native AOT: it loads new IL after linking. Its annotations report that boundary to callers;
use `new Image()` instead. Compiler, editor, and hot-reload APIs also require a managed host, not a native one.
Elm faults keep their explicit source location; extra call names use diagnostic stack information rather than
reflection metadata. Inlining can remove frames, and removing native stack-trace support removes extra names.
The real-process pipe tests use POSIX `select`; the native executable and Windows standard-handle adapter
are not cross-platform-tested here. Nothing here establishes AOT compatibility of every foreign library.
