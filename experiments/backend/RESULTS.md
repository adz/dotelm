# Backend trial

## Recommendation

**Keep direct IL through `PersistedAssemblyBuilder`.** Warm reload is 23.6× faster for the small module and
22.0× faster for the large one. First-process reload also favours IL. Neither generated backend has a convincing
running-speed advantage: their ranges overlap on every workload, and allocation is essentially equal. Roslyn remains a
credible fallback if maintaining IL verification and metadata becomes too expensive. This trial changes no production stage.

The handwritten reference is not a uniformly faster floor: loop, closure and record-clone shapes can change JIT decisions.
Do not interpret differences from that reference as an IL-versus-C# advantage: both generated paths share the same lowering,
and improvements there would help both. This is one machine with another agent sharing it, not a throughput guarantee.
Small speed differences and large outliers are noisy.

## Repeat

From the worktree root:

```sh
bash experiments/backend/run.sh
```

Requires the pinned .NET SDK, Python 3 and NuGet access on the first restore/tool install. Uses plain PATH `dotnet`, serially,
Release, quiet build output, no compiler server. All work stays outside the solution. Discardable build/tool/assembly output
is removed at the end. The CSV observations, generated Elm fixtures, verifier output and machine information remain in
`experiments/backend/results/`. `report.py` renders this report from those files.

## Machine and method

- CPU: Intel(R) Core(TM) i5-10310U CPU @ 1.70GHz; architecture x86_64.
- SDK: 10.0.402; Roslyn is the compiler shipped in that SDK; ILVerify 10.0.0.
- Runtime and wrapper-visible limits:

```text
.NET 10.0.13
Fedora Linux 44 (Workstation Edition)
processors=8
serverGC=False
GC available bytes=5637144576
tiered=0
```

The PATH wrapper serialises .NET against the other agent and limits memory. Other machine activity, CPU frequency and GC
remain uncontrolled. No parallel benchmark workers. Both generators run in **one process**, reversing order on alternate
runs. Two complete pipeline warmups per module precede 20 timed reloads per backend/size. Each cold cell has **20 separate new
processes**, with that generator used first; order alternates. Cold times exclude OS process startup and hand-building core.

Every timing below is **median [minimum–maximum]**, 20 observations. Reload starts at the already-built typed core, includes
shared closure conversion/normalisation, generation, serialization, collectible load, delegate binding, JIT and the first
`runArithmetic` call returning. Its million-iteration work is included equally (about 1–2 ms); this is not just emit time.
File writing, verification, correctness checks and collection are outside the reload stopwatch. There is no generator cache
or Roslyn incremental compilation. Both emitters reference only corelib; Roslyn's metadata reference is cached after its first
use, as in a resident compiler. It does not scan/load the full platform reference set.

`DOTNET_TieredCompilation=0` requests optimised JIT code immediately. First-call samples include JIT but exclude loading;
steady samples follow three warm calls. This avoids timing an unknown tier-promotion point; it does **not** evaluate tiered PGO.
First calls load fresh collectible assemblies, rotate workload order, and include handwritten C# in fresh assemblies too.
Steady IL/Roslyn order alternates; the handwritten reference follows each pair. A full collection precedes each sample outside
timing; allocations/collections caused by the program remain inside. Memory counts current-thread managed allocation, not JIT
native memory or peak RSS. The sampler returns a struct tuple and its empty-call calibration asserts zero allocated bytes.
All workloads are single-threaded.

## Reload

| Elm lines | Warm IL ms | Warm Roslyn ms | First-process IL ms | First-process Roslyn ms |
|---|---|---|---|---|
| 1007 | 6.29 [5.67–8.72] | 148.55 [143.81–157.08] | 173.60 [170.58–196.20] | 854.14 [845.83–919.17] |
| 10007 | 46.05 [43.11–48.77] | 1012.17 [1004.93–1050.54] | 243.49 [238.02–251.08] | 1760.47 [1734.40–1910.09] |

Fixtures contain 1,007 and 10,007 lines of valid Elm-shaped declarations (generic list/tree types, generic identity functions,
capturing lambdas, record updates, cases with data). `Programs.fixture` constructs matching core directly, without parsing or
checking. Each module also carries the same fixed workload/helper functions; this constant support overhead is included in
both timings. All methods are emitted, including unreachable fixture functions; no dead-code elimination. Source line count
is a sizing proxy, not a claim to have compiled vendored Elm or run an Elm front end.

## Optimised running speed

| Program | IL ms | Roslyn ms | Handwritten C# ms |
|---|---|---|---|
| List (1,000,000) | 316.54 [306.66–343.41] | 316.77 [307.59–331.01] | 279.95 [273.04–284.36] |
| AVL dictionary (100,000) | 66.26 [63.72–68.22] | 66.25 [64.44–69.90] | — |
| Messages (1,000,000) | 20.75 [19.38–22.55] | 20.67 [19.13–22.29] | 19.71 [18.50–20.94] |
| Arithmetic (1,000,000) | 1.29 [1.21–1.39] | 1.24 [1.19–1.48] | 2.20 [2.11–2.66] |

## First call immediately after loading

| Program | IL ms | Roslyn ms | Handwritten C# ms |
|---|---|---|---|
| List (1,000,000) | 317.63 [308.32–338.41] | 314.44 [307.13–358.36] | 322.43 [299.60–348.49] |
| AVL dictionary (100,000) | 68.59 [67.07–88.19] | 70.36 [66.85–107.94] | — |
| Messages (1,000,000) | 21.92 [20.06–25.83] | 22.42 [20.44–28.35] | 20.72 [19.95–24.85] |
| Arithmetic (1,000,000) | 1.64 [1.50–2.01] | 1.57 [1.46–2.10] | 1.96 [1.85–2.44] |

## Allocation per optimised call

| Program | IL bytes | Roslyn bytes | Handwritten C# bytes |
|---|---|---|---|
| List (1,000,000) | 160001024 [160001024–160001056] | 160001024 [160001024–160001056] | 160000920 [160000920–160000944] |
| AVL dictionary (100,000) | 104658120 [104658120–104658120] | 104658120 [104658120–104658120] | — |
| Messages (1,000,000) | 144000112 [144000112–144000112] | 144000112 [144000112–144000112] | 144000112 [144000112–144000112] |
| Arithmetic (1,000,000) | 0 [0–0] | 0 [0–0] | 0 [0–0] |

The list builds persistent generic nodes, maps through a captured partial application, filters with a captured threshold, and
folds through a function value. Map and filter use tail-recursive accumulator/reverse loops (not stack recursion). The tree is
a persistent integer-key, generic-value AVL dictionary: ascending inserts, then all lookups; allocation includes path copying
and balancing.
Messages allocate a two-field custom-type representation and a fresh 12-field immutable record; all 15 tags execute. The
handwritten C# uses equivalent persistent-list algorithms, record `with` updates, and checked loop arithmetic, not arrays,
LINQ, mutable field updates or unchecked shortcuts. Its closure/delegate and record-clone choices are idiomatic C# rather than
forced to match every generated instruction. No handwritten tree reference was required.

## Correctness and verification

Both backends assert these independent expected answers before accepting measurements:

- List: **375,006,750,021** (sum of integers 500,000 through 1,000,006).
- Dictionary: **14,999,850,000**; all 100,000 entries checked for ordering/value, AVL height **17**, balance and stored heights;
  boundary/missing-key lookups checked separately.
- Messages: **1,000,000**; each tag additionally checked field-by-field with a nonzero payload and distinguishable initial fields.
- Arithmetic: **503,993,435**, compared with a host-computed sum.
- Addition, subtraction and multiplication throw `OverflowException` at their respective boundaries; ordinary cases succeed.
- A generic closure captures a Boolean and is applied at a different Boolean value, checking actual generic closure emission.
- Invalid/default case tags include negative, out-of-range and 2^32 (no truncation aliasing). Deep self calls complete as loops.

**3 distinct IL byte sequences pass ILVerify with no exclusions or suppressed errors.** Every emission path saves IL
by SHA-256 content hash outside timing, including fresh-process, warmup, timed and unloading runs. Identical repeated assemblies
need verification only once. Referenced runtime assemblies and `System.Private.CoreLib` are passed explicitly. The raw verifier
report is retained. Both generators are also tested for byte-for-byte deterministic output. The IL emitter canonicalises the
random MVID and PE timestamp chosen by `PersistedAssemblyBuilder`; it changes no instructions.

## Unloading

200 complete small-module reloads **per backend**, alternating in the same process; collection every ten pairs and after the
last pair. **IL: 0/200 contexts alive; Roslyn: 0/200 alive**, asserted via weak references from a non-inlined unload boundary.
No assembly, delegate or reflected type is retained by the host. The shared managed heap before/after is
**42,315,696 / 42,508,360 bytes**; process private memory is
**208,347,136 / 227,856,384 bytes**. These are combined process snapshots, not per-backend
attribution. Runtime/native allocator caches can retain committed pages after successful assembly collection; weak-context
collection is the unloading criterion, not an assertion that RSS returns to its starting value.

## Implementation cost and limits

| File | Lines (including blanks/comments) |
|---|---|
| Core.fs | 59 |
| Programs.fs | 168 |
| Lower.fs | 122 |
| IL.fs | 164 |
| CSharp.fs | 85 |
| Harness.fs | 237 |
| reference/Programs.cs | 87 |

Shared lowering does lexical capture discovery, closure conversion, explicit partial application, generic substitution,
record copying, expression-to-statement normalisation and simultaneous argument replacement for self-tail loops. Both
generators read that same lowered typed core; neither embeds workload-specific templates or interprets core at runtime.
Custom types use immutable sealed generic classes with a tag and payload fields; matching becomes a switch. The trial uses
nominal records rather than attempting Elm row inference. Reflection is confined to generation and the measurement/test
host; emitted programs use direct methods, fields and delegates, with no reflection runtime library.

- **IL awkwardness:** constructed generic field/constructor/method references require `TypeBuilder.Get*` rather than ordinary
  reflection; generic delegate constructors and capture environments need careful owner substitution. Branch targets, stacks,
  64-bit tag bounds and checked opcodes are manual obligations. Persisting and reproducible metadata add work. ILVerify is
  essential, not optional. The emitter is materially larger than the C# renderer.
- **C# awkwardness:** expression-oriented core needs statement lifting too; C# alone does not guarantee self-tail elimination.
  Explicit loops and argument temporaries are still necessary. Reference setup and Roslyn diagnostics add plumbing; Roslyn
  parses/binds/optimises generated text even though core is already typed, dominating reload time. Source output is easier to
  inspect and Roslyn catches malformed code before the JIT.
- **Equal/common:** identical representation, generic specialisation policy, closures, record layout and loop strategy;
  essentially identical managed allocation, overlapping generated-code speed ranges, successful collectible unloading.
- **Not established:** whole-compiler performance, Elm type checking, effects/FFI, cross-module linking, Native AOT or
  WebAssembly, non-self tail recursion, extensible records, large real-package mixes, or PGO-enabled performance. This is a
  deliberately small design trial, not production core or backend code to move into the compiler unchanged.
