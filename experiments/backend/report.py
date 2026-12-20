#!/usr/bin/env python3
"""Render retained observations, not a second benchmark implementation."""

import csv
import platform
import statistics
from collections import defaultdict
from pathlib import Path

root = Path(__file__).resolve().parent
results = root / "results"
rows = []
for name in ("cold.csv", "samples.csv"):
    with (results / name).open() as f:
        rows.extend(csv.DictReader(f))
groups = defaultdict(list)
for row in rows:
    groups[row["kind"], row["backend"], row["program"]].append(row)
assert all(len(group) == 20 for group in groups.values())


def numbers(kind, backend, program, column="ms", scale=1):
    return [float(row[column]) / scale for row in groups[kind, backend, program]]


def cell(values, decimals=2):
    return f"{statistics.median(values):.{decimals}f} [{min(values):.{decimals}f}–{max(values):.{decimals}f}]"


def table(headers, rows):
    return "\n".join(
        [
            "| " + " | ".join(headers) + " |",
            "|" + "|".join("---" for _ in headers) + "|",
        ]
        + ["| " + " | ".join(row) + " |" for row in rows]
    )


sizes = sorted({p for k, b, p in groups if k == "reload"}, key=int)
reload_table = table(
    [
        "Elm lines",
        "Warm IL ms",
        "Warm Roslyn ms",
        "First-process IL ms",
        "First-process Roslyn ms",
    ],
    [
        [size]
        + [
            cell(numbers(k, b, size))
            for k, b in [
                ("reload", "IL"),
                ("reload", "CSharp"),
                ("cold", "IL"),
                ("cold", "CSharp"),
            ]
        ]
        for size in sizes
    ],
)
labels = {
    "runList": "List (1,000,000)",
    "runTree": "AVL dictionary (100,000)",
    "runUpdate": "Messages (1,000,000)",
    "runArithmetic": "Arithmetic (1,000,000)",
}


def program_table(kind):
    return table(
        ["Program", "IL ms", "Roslyn ms", "Handwritten C# ms"],
        [
            [label]
            + [
                cell(numbers(kind, b, name)) if (kind, b, name) in groups else "—"
                for b in ("IL", "CSharp", "HandCSharp")
            ]
            for name, label in labels.items()
        ],
    )


allocation_table = table(
    ["Program", "IL bytes", "Roslyn bytes", "Handwritten C# bytes"],
    [
        [label]
        + [
            cell(numbers("steady", b, name, "bytes"), 0)
            if ("steady", b, name) in groups
            else "—"
            for b in ("IL", "CSharp", "HandCSharp")
        ]
        for name, label in labels.items()
    ],
)
with (results / "unloading.csv").open() as f:
    unloading = list(csv.DictReader(f))
assert all(int(r["alive"]) == 0 and int(r["reloads"]) == 200 for r in unloading)
u = unloading[0]
verification = (results / "ilverify.txt").read_text()
assert "Verified." in verification and "Error" not in verification
verified = verification.count("Verified.")
source_files = [
    "Core.fs",
    "Programs.fs",
    "Lower.fs",
    "IL.fs",
    "CSharp.fs",
    "Harness.fs",
    "reference/Programs.cs",
]
line_table = table(
    ["File", "Lines (including blanks/comments)"],
    [[name, str(len((root / name).read_text().splitlines()))] for name in source_files],
)
cpu = next(
    line.split(":", 1)[1].strip()
    for line in (results / "machine.txt").read_text().splitlines()
    if line.startswith("Model name:")
)
runtime = (results / "runtime.txt").read_text().strip()
ratios = [
    statistics.median(numbers("reload", "CSharp", s))
    / statistics.median(numbers("reload", "IL", s))
    for s in sizes
]
text = f"""# Backend trial

## Recommendation

**Keep direct IL through `PersistedAssemblyBuilder`.** Warm reload is {ratios[0]:.1f}× faster for the small module and
{ratios[1]:.1f}× faster for the large one. First-process reload also favours IL. Neither generated backend has a convincing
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

- CPU: {cpu}; architecture {platform.machine()}.
- SDK: 10.0.402; Roslyn is the compiler shipped in that SDK; ILVerify 10.0.0.
- Runtime and wrapper-visible limits:

```text
{runtime}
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

{reload_table}

Fixtures contain 1,007 and 10,007 lines of valid Elm-shaped declarations (generic list/tree types, generic identity functions,
capturing lambdas, record updates, cases with data). `Programs.fixture` constructs matching core directly, without parsing or
checking. Each module also carries the same fixed workload/helper functions; this constant support overhead is included in
both timings. All methods are emitted, including unreachable fixture functions; no dead-code elimination. Source line count
is a sizing proxy, not a claim to have compiled vendored Elm or run an Elm front end.

## Optimised running speed

{program_table("steady")}

## First call immediately after loading

{program_table("first")}

## Allocation per optimised call

{allocation_table}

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

**{verified} distinct IL byte sequences pass ILVerify with no exclusions or suppressed errors.** Every emission path saves IL
by SHA-256 content hash outside timing, including fresh-process, warmup, timed and unloading runs. Identical repeated assemblies
need verification only once. Referenced runtime assemblies and `System.Private.CoreLib` are passed explicitly. The raw verifier
report is retained. Both generators are also tested for byte-for-byte deterministic output. The IL emitter canonicalises the
random MVID and PE timestamp chosen by `PersistedAssemblyBuilder`; it changes no instructions.

## Unloading

200 complete small-module reloads **per backend**, alternating in the same process; collection every ten pairs and after the
last pair. **IL: 0/200 contexts alive; Roslyn: 0/200 alive**, asserted via weak references from a non-inlined unload boundary.
No assembly, delegate or reflected type is retained by the host. The shared managed heap before/after is
**{int(u["managedBefore"]):,} / {int(u["managedAfter"]):,} bytes**; process private memory is
**{int(u["privateBefore"]):,} / {int(u["privateAfter"]):,} bytes**. These are combined process snapshots, not per-backend
attribution. Runtime/native allocator caches can retain committed pages after successful assembly collection; weak-context
collection is the unloading criterion, not an assertion that RSS returns to its starting value.

## Implementation cost and limits

{line_table}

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
"""
(root / "RESULTS.md").write_text(text)
print(
    f"Warm reload ratios: {ratios[0]:.1f}x / {ratios[1]:.1f}x; verified IL variants: {verified}"
)
