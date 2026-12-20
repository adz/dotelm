#!/usr/bin/env python3
"""Warm-cache process start plus one diagnostic and exit, not steady-state throughput."""

import json
from pathlib import Path
import statistics
import subprocess
import sys
import time

payload = json.dumps(
    {
        "version": 1,
        "diagnostics": [
            {
                "path": "Main.elm",
                "code": "T001",
                "expected": "Int",
                "found": "String",
                "hint": "Use an Int.",
                "range": {"start": {"line": 1, "column": 1}},
            }
        ],
    }
).encode()
for argument in sys.argv[1:]:
    executable = Path(argument).resolve()
    samples = []
    for index in range(24):
        start = time.perf_counter_ns()
        result = subprocess.run(
            [str(executable)], input=payload, capture_output=True, timeout=10
        )
        elapsed = (time.perf_counter_ns() - start) / 1e6
        assert (
            result.returncode == 0
            and result.stdout.startswith(b"Main.elm:1:1:")
            and not result.stderr
        )
        if index >= 3:
            samples.append(elapsed)
    payload_bytes = sum(
        path.stat().st_size
        for path in executable.parent.rglob("*")
        if path.is_file() and path.suffix not in (".pdb", ".dbg")
    )
    print(
        f"{executable}: median {statistics.median(samples):.2f} ms; "
        f"range {min(samples):.2f}..{max(samples):.2f} ms; payload {payload_bytes} bytes"
    )
