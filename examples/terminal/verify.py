#!/usr/bin/env python3
"""Exercise a published command, including pipes that stay open. No third-party tools."""

import json
from pathlib import Path
import select
import subprocess
import sys


def verify(executable):
    executable = str(Path(executable).resolve())
    text = json.dumps(
        {
            "version": 1,
            "diagnostics": [
                {
                    "path": "src/é😀\t.elm",
                    "code": "T001",
                    "expected": "Int",
                    "found": "String",
                    "hint": "Use an Int.",
                    "range": {"start": {"line": 3, "column": 9}},
                }
            ],
        },
        ensure_ascii=False,
    )
    expected = "src/é😀\t.elm:3:9: T001: expected Int; found String. Use an Int.\n"

    def run(args, input):
        done = subprocess.run(
            [executable, *args], input=input, text=True, capture_output=True, timeout=10
        )
        return done.returncode, done.stdout, done.stderr

    assert run([], text + "\r\n" + text) == (0, expected * 2, "")
    assert run(["--whole"], text) == (0, expected, "")
    assert run([], "") == (0, "", "")
    assert run(["--bad"], text) == (2, "", "usage: elm-diagnostics [--whole]\n")
    assert run([], "bad\n" + text) == (
        1,
        expected,
        "invalid diagnostics JSON (expected version 1)\n",
    )
    assert run([], '{"version":2,"diagnostics":[]}') == (
        1,
        "",
        "invalid diagnostics JSON (expected version 1)\n",
    )

    if Path("/dev/full").exists():
        with open("/dev/full", "wb") as full:
            failed = subprocess.run(
                [executable],
                input=text.encode(),
                stdout=full,
                stderr=subprocess.PIPE,
                timeout=10,
            )
        assert failed.returncode == 1, "a full output device is not a closed pipe"
        assert failed.stderr

    # The producer has not closed stdin: output must still arrive before the next line.
    child = subprocess.Popen(
        [executable],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    try:
        child.stdin.write((text + "\n").encode())
        child.stdin.flush()
        assert select.select([child.stdout], [], [], 5)[0], (
            "waited for EOF instead of a line"
        )
        assert child.stdout.readline().decode() == expected
        child.stdout.close()
        # Closing stdout must also stop reads, not just discard the next writes forever.
        for _ in range(100):
            try:
                child.stdin.write((text + "\n").encode())
                child.stdin.flush()
            except BrokenPipeError:
                break
        assert child.wait(timeout=5) == 0
        assert child.stderr.read() == b""
    finally:
        if child.poll() is None:
            child.kill()
            child.wait()
        try:
            child.stdin.close()
        except BrokenPipeError:
            pass
        child.stdout.close()
        child.stderr.close()
    print(f"passed: {executable}")


if __name__ == "__main__":
    for path in sys.argv[1:]:
        verify(path)
