"""Run the test helpers with reference/current compilers and compare captured image bytes.

Build the current solution first. Supply the directory containing the reference
revision's built Termacy.Elm.Compiler.dll. Tests, source paths and dependencies stay identical; only
that compiler assembly is replaced in the reference test runner. CLI-only
regressions for the intentionally fixed diagnostic run only against the current compiler.
The helper captures images it emits, verifies or loads, including incremental parts.
Use compare-emitted.py as well for project/foreign-library build coverage.
"""

import argparse
import json
import os
import pathlib
import shutil
import socket
import subprocess
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent


def compare(reference, current):
    expected = {path.name for path in reference.glob("*.dll")}
    actual = {path.name for path in current.glob("*.dll")}
    if not expected or expected != actual:
        raise ValueError(
            f"Image sets differ: reference={len(expected)}, current={len(actual)}, "
            f"missing={len(expected - actual)}, new={len(actual - expected)}"
        )
    for name in sorted(expected):
        if (reference / name).read_bytes() != (current / name).read_bytes():
            raise ValueError(f"Emitted bytes changed: {name}")
    print(f"{len(expected)} test-helper images byte-for-byte identical")


def run_tests(dotnet, tests, images, log, http_port, *, is_reference=False):
    environment = dict(
        os.environ,
        TERMACY_COMPARE_IMAGES=str(images),
        TERMACY_COMPARE_HTTP_PORT=str(http_port),
    )
    command = [
        dotnet,
        "vstest",
        str(tests / "Termacy.Elm.Tests.dll"),
        "/Logger:console;verbosity=quiet",
    ]
    if is_reference:
        command.append(
            "/TestCaseFilter:FullyQualifiedName!~full prove explains ensures-only"
        )
    with log.open("w") as output:
        result = subprocess.run(
            command, cwd=ROOT, env=environment, stdout=output, stderr=subprocess.STDOUT
        )
    if result.returncode:
        print("\n".join(log.read_text().splitlines()[-20:]))
        raise ValueError(f"Tests failed; see {log}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=pathlib.Path)
    reference_options = parser.add_mutually_exclusive_group(required=True)
    reference_options.add_argument("--reference-compiler", type=pathlib.Path)
    reference_options.add_argument("--reuse-reference", type=pathlib.Path)
    parser.add_argument("--dotnet", default="dotnet")
    parser.add_argument("--verify-only", action="store_true")
    arguments = parser.parse_args()
    output = arguments.output.resolve()
    reference_root = (
        arguments.reuse_reference.resolve() if arguments.reuse_reference else output
    )
    reference = reference_root / "reference-images"
    current = output / "current-images"
    if not arguments.verify_only:
        if (not arguments.reuse_reference and reference.exists()) or current.exists():
            raise ValueError(
                "Use a fresh output directory so stale captures cannot hide missing images."
            )
        output.mkdir(parents=True, exist_ok=True)
        tests = ROOT / "tests/Termacy.Elm.Tests/bin/Debug/net10.0"
        if arguments.reuse_reference:
            http_port = json.loads((reference_root / "inputs.json").read_text())[
                "http_port"
            ]
        else:
            runner = output / "reference-tests"
            shutil.copytree(tests, runner)
            for name in ("Termacy.Elm.Compiler.dll", "Termacy.Elm.Compiler.pdb"):
                shutil.copy2(arguments.reference_compiler / name, runner / name)
            # Both HTTP fixtures are in one xUnit collection and run sequentially.
            # Reuse a free port so reference/current tests compile the same source URL.
            with socket.socket() as probe:
                probe.bind(("127.0.0.1", 0))
                http_port = probe.getsockname()[1]
            (output / "inputs.json").write_text(
                json.dumps({"http_port": http_port}) + "\n"
            )
            run_tests(
                arguments.dotnet,
                runner,
                reference,
                output / "reference-tests.log",
                http_port,
                is_reference=True,
            )
        run_tests(
            arguments.dotnet, tests, current, output / "current-tests.log", http_port
        )
    compare(reference, current)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError) as error:
        sys.exit(str(error))
