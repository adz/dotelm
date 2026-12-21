"""Capture deterministic example/case assemblies, or compare them byte for byte.

Build the solution first. Capture using --cli for the built reference revision,
then run after each change with --compare pointing at that capture directory.
Both captures must use identical input sources and the same output parent directory.
The optional --cases directory is the corpus's cases/ directory, never held/.
"""

import argparse
import json
import pathlib
import re
import shutil
import subprocess
import sys

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("output", type=pathlib.Path)
parser.add_argument("--compare", type=pathlib.Path)
parser.add_argument("--cli", type=pathlib.Path)
parser.add_argument("--cases", type=pathlib.Path)
arguments = parser.parse_args()
root = pathlib.Path(__file__).resolve().parent.parent
output = arguments.output.resolve()
output.mkdir(parents=True, exist_ok=True)
# Keep generated source paths identical too: they are embedded in the debug information.
scratch = output.parent / "emitted-projects"
scratch.mkdir(parents=True, exist_ok=True)
corpus = arguments.cases
web = scratch / "web-project"
web.mkdir(exist_ok=True)
shutil.copytree(root / "examples/web/app/src", web / "src", dirs_exist_ok=True)
(web / "elm.json").write_text(
    json.dumps(
        {
            "type": "application",
            "source-directories": ["src"],
            "elm-version": "0.19.1",
            "dependencies": {
                "direct": {
                    "elm/core": "1.0.5",
                    "elm/url": "1.0.0",
                    "example/web": "1.0.0",
                },
                "indirect": {},
            },
            "test-dependencies": {"direct": {}, "indirect": {}},
        }
    )
)


def foreign(folder, assembly):
    return [
        "--library",
        str(root / folder),
        "--assembly",
        str(root / folder / "bin/Debug/net10.0" / assembly),
    ]


money = foreign("examples/shop/money", "Example.Money.dll")
stock = foreign("examples/shop/stock", "Example.Stock.dll")
terminal = foreign("examples/terminal/library", "Example.Terminal.dll")
web_library = foreign("examples/web/library", "Example.Web.dll")
matrices = [
    (folder.replace("/", "-"), root / folder, [])
    for folder in ("examples/contracts", "examples/rules")
]
for name, folder, options in (
    ("examples-shop-money", "examples/shop/money", money),
    ("examples-shop-stock", "examples/shop/stock", stock),
    ("examples-terminal-library", "examples/terminal/library", terminal),
    ("examples-web-library", "examples/web/library", web_library),
):
    manifest = json.loads((root / folder / "elm.json").read_text())
    project = scratch / (name + "-exports")
    (project / "src").mkdir(parents=True, exist_ok=True)
    sources = {
        path.stem: path.read_text() for path in (root / folder / "src").glob("*.elm")
    }
    imports = []
    aliases = []
    for module in manifest["exposed-modules"]:
        text = sources[module]
        exposed = re.search(r"exposing\s*\((.*?)\)", text, re.S).group(1)
        imports.append("import " + module)
        for value in re.findall(r"^([a-z][A-Za-z0-9_]*)\s*:", text, re.M):
            if exposed == ".." or re.search(r"\b" + value + r"\b", exposed):
                aliases.append(
                    module.lower() + "_" + value + " = " + module + "." + value
                )
    (project / "src/Exports.elm").write_text(
        "module Exports exposing (..)\n"
        + "\n".join(imports)
        + "\n"
        + "\n".join(aliases)
        + "\n"
    )
    (project / "elm.json").write_text(
        json.dumps(
            {
                "type": "application",
                "source-directories": ["src"],
                "elm-version": "0.19.1",
                "dependencies": {
                    "direct": {
                        "elm/core": "1.0.5",
                        "elm/json": "1.1.3",
                        "elm/url": "1.0.0",
                        manifest["name"]: manifest["version"],
                    },
                    "indirect": {},
                },
                "test-dependencies": {"direct": {}, "indirect": {}},
            }
        )
    )
    matrices.append((name, project, options))
matrices += [
    ("examples-shop-shop", root / "examples/shop/shop", money + stock),
    (
        "examples-terminal-app",
        root / "examples/terminal/app",
        terminal + ["--main", "Main.main"],
    ),
    ("examples-web-app", web, web_library + ["--main", "Main.main"]),
]
if corpus is not None:
    matrices += [
        (case.replace("/", "-"), corpus / case, [])
        for case in (
            "etna-bst/insert-model-keep",
            "etna-rbt/insert-valid-nobalance",
            "liquid/abs-nonneg",
            "liquid/order-total",
            "own/queue",
            "own/ledger",
            "own/booking",
            "contracts/wallet",
            "contracts/window",
            "contracts/roster",
        )
    ]
cli = arguments.cli or root / "src/Termacy.Elm.Cli/bin/Debug/net10.0/termacy-elm"
failed = []
for name, project, options in matrices:
    args = [
        str(cli),
        "build",
        "--project",
        str(project),
        "--name",
        "Compare",
        "--out",
        str(output / (name + ".dll")),
    ] + options
    run = subprocess.run(
        args, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True
    )
    (output / (name + ".log")).write_text(run.stdout)
    print(f"{name}: exit={run.returncode}", flush=True)
    if run.returncode:
        print(run.stdout[:1000], flush=True)
        failed.append(name)
if failed:
    sys.exit(1)
if arguments.compare is not None:
    expected = {path.name for path in arguments.compare.glob("*.dll")}
    actual = {path.name for path in output.glob("*.dll")}
    if expected != actual:
        sys.exit(f"Assembly set changed: {expected ^ actual}")
    for name in sorted(expected):
        if (arguments.compare / name).read_bytes() != (output / name).read_bytes():
            sys.exit(f"Emitted bytes changed: {name}")
    print(f"{len(expected)} assemblies byte-for-byte identical")
