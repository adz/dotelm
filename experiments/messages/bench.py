#!/usr/bin/env python3
"""Four-check repair agents, provider token accounting, independent Elm behaviour oracle."""

import argparse
import concurrent.futures
import json
import os
from pathlib import Path
import random
import re
import shutil
import subprocess
import threading

from corpus import projects, write_project
from variants import render, VARIANTS

REPO = Path(__file__).resolve().parents[2]
ROOT = Path("/tmp/termacy-messages")
DOTNET = "/home/adam/projects/scratch/axial-coord/limits/bin/dotnet"
ELM = "/tmp/termacy-review-3-7/oracle/node_modules/.bin/elm"
ENV = dict(os.environ, ELM_HOME=str(ROOT / "elm-home"), GHCRTS="-N1")
BIN = REPO / "src/Termacy.Elm.Cli/bin/Debug/net10.0"
NET_LOCK = threading.Lock()
ELM_LOCK = threading.Lock()


def space():
    if shutil.disk_usage("/home").free < 1.5 * 1024**3:
        raise SystemExit("STOP: less than 1.5 GiB free on /home")


def command(args, cwd=None, input=None, timeout=120, env=None):
    space()
    # run() reaps its child even on timeout; no detached services or shell children.
    return subprocess.run(
        args,
        cwd=cwd,
        input=input,
        text=True,
        capture_output=True,
        timeout=timeout,
        env=env,
    )


def ours_batch(all_files):
    args = [DOTNET, "fsi", "--quiet"]
    for name in ("Termacy.Elm.Runtime", "Termacy.Elm.Core", "Termacy.Elm.Compiler"):
        args.append("--reference:" + str(BIN / (name + ".dll")))
    args += [
        "--exec",
        str(REPO / "experiments/messages/diagnostics.fsx"),
        str(BIN / "libraries"),
    ]
    with NET_LOCK:
        result = command(
            args, input="".join(json.dumps(f) + "\n" for f in all_files), timeout=300
        )
    if result.returncode:
        raise RuntimeError(result.stderr[-3000:] + result.stdout[-3000:])
    replies = [
        json.loads(line[6:])
        for line in result.stdout.splitlines()
        if line.startswith("REPLY:")
    ]
    if len(replies) != len(all_files):
        raise RuntimeError("missing checker replies: " + result.stdout[-1000:])
    return replies


def official(path, behaviour=False):
    args = [
        ELM,
        "make",
        "src/Harness.elm" if behaviour else "src/Api.elm",
        "--output=out.js" if behaviour else "--output=/dev/null",
        "--report=json",
    ]
    with ELM_LOCK:
        result = command(args, cwd=path, env=ENV)
    if result.returncode == 0:
        if not behaviour:
            return {"ok": True, "official": ""}
        node = command(
            [
                "node",
                "-e",
                "const e=require('./out.js').Elm.Harness.init({flags:null});"
                "e.ports.results.subscribe(x=>{console.log(JSON.stringify(x));process.exit(0)});"
                "setTimeout(()=>process.exit(3),2000);",
            ],
            cwd=path,
        )
        if node.returncode:
            raise RuntimeError("oracle execution failed: " + node.stderr)
        return {
            "ok": True,
            "values": json.loads(node.stdout.splitlines()[-1]),
            "official": "",
        }
    return official_error(result.stderr, path)


def official_error(raw, path):
    try:
        data = json.loads(raw, strict=False)
    except ValueError:
        raise RuntimeError("not an Elm diagnostic: " + raw[-1000:])
    text = []
    if data.get("type") == "error" and data.get("title") == "IMPORT CYCLE":
        message = "".join(
            part if isinstance(part, str) else part["string"]
            for part in data["message"]
        )
        return {"ok": False, "official": data["title"] + "\n" + message, "report": data}
    if data.get("type") != "compile-errors":
        raise RuntimeError("Elm infrastructure error: " + raw[-2000:])
    for error in data["errors"]:
        for problem in error["problems"]:
            text.append(
                error["path"].replace(str(path) + "/", "") + ": " + problem["title"]
            )
            text.append(
                "".join(
                    p if isinstance(p, str) else p["string"] for p in problem["message"]
                )
            )
    return {"ok": False, "official": "\n".join(text), "report": data}


def prepare():
    ROOT.mkdir(exist_ok=True)
    if not (ROOT / "elm-home").exists():
        shutil.copytree("/tmp/termacy-compare/elm-home", ROOT / "elm-home")
    tasks = projects()
    replies = ours_batch(
        [files for task in tasks for files in (task["good"], task["bad"])]
    )
    for i, task in enumerate(tasks):
        path = ROOT / "corpus" / task["id"]
        path.mkdir(parents=True, exist_ok=True)
        good, bad = replies[2 * i : 2 * i + 2]
        assert not json.loads(good["json"])["diagnostics"], (task["id"], good)
        assert json.loads(bad["json"])["diagnostics"], (task["id"], bad)
        work = path / "oracle"
        write_project(work, task["good"], task["inputs"])
        original = official(work, True)
        assert original["ok"], (task["id"], original)
        write_project(work, task["bad"], task["inputs"])
        broken = official(work, True)
        assert not broken["ok"], (task["id"], "mutant survived")
        # The behaviour oracle must reject even a well-typed, plausible wrong fix.
        wrong = dict(task["good"])
        wrong["Api.elm"] = (
            'module Api exposing (run)\nrun : Int -> String\nrun _ = "wrong"\n'
        )
        write_project(work, wrong, task["inputs"])
        false_fix = official(work, True)
        assert false_fix["ok"] and false_fix["values"] != original["values"]
        payload = dict(
            task,
            expected=original["values"],
            base=dict(bad, official=broken["official"]),
            oracle_original=original,
            oracle_broken=broken,
            behaviour_mutation=false_fix,
        )
        (path / "task.json").write_text(json.dumps(payload, indent=2))
        print("validated", task["id"], len(task["good"]), flush=True)


def parse_answer(raw):
    raw = re.sub(r"^```(?:json)?\s*\n|\n```\s*$", "", raw.strip())
    data = json.loads(raw)
    if (
        not isinstance(data, dict)
        or not data
        or not set(data) <= {"read", "write", "done"}
    ):
        raise ValueError("return an action object with read, write or done")
    if "read" in data and (
        not isinstance(data["read"], list)
        or not all(isinstance(x, str) for x in data["read"])
    ):
        raise ValueError("read must be a list of file names")
    return data


def safe_files(changes, files):
    if not isinstance(changes, dict) or not all(
        name in files and isinstance(value, str) for name, value in changes.items()
    ):
        raise ValueError("only existing visible Elm files may be written")
    return changes


def input_tokens(events):
    return sum(
        event["message"].get("usage", {}).get("input", 0)
        + event["message"].get("usage", {}).get("cacheRead", 0)
        + event["message"].get("usage", {}).get("cacheWrite", 0)
        for event in events
        if event.get("type") == "message_end"
        and event.get("message", {}).get("role") == "assistant"
    )


def paired(baseline, candidate):
    a = {(x["id"], x["rep"]): x for x in baseline}
    b = {(x["id"], x["rep"]): x for x in candidate}
    if not a or a.keys() != b.keys():
        raise ValueError("paired observations must have identical cells")
    differences = [int(b[k]["success"]) - int(a[k]["success"]) for k in a]
    repetitions = sorted({k[1] for k in a})
    rates = [
        sum(x["success"] for x in baseline if x["rep"] == r)
        / sum(x["rep"] == r for x in baseline)
        for r in repetitions
    ]
    return {
        "difference": sum(differences) / len(differences),
        "wins": differences.count(1),
        "losses": differences.count(-1),
        "spread": max(rates) - min(rates),
        "rates": rates,
    }


def keep(difference, spread):
    return difference > spread


def model(prompt, raw_path):
    args = [
        "pi",
        "-p",
        "--mode",
        "json",
        "--no-session",
        "--no-tools",
        "--no-extensions",
        "--no-skills",
        "--no-prompt-templates",
        "--no-context-files",
        "--no-mcp",
        "--model",
        "deepseek/deepseek-flash",
        "--thinking",
        "off",
        prompt,
    ]
    result = command(args, cwd=ROOT, timeout=120)
    raw_path.with_suffix(".jsonl").write_text(result.stdout)
    raw_path.with_suffix(".stderr").write_text(result.stderr)
    if result.returncode:
        raise RuntimeError("pi failed: " + result.stderr[-500:])
    events = [
        json.loads(line) for line in result.stdout.splitlines() if line.startswith("{")
    ]
    text = model_output(events)
    raw_path.with_suffix(".answer").write_text(text)
    return text, input_tokens(events)


def model_output(events):
    answers = [
        event["message"]
        for event in events
        if event.get("type") == "message_end"
        and event.get("message", {}).get("role") == "assistant"
    ]
    if not answers or answers[-1].get("stopReason") == "error":
        raise RuntimeError("provider returned no successful answer")
    return "".join(
        part.get("text", "")
        for answer in answers
        if answer.get("stopReason") != "error"
        for part in answer["content"]
        if part["type"] == "text"
    )


INSTRUCTIONS = """Repair the Elm 0.19.1 project. Preserve the behaviour implied by the code and comments.
You can inspect any listed file and edit any existing file. Hidden behaviour tests run only after the repair;
their source and expected outputs are not available. Do not replace the implementation with a constant.
Reply ONLY with a JSON action object:
{"read":["Data.elm","Logic.elm"]} to inspect files;
{"write":{"Logic.elm":"complete corrected file contents"}} to apply changes and check again;
{"done":true} when finished. You may combine read and write. There are at most four edit/check rounds
and twelve actions total. Read requests do not consume check rounds. No new files or deleted files.
The transcript below includes all preceding actions and check results for this repair session.
"""


def run_cell(cell, replay=None):
    variant, ident, rep = cell
    task = json.loads((ROOT / "corpus" / ident / "task.json").read_text())
    base_path = ROOT / "runs" / f"{variant}--{ident}--{rep}"
    base_path.mkdir(parents=True, exist_ok=True)
    path = base_path / ("attempt-" + str(len(list(base_path.glob("attempt-*")))))
    path.mkdir()
    files = dict(task["bad"])
    transcript = (
        "Files: "
        + ", ".join(sorted(files))
        + "\nCompiler:\n"
        + render(variant, task["base"], files)
    )
    rounds, tokens, success, error, valid = 0, 0, False, None, False
    try:
        for turn in range(12):
            prompt = INSTRUCTIONS + "\n" + transcript
            (path / f"{turn}.prompt").write_text(prompt)
            if replay is not None and (replay / f"{turn}.jsonl").exists():
                if (replay / f"{turn}.prompt").read_text() != prompt:
                    raise RuntimeError(
                        "replay prompt changed before the interrupted compiler reply"
                    )
                events = [
                    json.loads(line)
                    for line in (replay / f"{turn}.jsonl").read_text().splitlines()
                    if line.startswith("{")
                ]
                raw = model_output(events)
                used = input_tokens(events)
                for extension in ("jsonl", "stderr"):
                    shutil.copy2(
                        replay / f"{turn}.{extension}", path / f"{turn}.{extension}"
                    )
                (path / f"{turn}.answer").write_text(raw)
            else:
                raw, used = model(prompt, path / str(turn))
            tokens += used
            transcript += "\nAssistant: " + raw
            try:
                action = parse_answer(raw)
                if "read" in action:
                    if any(name not in files for name in action["read"]):
                        raise ValueError("only the listed source files can be read")
                    transcript += "\nFiles:\n" + "\n".join(
                        name + ":\n" + files[name] for name in action["read"]
                    )
                if "write" in action:
                    if rounds >= 4:
                        break
                    changes = safe_files(action["write"], files)
                    files.update(changes)
                    rounds += 1
                    write_project(path / "work", files)
                    checked = official(path / "work")
                    valid = checked["ok"]
                    if valid:
                        break
                    if variant == "official_text":
                        diagnostic = checked["official"]
                    else:
                        base = ours_batch([files])[0]
                        base["official"] = checked["official"]
                        diagnostic = render(variant, base, files)
                    transcript += (
                        "\nCompiler after check " + str(rounds) + ":\n" + diagnostic
                    )
                    if rounds >= 4:
                        break
                if action.get("done"):
                    break
            except (ValueError, KeyError, TypeError) as problem:
                transcript += "\nProtocol error: " + str(problem)
        # No ground-truth feedback is exposed to the model, even on a typed wrong fix.
        write_project(path / "work", files, task["inputs"])
        final = official(path / "work", True)
        success = final["ok"] and final["values"] == task["expected"]
        valid = final["ok"]
        (path / "final.json").write_text(
            json.dumps({"files": files, "oracle": final}, indent=2)
        )
    except Exception as problem:
        error = str(problem)
    result = {
        "variant": variant,
        "id": ident,
        "rep": rep,
        "split": task["split"],
        "rounds": rounds,
        "tokens": tokens,
        "success": success,
        "compile": valid,
        "error": error,
    }
    (path / "result.json").write_text(json.dumps(result))
    return result


def run(args):
    tasks = [
        json.loads(p.read_text()) for p in sorted((ROOT / "corpus").glob("*/task.json"))
    ]
    tasks = [
        t
        for t in tasks
        if t["split"] == args.split
        and (not args.only or t["id"] in args.only.split(","))
    ]
    cells = [
        (variant, task["id"], rep)
        for variant in args.variants.split(",")
        for task in tasks
        for rep in range(args.reps)
    ]
    output = ROOT / (args.out + ".jsonl")
    done = set()
    if output.exists():
        done = {
            (r["variant"], r["id"], r["rep"])
            for r in map(json.loads, output.read_text().splitlines())
        }
    cells = [cell for cell in cells if cell not in done]
    random.Random(190119).shuffle(cells)
    with (
        output.open("a") as stream,
        concurrent.futures.ThreadPoolExecutor(max_workers=6) as pool,
    ):
        futures = [pool.submit(run_cell, cell) for cell in cells]
        for future in concurrent.futures.as_completed(futures):
            result = future.result()
            stream.write(json.dumps(result) + "\n")
            stream.flush()
            print(
                result["variant"],
                result["id"],
                result["rep"],
                result["success"],
                result["rounds"],
                result["tokens"],
                result["error"] or "",
                flush=True,
            )


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("command", choices=("prepare", "run"))
    parser.add_argument(
        "--variants",
        default="ours_text,ours_json,official_text",
        help=",".join(VARIANTS),
    )
    parser.add_argument("--reps", type=int, default=3)
    parser.add_argument("--split", choices=("train", "holdout"), default="train")
    parser.add_argument("--only", default="")
    parser.add_argument("--out", default="train")
    args = parser.parse_args()
    if args.command == "prepare":
        prepare()
    else:
        run(args)


if __name__ == "__main__":
    main()
