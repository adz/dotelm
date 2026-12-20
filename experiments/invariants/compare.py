#!/usr/bin/env python3
"""Paired, two-attempt Elm repairs. The model never sees the independent scoring laws."""

import argparse
import json
import os
from pathlib import Path
import re
import signal
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
TASKS = [
    dict(
        name="counter",
        signature="step : Int -> Int",
        specification="For every signed 64-bit Int n: leave values outside 0..100 unchanged; increment values 0..99 by one; leave 100 unchanged.",
        rule="p : Int -> Bool\np n = if n >= 0 && n <= 100 then Solution.step n >= n && Solution.step n <= 100 else True",
        hidden="p : Int -> Bool\np n = Solution.step n == (if n >= 0 && n < 100 then n + 1 else n)",
    ),
    dict(
        name="withdrawal",
        signature="withdraw : Int -> Int -> Int",
        specification="withdraw amount balance subtracts amount only when amount is positive and no greater than balance; otherwise it leaves balance unchanged. This must be safe at both signed 64-bit extremes.",
        rule="p : Int -> Int -> Bool\np amount balance = if balance >= 0 then Solution.withdraw amount balance >= 0 && Solution.withdraw amount balance <= balance else True",
        hidden="p : Int -> Int -> Bool\np amount balance = Solution.withdraw amount balance == (if amount > 0 && amount <= balance then balance - amount else balance)",
    ),
]


def run(argv, cwd, seconds=90):
    child = subprocess.Popen(
        argv,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    try:
        out, err = child.communicate(timeout=seconds)
        return child.returncode, out, err
    except subprocess.TimeoutExpired:
        os.killpg(child.pid, signal.SIGKILL)
        child.communicate()
        raise RuntimeError("child exceeded its wall-clock bound")


def ask(model, prompt, cwd):
    args = [
        "pi",
        "--no-session",
        "--no-tools",
        "--no-extensions",
        "--no-mcp",
        "--no-skills",
        "--no-prompt-templates",
        "--no-context-files",
        "--offline",
        "--model",
        model,
        "--thinking",
        "off",
        "--mode",
        "json",
        "--system-prompt",
        "Return only a complete Elm 0.19.1 module named Solution exposing (..). Do not use tools or explain.",
        prompt,
    ]
    code, output, error = run(args, cwd)
    messages = [
        json.loads(line)["message"]
        for line in output.splitlines()
        if line.startswith('{"type":"message_end"')
    ]
    answers = [m for m in messages if m.get("role") == "assistant"]
    if code or not answers or answers[-1].get("stopReason") == "error":
        raise RuntimeError(f"pi did not produce an answer: {error[-400:]}")
    message = answers[-1]
    text = "\n".join(
        c.get("text", "") for c in message["content"] if c.get("type") == "text"
    ).strip()
    text = re.sub(r"^```(?:elm)?\s*|\s*```$", "", text).strip()
    return text, message["usage"]["totalTokens"]


def prove(binary, folder, program, law):
    (folder / "src").mkdir(exist_ok=True)
    (folder / "checks").mkdir(exist_ok=True)
    (folder / "src/Solution.elm").write_text(program)
    (folder / "checks/Score.elm").write_text(
        "module Score exposing (p)\nimport Solution\n" + law
    )
    code, output, error = run(
        [str(binary), "prove", "--full", "--project", str(folder), "--format", "json"],
        ROOT,
        30,
    )
    diagnostics = json.loads(output).get("diagnostics", [])
    return code == 0 and bool(diagnostics) and all(
        d["code"] == "Q001" for d in diagnostics
    ), output


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--model", default="deepseek/deepseek-flash")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    binary = ROOT / "src/Termacy.Elm.Cli/bin/Debug/net10.0/termacy-elm"
    results = []
    started = time.monotonic()
    with tempfile.TemporaryDirectory(
        prefix="termacy-invariant-experiment-", dir="/tmp"
    ) as temp:
        folder = Path(temp)
        for task in TASKS:
            for feedback in [False, True]:
                prompt = (
                    task["specification"] + "\nImplement " + task["signature"] + "."
                )
                previous = ""
                diagnostic = ""
                for attempt in [1, 2]:
                    followup = (
                        ""
                        if attempt == 1
                        else "\nPrevious answer:\n"
                        + previous
                        + "\nReview it and submit your final implementation."
                        + ("\nInvariant feedback:\n" + diagnostic if feedback else "")
                    )
                    program, tokens = ask(args.model, prompt + followup, folder)
                    _, diagnostic = prove(binary, folder, program, task["rule"])
                    correct, _ = prove(binary, folder, program, task["hidden"])
                    results.append(
                        dict(
                            task=task["name"],
                            feedback=feedback,
                            attempt=attempt,
                            tokens=tokens,
                            correct=correct,
                            program=program,
                        )
                    )
                    previous = program
    summaries = [
        dict(
            feedback=f,
            correct=sum(r["correct"] for r in results if r["feedback"] == f),
            programs=sum(
                r["attempt"] == 2 and r["correct"]
                for r in results
                if r["feedback"] == f
            ),
            attempts=sum(1 for r in results if r["feedback"] == f),
            tokens=sum(r["tokens"] for r in results if r["feedback"] == f),
        )
        for f in [False, True]
    ]
    args.output.write_text(
        json.dumps(
            dict(
                model=args.model,
                seconds=round(time.monotonic() - started, 2),
                summaries=summaries,
                results=results,
            ),
            indent=2,
        )
        + "\n"
    )
    print(json.dumps(summaries))


if __name__ == "__main__":
    main()
