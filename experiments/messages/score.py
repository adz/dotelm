"""Paired scores, conservative repeat-span gates, and hidden-oracle revalidation."""

import argparse
import json
import statistics
from bench import ROOT, official, paired, keep, prepare, run_cell
from corpus import write_project


def load(name):
    return [
        json.loads(line) for line in (ROOT / (name + ".jsonl")).read_text().splitlines()
    ]


def metrics(rows):
    def mean(key, selected):
        return statistics.mean(row[key] for row in selected)

    keys = ("success", "rounds", "tokens")
    repetitions = sorted({row["rep"] for row in rows})
    spans = {
        key: [
            mean(key, [row for row in rows if row["rep"] == rep]) for rep in repetitions
        ]
        for key in keys
    }
    return {
        **{key: mean(key, rows) for key in keys},
        "n": len(rows),
        "errors": sum(row["error"] is not None for row in rows),
        "repeat": spans,
        "spread": {key: max(v) - min(v) for key, v in spans.items()},
    }


def compare(baseline, candidate):
    a, b = metrics(baseline), metrics(candidate)
    effects = paired(baseline, candidate)
    spread = {key: max(a["spread"][key], b["spread"][key]) for key in a["spread"]}
    accuracy = keep(b["success"] - a["success"], spread["success"])
    rounds = b["success"] >= a["success"] and keep(
        a["rounds"] - b["rounds"], spread["rounds"]
    )
    tokens = (
        b["success"] >= a["success"]
        and b["rounds"] <= a["rounds"]
        and keep(a["tokens"] - b["tokens"], spread["tokens"])
    )
    return {
        "baseline": a,
        "candidate": b,
        "paired": effects,
        "gate": {"accuracy": accuracy, "rounds": rounds, "tokens": tokens},
        "qualifies": not a["errors"]
        and not b["errors"]
        and (accuracy or rounds or tokens),
    }


def report(names):
    rows = [row for name in names for row in load(name)]
    result = {}
    for split in sorted({row["split"] for row in rows}):
        data = [row for row in rows if row["split"] == split]
        baseline = [row for row in data if row["variant"] == "ours_json"]
        result[split] = {}
        for variant in sorted({row["variant"] for row in data}):
            selected = [row for row in data if row["variant"] == variant]
            if len(selected) != len(baseline):
                result[split][variant] = {"incomplete": len(selected)}
            else:
                result[split][variant] = compare(baseline, selected)
    (ROOT / "scores.json").write_text(json.dumps(result, indent=2))
    for split, variants in result.items():
        print(split)
        for variant, data in variants.items():
            if "incomplete" in data:
                print(variant, data)
            else:
                b, pair = data["candidate"], data["paired"]
                print(
                    variant,
                    f"{b['success']:.4f}",
                    f"{b['rounds']:.3f}",
                    round(b["tokens"]),
                    "paired",
                    pair["wins"],
                    pair["losses"],
                    "spread",
                    data["candidate"]["spread"],
                    "gates",
                    data["gate"],
                )


def rescore(names):
    # Hidden inputs never reach the agent. This can strengthen oracle coverage
    # without changing a prompt, a diagnostic, a model answer, or a repair budget.
    prepare()
    for name in names:
        rows = load(name)
        for row in rows:
            if row["error"]:
                continue
            task = json.loads((ROOT / "corpus" / row["id"] / "task.json").read_text())
            base = ROOT / "runs" / f"{row['variant']}--{row['id']}--{row['rep']}"
            attempts = sorted(
                base.glob("attempt-*/final.json"),
                key=lambda p: int(p.parent.name.split("-")[1]),
                reverse=True,
            )
            final_path = attempts[0] if attempts else base / "final.json"
            final = json.loads(final_path.read_text())
            work = final_path.parent / "work"
            write_project(work, final["files"], task["inputs"])
            checked = official(work, True)
            success = checked["ok"] and checked["values"] == task["expected"]
            row["success_before_rescore"] = row["success"]
            row["success"] = success
            row["compile"] = checked["ok"]
            final_path.with_name("rescore.json").write_text(
                json.dumps(checked, indent=2)
            )
        (ROOT / (name + "-rescored.jsonl")).write_text(
            "".join(json.dumps(row) + "\n" for row in rows)
        )
        print(
            "rescored",
            name,
            len(rows),
            "changed",
            sum(
                row.get("success_before_rescore") != row["success"]
                for row in rows
                if not row["error"]
            ),
            flush=True,
        )


def recover(names):
    for name in names:
        rows = load(name)
        for index, row in enumerate(rows):
            if not row["error"]:
                continue
            base = ROOT / "runs" / f"{row['variant']}--{row['id']}--{row['rep']}"
            saved = [
                p
                for p in base.glob("attempt-*/result.json")
                if json.loads(p.read_text())["error"] == row["error"]
            ]
            if not saved:
                saved = [base / "result.json"]
            replay = max(saved, key=lambda p: p.stat().st_mtime).parent
            recovered = run_cell((row["variant"], row["id"], row["rep"]), replay=replay)
            recovered["recovered_feedback_error"] = row["error"]
            rows[index] = recovered
            print("recovered", name, recovered, flush=True)
        (ROOT / (name + "-recovered.jsonl")).write_text(
            "".join(json.dumps(row) + "\n" for row in rows)
        )


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("command", choices=("report", "rescore", "recover"))
    parser.add_argument("names", nargs="+")
    args = parser.parse_args()
    if args.command == "rescore":
        rescore(args.names)
    elif args.command == "recover":
        recover(args.names)
    else:
        report(args.names)
