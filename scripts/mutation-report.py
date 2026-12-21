#!/usr/bin/env python3
"""Summarize replay-validated mutations without counting unknowns as proofs."""

import collections
import json
from pathlib import Path
import sys


def summarize(folder):
    rows = [json.loads(line) for line in (folder / "results.jsonl").read_text().splitlines()]
    lines = ["# Mutation results", "", f"Candidates: {len(rows)}", ""]
    totals = collections.Counter(row["outcome"] for row in rows)
    lines += [f"- {outcome}: {count}" for outcome, count in sorted(totals.items())]
    lines += [
        "",
        "Score = newly killed / (newly killed + unknown + possibly equivalent + false proof).",
        "Invalid, unvalidated, no-obligation and already-failing baselines are excluded.",
        "Bounded success is only possibly equivalent; it is never a proof of equivalence.",
    ]
    for field in ["project", "kind"]:
        lines += ["", f"## By {field}", "", "Name | Killed | Unknown | Possibly equivalent | False proof | Score", "--- | ---: | ---: | ---: | ---: | ---:"]
        for name in sorted({row[field] for row in rows}):
            counts = collections.Counter(row["outcome"] for row in rows if row[field] == name)
            killed, unknown, equivalent, false = (counts[outcome] for outcome in ["KILLED", "SURVIVED-UNKNOWN", "POSSIBLY-EQUIVALENT", "SURVIVED-PROVED"])
            denominator = killed + unknown + equivalent + false
            score = f"{100 * killed / denominator:.1f}%" if denominator else "n/a"
            lines.append(f"{name} | {killed} | {unknown} | {equivalent} | {false} | {score}")
    lines += ["", "## Slowest candidates", ""]
    for row in sorted(rows, key=lambda row: row["milliseconds"], reverse=True)[:10]:
        lines.append(f"- {row['index']}: {row['milliseconds']} ms; {row['project']}; {row['kind']}; {row['outcome']}")
    lines += ["", "## Unknown reasons, most frequent first", ""]
    reasons = collections.Counter(reason.split("; condition:")[0] for row in rows for reason in row["unknowns"])
    lines += [f"- {count}: {reason}" for reason, count in reasons.most_common()]
    lines += ["", "## Incomplete replay coverage", ""]
    problems = collections.Counter(audit["Problem"] for row in rows for audit in row["audits"] if audit["Problem"])
    lines += [f"- {count}: {reason}" for reason, count in problems.most_common()]
    lines += ["", "## Wrong answers", ""]
    for row in rows:
        if row["outcome"] in {"SURVIVED-PROVED", "FALSE-COUNTEREXAMPLE"}:
            lines.append(f"- {row['outcome']}: mutant-{row['index']:04d}.elm; {row['file']}:{row['line']}:{row['column']}")
            lines.extend(f"  - {audit}" for audit in row["audits"] if audit["Failure"] or audit["Reproduced"] is False)
    (folder / "summary.md").write_text("\n".join(lines) + "\n")
    print(f"{len(rows)} candidates: {dict(totals)}")
    print(f"Per-project/kind scores, weak spots and slowest mutants: {folder / 'summary.md'}")


if __name__ == "__main__":
    summarize(Path(sys.argv[1]))
