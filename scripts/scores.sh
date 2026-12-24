#!/usr/bin/env bash
# Scores the corpus cases (never held/) and compares them with tests/expected-scores.txt:
# right may rise; wrong and silent stay 0; missed and every unknown may only fall. A better score is
# accepted by writing the new line into tests/expected-scores.txt, which is a reviewed change.
# The corpus folder is the setting DOTELM_CORPUS in mise.toml.
set -euo pipefail
cd "$(dirname "$0")/.."
corpus="${DOTELM_CORPUS:?Set DOTELM_CORPUS in mise.toml to the corpus folder}"
if [ ! -d "$corpus/cases" ]; then
	echo "No corpus cases at $corpus/cases: clone the corpus there or change DOTELM_CORPUS in mise.toml." >&2
	exit 1
fi
program="$PWD/src/DotElm.Cli/bin/Debug/net10.0/dotelm"
now=$(mktemp)
trap 'rm -f "$now"' EXIT
(cd "$corpus" && python3 score.py --jobs 2 --full-jobs 7 --timeout 60 --program "$program" cases/*) |
	grep -E '^\S+ \((quick|full)\)' |
	sed -E 's/ median=.*//' >"$now"
awk '
	function fields(line, into,    parts, n, i, pair) {
		n = split(line, parts, " ")
		for (i = 3; i <= n; i++) { split(parts[i], pair, "="); into[pair[1]] = pair[2] }
	}
	NR == FNR { expected[$1 " " $2] = $0; next }
	{
		key = $1 " " $2
		seen[key] = 1
		if (!(key in expected)) { print "new group " key ": add it to tests/expected-scores.txt"; bad = 1; next }
		delete was; delete now
		fields(expected[key], was); fields($0, now)
		for (name in now) {
			if (name == "right" && now[name] < was[name]) { print key ": right fell from " was[name] " to " now[name]; bad = 1 }
			if ((name == "wrong" || name == "silent") && now[name] != 0) {
				print key ": " name "=" now[name] " (a wrong answer is a prover bug)"; bad = 1
			}
			if ((name == "missed" || name ~ /^unknown/) && now[name] > was[name]) {
				print key ": " name " rose from " was[name] " to " now[name]; bad = 1
			}
			if (now[name] != was[name] && !bad) better = better "\n  " key ": " name " " was[name] " -> " now[name]
		}
	}
	END {
		for (key in expected) if (!(key in seen)) { print "group " key " is missing"; bad = 1 }
		if (better != "") print "Better than tests/expected-scores.txt; record it there:" better
		exit bad
	}' tests/expected-scores.txt "$now"
echo "Scores hold: $(wc -l <"$now") groups."
