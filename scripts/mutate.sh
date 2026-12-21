#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
export TERMACY_MUTATION_FULL=1
export TERMACY_MUTATION_COUNT=2000
export TERMACY_MUTATION_SEED=217
export TERMACY_MUTATION_OUTPUT="${TMPDIR:-/tmp}/termacy-mutation-run"
while [ "$#" -gt 0 ]; do
	case "$1" in
	--sample)
		export TERMACY_MUTATION_FULL=0
		export TERMACY_MUTATION_COUNT=50
		shift
		;;
	--count | --seed | --output)
		if [ "$#" -lt 2 ]; then echo "Missing value for $1" >&2; exit 2; fi
		case "$1" in
		--count) export TERMACY_MUTATION_COUNT="$2" ;;
		--seed) export TERMACY_MUTATION_SEED="$2" ;;
		--output) export TERMACY_MUTATION_OUTPUT="$2" ;;
		esac
		shift 2
		;;
	*) echo "Usage: mise run mutate -- [--sample] [--count 1..2000] [--seed NUMBER] [--output DIR]" >&2; exit 2 ;;
	esac
done
runner="${TERMACY_DOTNET:-dotnet}"
if [ -z "${TERMACY_DOTNET:-}" ] && [ -x /home/adam/projects/scratch/axial-coord/limits/bin/dotnet ]; then
	runner=/home/adam/projects/scratch/axial-coord/limits/bin/dotnet
fi
status=0
"$runner" test tests/Termacy.Elm.Tests -v q -m:1 -nr:false -p:UseSharedCompilation=false --filter 'FullyQualifiedName~MutationTests.seeded mutations' || status=$?
if [ -f "$TERMACY_MUTATION_OUTPUT/results.jsonl" ]; then
	echo "Per-project/kind scores, weak spots and slowest mutants: $TERMACY_MUTATION_OUTPUT/summary.md"
fi
exit "$status"
