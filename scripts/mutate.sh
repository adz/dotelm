#!/usr/bin/env bash
# Mutation testing of the prover on its fixture projects: exits 1 if any project shows a prover bug.
# Usage: mise run mutate -- [--count N] [--seed N] [--full] [PROJECT ...]
set -euo pipefail
cd "$(dirname "$0")/.."
options=()
projects=()
while [ "$#" -gt 0 ]; do
	case "$1" in
	--count | --seed)
		options+=("$1" "$2")
		shift 2
		;;
	--full)
		options+=("$1")
		shift
		;;
	*)
		projects+=("$1")
		shift
		;;
	esac
done
if [ "${#projects[@]}" -eq 0 ]; then
	projects=(tests/Termacy.Elm.Tests/fixtures/mutation/*/)
fi
dotnet build src/Termacy.Elm.Cli -v q -m:1 -nr:false -p:UseSharedCompilation=false
status=0
for project in "${projects[@]}"; do
	echo "== $project"
	dotnet src/Termacy.Elm.Cli/bin/Debug/net10.0/termacy-elm.dll mutate --project "$project" "${options[@]}" || status=1
done
exit "$status"
