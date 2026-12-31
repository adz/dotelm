#!/usr/bin/env bash
# Builds, and runs only the tests that the changes since the last pass can affect (tools/Affected).
set -euo pipefail
cd "$(dirname "$0")/.."
[ "${1:-}" = --no-build ] || dotnet build DotElm.slnx -v q -m:6 -nr:false -p:UseSharedCompilation=false
# The build made it already. Without this the tests make their own, and some of them wait for it longer than they may.
scripts/share-compiler.sh
affected="dotnet tools/Affected/bin/Debug/net10.0/Affected.dll"
results=$(mktemp -d)
trap 'rm -rf "$results"' EXIT
tests() {
	dotnet test tests/DotElm.Tests --no-build -v q --logger "console;verbosity=minimal" "$@" \
		--logger "trx;LogFileName=all.trx" --results-directory "$results" \
		-- "xUnit.MaxParallelThreads=$(scripts/tests-at-once.sh)" || {
		# What passed is remembered, so next time only the rest runs.
		[ ! -e "$results/all.trx" ] || $affected passed "$results/all.trx"
		exit 1
	}
}
filter=$($affected filter)
case "$filter" in
"") ;;
all) tests ;;
*) tests --filter "$filter" ;;
esac
# Only reached when every test passed.
$affected passed
