#!/usr/bin/env bash
# Builds, and runs only the tests that the changes since the last pass can affect (tools/Affected).
set -euo pipefail
cd "$(dirname "$0")/.."
[ "${1:-}" = --no-build ] || dotnet build DotElm.slnx -v q -m:6 -nr:false -p:UseSharedCompilation=false
# The build made it already. Without this the tests make their own, and some of them wait for it longer than they may.
scripts/share-compiler.sh
affected="dotnet tools/Affected/bin/Debug/net10.0/Affected.dll"
tests() {
	dotnet test tests/DotElm.Tests --no-build -v q --logger "console;verbosity=minimal" "$@" \
		-- "xUnit.MaxParallelThreads=$(scripts/tests-at-once.sh)"
}
$affected show
filter=$($affected filter)
case "$filter" in
"") ;;
all) tests ;;
*) tests --filter "$filter" ;;
esac
# Only reached when every test passed.
$affected passed
