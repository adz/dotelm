#!/usr/bin/env bash
# Everything, cheapest first, stopping at the first failure. Its speed limits need the machine to itself.
set -euo pipefail
cd "$(dirname "$0")/.."

scripts/format.sh --check
dotnet build tools/Readability -v q -m:6 -nr:false
dotnet tools/Readability/bin/Debug/net10.0/Readability.dll --self-test
dotnet tools/Readability/bin/Debug/net10.0/Readability.dll --check . tools/readability-exceptions.json
dotnet build DotElm.slnx -v q -m:6 -nr:false -p:UseSharedCompilation=false -p:AxialGuardrailsMode=Full -warnaserror
scripts/share-compiler.sh
# Installing mostly waits for a C compiler on one core, so it goes on beside the tests, but not beside the speed limits.
installed=$(mktemp)
scripts/test-install.sh >"$installed" 2>&1 &
installing=$!
trap 'kill "$installing" 2>/dev/null || true; rm -f "$installed"' EXIT
scripts/forget-seen.sh
dotnet test DotElm.slnx --no-build --no-restore -v q -m:1 -nr:false --logger "console;verbosity=minimal" \
	-- "xUnit.MaxParallelThreads=$(scripts/tests-at-once.sh)"
scripts/scores.sh
wait "$installing" || {
	cat "$installed" >&2
	exit 1
}
dotnet build tests/DotElm.Speed -c Release -v q -m:6 -nr:false -p:UseSharedCompilation=false -warnaserror
scripts/share-compiler.sh
dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll
dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll memory
