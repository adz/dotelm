#!/usr/bin/env bash
# Everything, cheapest first, stopping at the first failure. Its speed limits need the machine to itself.
set -euo pipefail
cd "$(dirname "$0")/.."

scripts/format.sh --check
dotnet build tools/Readability -v q -m:1 -nr:false
dotnet tools/Readability/bin/Debug/net10.0/Readability.dll --self-test
dotnet tools/Readability/bin/Debug/net10.0/Readability.dll --check . tools/readability-exceptions.json
dotnet build DotElm.slnx -v q -m:1 -nr:false -p:UseSharedCompilation=false -p:AxialGuardrailsMode=Full -warnaserror
scripts/forget-seen.sh
dotnet test DotElm.slnx --no-build --no-restore -v q -m:1 -nr:false --logger "console;verbosity=minimal"
scripts/scores.sh
dotnet build tests/DotElm.Speed -c Release -v q -m:1 -nr:false -p:UseSharedCompilation=false -warnaserror
dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll
dotnet tests/DotElm.Speed/bin/Release/net10.0/DotElm.Speed.dll memory
scripts/test-install.sh
