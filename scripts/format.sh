#!/usr/bin/env bash
# Runs every pinned formatter for the languages in this repository, vendor/ and build output
# excluded. With --check nothing is written and the script exits 1 when any file is not formatted.
set -euo pipefail

check=false
if [ "${1:-}" = "--check" ]; then check=true; fi

cd "$(dirname "$0")/.."

cli="src/DotElm.Cli/bin/Debug/net10.0/dotelm"

exclude=(
	-not -path './vendor/*' -not -path './tools/install-test/*' -not -path './build/*'
	-not -path '*/bin/*' -not -path '*/obj/*' -not -path './.git/*' -not -path './.devenv*'
)

mapfile -t fsharp < <(find . -name '*.fs' "${exclude[@]}" | sort)
mapfile -t csharp < <(find . -name '*.cs' "${exclude[@]}" | sort)
mapfile -t python < <(find . -name '*.py' "${exclude[@]}" | sort)
mapfile -t shell < <(find . -name '*.sh' "${exclude[@]}" | sort)
mapfile -t elm < <(find . -name '*.elm' "${exclude[@]}" | sort)

# Elm is formatted by the tool itself, and one from before the last change can want another layout.
dotnet build src/DotElm.Cli/DotElm.Cli.fsproj -v q -m:6 -nr:false -p:UseSharedCompilation=false \
	-p:AxialGuardrailsMode=Full -warnaserror >/dev/null

if $check; then
	dotnet fantomas --check "${fsharp[@]}"
	dotnet csharpier check .
	ruff format --check "${python[@]}"
	for file in "${shell[@]}"; do shfmt -d "$file" >/dev/null; done
	"$cli" format --check "${elm[@]}"
else
	dotnet fantomas "${fsharp[@]}"
	dotnet csharpier format .
	ruff format "${python[@]}"
	shfmt -w "${shell[@]}"
	"$cli" format "${elm[@]}"
fi
