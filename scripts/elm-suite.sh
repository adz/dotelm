#!/usr/bin/env bash
# Runs the 1,547 programs of the public Elm test suite, and compares what differs with tools/ElmSuite/differences.txt:
# scripts/elm-suite.sh [--dotelm FILE] [PART-OF-A-NAME]. Without --dotelm it is the one of this repository.
# The suite is kept in the cache of the user. Git checks that it is the very commit below.
set -euo pipefail

commit="740bcf6a8051a2aa939345391109b51eeab27400"
url="https://github.com/eco-lang/elm-test-suite"

dotelm=""
if [ "${1:-}" = "--dotelm" ]; then
	dotelm="$(realpath "$2")"
	shift 2
fi
cd "$(dirname "$0")/.."

suite="${XDG_CACHE_HOME:-$HOME/.cache}/dotelm/elm-test-suite/$commit"
if [ ! -d "$suite" ]; then
	mkdir -p "$(dirname "$suite")"
	# It gets its name when all of it is there.
	made="$(mktemp -d "$suite.XXXXXX")"
	git -C "$made" init -q
	git -C "$made" sparse-checkout set --no-cone /tests/ /LICENSE
	git -C "$made" fetch -q --depth 1 --filter=blob:none "$url" "$commit"
	git -C "$made" -c advice.detachedHead=false checkout -q "$commit"
	mv -T "$made" "$suite"
fi

if [ -z "$dotelm" ]; then
	dotnet build src/DotElm.Cli -v q -m:6 -nr:false -p:UseSharedCompilation=false
	dotelm="$PWD/src/DotElm.Cli/bin/Debug/net10.0/dotelm"
fi
# The first program would wait for the compiler, and the others with it.
"$dotelm" prepare
dotnet build tools/ElmSuite -v q -nr:false
run="tools/ElmSuite/bin/Debug/net10.0/ElmSuite.dll"
dotnet "$run" --self-test
dotnet "$run" "$dotelm" "$suite" tools/ElmSuite/differences.txt "$@"
