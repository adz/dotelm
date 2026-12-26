#!/usr/bin/env bash
# Installs into a folder of its own and uses the installed command on a new project, without dotnet on the PATH.
set -euo pipefail
cd "$(dirname "$0")/.."

mkdir -p tools/install-test
rm -rf tools/install-test/home tools/install-test/work
scripts/install.sh tools/install-test/home >/dev/null
mkdir tools/install-test/work
cd tools/install-test/work

dotelm() { env -i HOME="$HOME" PATH="/usr/bin:/bin" ../home/bin/dotelm "$@"; }
dotelm new shop >/dev/null
answer="$(dotelm run --project shop -- 4200)"
[ "$answer" = "With delivery: 4700 cents" ] || {
	echo "The installed dotelm answered: $answer" >&2
	exit 1
}
# The quick compiler made it.
dotelm build --project shop --main Main.main --out shop.dll --timings 2>&1 | grep -q "the compiler in Elm" || {
	echo "The installed dotelm has no quick compiler" >&2
	exit 1
}
dotelm new tank --control >/dev/null
dotelm effects --project tank | grep -q IPlant
dotelm check --project shop
