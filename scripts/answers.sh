#!/usr/bin/env bash
# Asks a dotelm what people ask one, in a new folder, and prints the answers: scripts/answers.sh FOLDER COMMAND...
# Those of a package have to be the same on each system.
set -euo pipefail
repository="$(cd "$(dirname "$0")/.." && pwd)"
folder="$1"
shift
mkdir -p "$folder"
cd "$folder"
command=("$@")

ask() {
	local code=0 said
	said="$("${command[@]}" "$@" 2>&1)" || code=$?
	printf '%s\n' "dotelm $*" "${said//$'\r'/}" "ends with $code" ""
}
ask new shop
ask check --project shop --alone
ask test --project shop
ask run --project shop -- 4200
ask build --project shop --out shop.dll
cp -r "$repository/tests/DotElm.Tests/fixtures/answers/meter3" .
ask prove --project meter3
ask docs String.fromInt
ask new tank --template control_example
echo 'wrong = 1 + "a"' >>shop/src/Order.elm
ask check --project shop --alone
