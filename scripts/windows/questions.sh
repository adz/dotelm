#!/usr/bin/env bash
# Asks a dotelm what is most likely to go wrong on Windows: scripts/windows/questions.sh FOLDER COMMAND...
# It goes on after a wrong answer, and ends with 1 if there was one. Linux gives the same answers, so it runs there too.
set -uo pipefail
repository="$(cd "$(dirname "$0")/../.." && pwd)"
folder="$1"
shift
command=("$@")
mkdir -p "$folder"
cd "$folder" || exit 2
wrong=0
onWindows=no
case "$(uname -s)" in MINGW* | MSYS*) onWindows=yes ;; esac

# expect NAME CODE TEXT COMMAND...: the command ends with that code, says the text, and tells of no fault of its own.
expect() {
	local name="$1" code="$2" text="$3" ended=0 said
	shift 3
	said="$(timeout 120 "$@" 2>&1)" || ended=$?
	said="${said//$'\r'/}"
	if [ "$ended" = "$code" ] && [[ "$said" == *"$text"* ]] && [[ "$said" != *"Unhandled exception"* ]]; then
		echo "right: $name"
	else
		tell "$name" "ended with $ended, expected $code and \"$text\"" "$said"
	fi
}

# On GitHub a wrong answer is also a message on the page of the run, which everybody can read.
tell() {
	local text="$2"$'\n'"${3:0:3500}"
	wrong=$((wrong + 1))
	printf 'WRONG: %s\n%s\n' "$1" "$text"
	[ "${GITHUB_ACTIONS:-}" != true ] || {
		text="${text//'%'/'%25'}"
		echo "::error title=${WAY:-}: $1::${text//$'\n'/'%0A'}"
	}
}

"${command[@]}" new shop >/dev/null 2>&1 || {
	tell "a new project" "could not be made" "$("${command[@]}" new shop2 2>&1)"
	exit 1
}
copy() { # a copy of the project in another folder
	mkdir -p "$1" && cp -r shop/. "$1"
}
delivery="With delivery: 4700 cents"

expect "a program with arguments" 0 "$delivery" "${command[@]}" run --project shop -- 4200
expect "a type error" 1 "error T001" bash -c 'cp -r shop broken && echo "wrong = 1 + \"a\"" >>broken/src/Order.elm &&
	"$@" check --project broken --alone' _ "${command[@]}"

copy "with spaces"
expect "a folder with spaces" 0 "$delivery" "${command[@]}" run --project "with spaces" -- 4200
copy "Ünïcode 水"
expect "a folder with letters of other languages" 0 "$delivery" "${command[@]}" run --project "Ünïcode 水" -- 4200
long="long/$(printf 'a-long-name-of-a-folder-%s/' 1 2 3 4 5 6 7 8 9 10)shop"
if copy "$long" 2>/dev/null; then
	expect "a path of more than 260 letters" 0 "$delivery" "${command[@]}" run --project "$long" -- 4200
else
	echo "not asked: a path of more than 260 letters, which this system does not make"
fi

copy crlf
find crlf/src crlf/tests -name '*.elm' -exec sed -i 's/$/\r/' {} +
expect "Elm files with the line ends of Windows" 0 "$delivery" "${command[@]}" run --project crlf -- 4200
expect "their tests" 0 "2 passed" "${command[@]}" test --project crlf

copy echoes
cat >echoes/src/Main.elm <<'ELM'
module Main exposing (main)

import Task
import Terminal


main : Terminal.Command
main =
    Terminal.command
        (Terminal.readAll
            |> Task.andThen (\text -> Terminal.write ("é水:" ++ text))
            |> Task.map (\_ -> 0)
        )
ELM
if [ "${WAY:-}" != powershell ]; then
	expect "letters of other languages, in and out" 0 "é水:ü→" \
		bash -c 'printf "ü→" | "$@" run --project echoes' _ "${command[@]}"
fi

expect "a reader that leaves early" 0 "String" \
	bash -c 'set +o pipefail; "$@" docs String | head -n 1' _ "${command[@]}"

several() {
	local running=() one failed=0
	for one in 1 2 3 4 5 6; do
		"${command[@]}" check --project shop --alone >"several-$one.txt" 2>&1 &
		running+=($!)
	done
	for one in "${running[@]}"; do wait "$one" || failed=1; done
	cat several-*.txt
	return "$failed"
}
said="$(several)" && echo "right: six commands at once" || tell "six commands at once" "one of them failed" "$said"

if [ "$onWindows" = yes ]; then
	"${command[@]}" build --project shop --out shop.dll >/dev/null 2>&1
	# shellcheck disable=SC2016 # PowerShell's own variables
	powershell -NoProfile -Command '$held = [IO.File]::Open("$pwd\shop.dll", "Open", "Read", "None")
		New-Item held.txt | Out-Null; Start-Sleep 25; $held.Close()' &
	holder=$!
	for _ in $(seq 50); do [ -e held.txt ] || sleep 0.2; done
	expect "a file that another program holds" 2 "shop.dll" "${command[@]}" build --project shop --out shop.dll
	wait "$holder"
fi

echo "$wrong wrong"
[ "$wrong" = 0 ]
