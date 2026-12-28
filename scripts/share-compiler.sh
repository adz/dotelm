#!/usr/bin/env bash
# Makes the quick compiler once, beside the command, and gives it to every other build output, which would otherwise
# each make the same one. Its name has the hash of its sources, so another version is never taken for it.
set -euo pipefail
cd "$(dirname "$0")/.."

src/DotElm.Cli/bin/Debug/net10.0/dotelm prepare
made="$PWD/src/DotElm.Cli/bin/Debug/net10.0/libraries/native/made"
for native in tests/*/bin/*/net10.0/libraries/native examples/*/tests/bin/*/net10.0/libraries/native; do
	[ -d "$native" ] || continue
	mkdir -p "$native/made"
	for path in "$made"/compiler-* "$made"/last-*; do
		name="$(basename "$path")"
		if [[ "$name" == *.making ]] || [ -e "$native/made/$name" ]; then continue; fi
		# It gets its name when all of it is there, as when the tool makes it.
		cp --reflink=auto "$path" "$native/made/$name.$$"
		mv "$native/made/$name.$$" "$native/made/$name"
	done
done
