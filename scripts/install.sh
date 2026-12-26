#!/usr/bin/env bash
# Installs dotelm from this repository for the current user: the tool in ~/.local/share/dotelm and the command in
# ~/.local/bin. Run it again to update. Give another folder than ~/.local as the first argument.
set -euo pipefail

prefix="$(realpath -m "${1:-$HOME/.local}")"
cd "$(dirname "$0")/.."

[ -x tools/z3/z3 ] || scripts/restore-z3.sh
[ -x tools/elm-format/elm-format ] || scripts/restore-elm-format.sh

# The folder with the .NET that runs this, so that the command works in folders where another one is chosen.
runtime="$(dotnet --list-runtimes | sed -n 's/^Microsoft\.NETCore\.App 10\..*\[\(.*\)\]$/\1/p' | tail -1)"
[ -n "$runtime" ] || {
	echo "dotelm needs .NET 10, and dotnet has no such runtime." >&2
	exit 1
}
dotnet_root="$(dirname "$(dirname "$runtime")")"

mkdir -p "$prefix/share" "$prefix/bin"
# Only ever these two names, in the folder made above. The old one is there until the new one is complete.
(cd "$prefix/share" && rm -rf ./dotelm.new ./dotelm.old)
# With its machine code made here, a command starts a third faster. That needs packages for this system, which are
# not in the lock files of the repository, so they get files of their own.
dotnet publish src/DotElm.Cli -c Release -v quiet -nologo -nr:false -o "$prefix/share/dotelm.new" \
	--use-current-runtime --self-contained false -p:PublishReadyToRun=true \
	-p:NuGetLockFilePath=obj/install.lock.json -p:RestoreLockedMode=false
(
	cd "$prefix/share"
	if [ -d ./dotelm ]; then mv ./dotelm ./dotelm.old; fi
	mv ./dotelm.new ./dotelm
	rm -rf ./dotelm.old
)

cat >"$prefix/bin/dotelm.new" <<END
#!/bin/sh
export DOTNET_ROOT='$dotnet_root'
PATH="\$DOTNET_ROOT:\$PATH" exec "\$DOTNET_ROOT/dotnet" '$prefix/share/dotelm/dotelm.dll' "\$@"
END
chmod +x "$prefix/bin/dotelm.new"
mv "$prefix/bin/dotelm.new" "$prefix/bin/dotelm"

# Without a C compiler everything works, only slower.
if [ "$(uname)" = Linux ]; then
	echo "Making the quick compiler, which takes a minute or two."
	"$prefix/bin/dotelm" prepare || echo "Programs are built by the slower compiler until dotelm prepare works." >&2
fi

echo "Installed $prefix/bin/dotelm. Try: dotelm new shop"
case ":$PATH:" in
*":$prefix/bin:"*) ;;
*) echo "Put $prefix/bin on your PATH to use it as dotelm." ;;
esac
