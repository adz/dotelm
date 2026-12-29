#!/usr/bin/env bash
# Makes artifacts/dotelm-linux-x64.tar.gz, or -arm64 on such a computer: the folder dotelm with all that it needs except
# .NET. Whoever unpacks it builds nothing. It runs on Linux systems whose C library is as new as the one here, or newer.
set -euo pipefail
cd "$(dirname "$0")/.."

case "$(uname -sm)" in
"Linux x86_64") system="linux-x64" ;;
"Linux aarch64") system="linux-arm64" ;;
*)
	echo "The package can only be made on Linux, on x64 or arm64." >&2
	exit 1
	;;
esac
[ -x tools/z3/z3 ] || scripts/restore-z3.sh

rm -rf artifacts/package
mkdir -p artifacts/package
# With its machine code made here, a command starts a third faster. That needs packages for this system, which are
# not in the lock files of the repository, so they get files of their own.
dotnet publish src/DotElm.Cli -c Release -v quiet -nologo -nr:false -o "$PWD/artifacts/package/dotelm" \
	--runtime "$system" --self-contained false -p:PublishReadyToRun=true -p:SatelliteResourceLanguages=en \
	-p:IncludeSourceRevisionInInformationalVersion=true \
	-p:NuGetLockFilePath=obj/install.lock.json -p:RestoreLockedMode=false &
tool=$!
dotnet publish src/DotElm.Cli.Client -c Release -v quiet -nologo -nr:false -o "$PWD/artifacts/package/client" \
	-p:RuntimeIdentifier="$system" -p:NuGetLockFilePath="obj/$system.lock.json" -p:RestoreLockedMode=false &
client=$!
wait "$tool"
wait "$client"

echo "Making the compiler, which takes a minute or two."
# These make faster ones than gcc, which also run on every Linux. FTLC is there for x64, and its is the fastest.
if command -v zig >/dev/null || { [ "$system" = "linux-x64" ] && command -v ftlc >/dev/null; }; then
	dotnet artifacts/package/dotelm/dotelm.dll prepare --for "$system"
else
	echo "Without zig or FTLC the package is for systems as new as this one."
	dotnet artifacts/package/dotelm/dotelm.dll prepare
fi
# What the compiler was made with, and marks of who makes one.
find artifacts/package/dotelm/libraries/native/made \( -name 'last-*' -o -name '*.making' \) -delete
# The command: it asks a compiler that runs already, and starts the tool for everything else.
mv artifacts/package/client/dotelm-aot-client artifacts/package/dotelm/dotelm

cp LICENSE THIRD_PARTY_NOTICES.md artifacts/package/dotelm/

tar --owner=0 --group=0 -czf "artifacts/dotelm-$system.tar.gz" -C artifacts/package dotelm
rm -rf artifacts/package
echo "Made artifacts/dotelm-$system.tar.gz"
