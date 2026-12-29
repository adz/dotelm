#!/usr/bin/env bash
# Makes artifacts/dotelm-win-x64.zip on Linux: the folder dotelm with all that it needs on Windows except .NET. It needs
# zig, for the compiler as a program for Windows.
set -euo pipefail
cd "$(dirname "$0")/.."

command -v zig >/dev/null || {
	echo "The package for Windows needs zig: https://ziglang.org/download" >&2
	exit 1
}
[ -x tools/z3/z3.exe ] || scripts/restore-z3.sh windows

rm -rf artifacts/package-windows
mkdir -p artifacts/package-windows
publish() { # the folder, and whether its machine code is made here
	dotnet publish src/DotElm.Cli -c Release -v quiet -nologo -nr:false -o "$PWD/artifacts/package-windows/$1" \
		--runtime win-x64 --self-contained false -p:PublishReadyToRun="$2" -p:SatelliteResourceLanguages=en \
		-p:IncludeSourceRevisionInInformationalVersion=true \
		-p:NuGetLockFilePath=obj/windows.lock.json -p:RestoreLockedMode=false
}
publish dotelm true
# This system cannot load machine code for Windows, so the same tool without it makes what goes into its folder.
publish portable false

echo "Making the compiler, which takes a few minutes."
dotnet artifacts/package-windows/portable/dotelm.dll prepare --for windows
made=artifacts/package-windows/portable/libraries/native/made
mkdir -p artifacts/package-windows/dotelm/libraries/native/made
find "$made" -type f \( -name '*.exe' -o -name 'provided-*' ! -name '*.making' \) \
	-exec cp -t artifacts/package-windows/dotelm/libraries/native/made {} +

cp LICENSE THIRD_PARTY_NOTICES.md artifacts/package-windows/dotelm/
rm -f artifacts/dotelm-win-x64.zip
(cd artifacts/package-windows && python3 -m zipfile -c ../dotelm-win-x64.zip dotelm)
rm -rf artifacts/package-windows
echo "Made artifacts/dotelm-win-x64.zip"
