#!/usr/bin/env bash
# Uses artifacts/dotelm-win-x64.zip under Wine, with Microsoft's .NET for Windows. What it says has to be what the
# dotelm of this repository says here. `dotnet build` and scripts/package-windows.sh come first.
set -euo pipefail
cd "$(dirname "$0")/.."

command -v wine >/dev/null || {
	echo "This needs Wine: https://www.winehq.org" >&2
	exit 1
}
version="10.0.16"
sha256="860dbfb87414ca8950ada0b482ece4483fe383bf1ff9e34ddf1194bb72ca2e54"
# Not in the repository: Wine makes a link to the whole disk there, which tools that read all files would follow.
folder="${XDG_CACHE_HOME:-$HOME/.cache}/dotelm/windows-test"
dotnet="$folder/dotnet-$version"
if [ ! -e "$dotnet/dotnet.exe" ]; then
	mkdir -p "$dotnet"
	curl -fsSL --retry 3 -o "$folder/dotnet.zip" \
		"https://builds.dotnet.microsoft.com/dotnet/aspnetcore/Runtime/$version/aspnetcore-runtime-$version-win-x64.zip"
	echo "$sha256  $folder/dotnet.zip" | sha256sum -c - >/dev/null
	unzip -q -o "$folder/dotnet.zip" -d "$dotnet"
fi
mkdir -p "$folder"
fresh() {
	# Only ever these names, in the folder made above.
	(
		cd "$folder"
		[ ! -d ./installed ] || chmod -R u+w ./installed
		rm -rf ./installed ./work
	)
}
fresh
mkdir -p "$folder/installed" "$folder/work/windows" "$folder/work/linux"
unzip -q artifacts/dotelm-win-x64.zip -d "$folder/installed"
# As in a folder where only an administrator can write.
chmod -R a-w "$folder/installed/dotelm"

export WINEPREFIX="$folder/prefix" WINEDEBUG=-all DOTNET_ROOT_X64="Z:$dotnet"
# Without these two Wine does not offer to install its own .NET. Microsoft's needs them, so that is only for this step.
[ -d "$WINEPREFIX" ] || WINEDLLOVERRIDES="mscoree,mshtml=" wineboot --init >/dev/null 2>&1
there() {
	(cd "$folder/work/windows" && timeout 120 wine "$folder/installed/dotelm/dotelm.exe" "$@" 2>&1 | tr -d '\r')
}
here="$PWD/src/DotElm.Cli/bin/Debug/net10.0/dotelm.dll"
here() { (cd "$folder/work/linux" && env -u DOTNET_ROOT_X64 dotnet "$here" "$@" 2>&1); }

same() {
	local windows linux
	windows="$(there "$@")" || true
	linux="$(here "$@")" || true
	[ -n "$linux" ] && [ "$windows" = "$linux" ] || {
		printf 'dotelm %s\nsays on Windows:\n%s\nand here:\n%s\n' "$*" "$windows" "$linux" >&2
		exit 1
	}
	echo "The same: dotelm $*"
}
there new shop
here new shop >/dev/null
for system in windows linux; do cp -r tests/DotElm.Tests/fixtures/answers/meter3 "$folder/work/$system/"; done
same check --project shop --alone
same test --project shop
same run --project shop -- 4200
same prove --project meter3
same docs String.fromInt
for system in windows linux; do echo 'wrong = 1 + "a"' >>"$folder/work/$system/shop/src/Order.elm"; done
same check --project shop --alone

# It may have ended by itself.
wineserver --kill || true
fresh
