#!/usr/bin/env bash
# Makes dotelm as a .NET tool, in artifacts/nuget, and publishes nothing. It is for this computer, and with --windows
# for Windows too: then copy artifacts/nuget there, and give its folder to `dotnet tool install`. With the folder of a
# project it installs the tool there: its dotnet-tools.json names the version, and `dotnet dotelm` runs it.
set -euo pipefail

windows=""
if [ "${1:-}" = "--windows" ]; then
	windows="win-x64"
	shift
fi
project=""
if [ -n "${1:-}" ]; then project="$(realpath "$1")"; fi
cd "$(dirname "$0")/.."
case "$(uname -m)" in
aarch64) system="linux-arm64" ;;
*) system="linux-x64" ;;
esac
scripts/package.sh
if [ -n "$windows" ]; then scripts/package-windows.sh; fi
made="$(scripts/wrap-nuget.sh "$system" ${windows:+"$windows"} | tee /dev/stderr)"
version="$(tail -n 1 <<<"$made")"

if [ -n "$project" ]; then
	feed="$PWD/artifacts/nuget"
	cd "$project"
	[ -f .config/dotnet-tools.json ] || [ -f dotnet-tools.json ] || dotnet new tool-manifest >/dev/null
	# An older one that the project names is replaced.
	dotnet tool update dotelm --local --version "$version" --allow-downgrade --add-source "$feed"
	dotnet dotelm --version
fi
