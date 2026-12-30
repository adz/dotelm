#!/usr/bin/env bash
# Writes nix/packages.json: the .NET packages that nix/package.nix needs, with the hash of each. It downloads them all.
# Run it when a version in Directory.Packages.props or the .NET SDK changes.
set -euo pipefail
cd "$(dirname "$0")/.."

export NUGET_PACKAGES="$PWD/artifacts/nix-packages"
rm -rf ./artifacts/nix-packages
# The same two as in nix/package.nix.
dotnet restore src/DotElm.Cli --force -v quiet --runtime linux-x64 -p:PublishReadyToRun=true \
	-p:NuGetLockFilePath=obj/install.lock.json -p:RestoreLockedMode=false
dotnet restore src/DotElm.Cli.Client --force -v quiet -p:RuntimeIdentifier=linux-x64 \
	-p:NuGetLockFilePath=obj/linux-x64.lock.json -p:RestoreLockedMode=false
{
	separator="["
	for package in artifacts/nix-packages/*/*/*.nupkg; do
		version="$(basename "$(dirname "$package")")"
		id="$(basename "$(dirname "$(dirname "$package")")")"
		hash="$(openssl dgst -sha256 -binary "$package" | base64)"
		printf '%s\n  { "id": "%s", "version": "%s", "hash": "sha256-%s" }' "$separator" "$id" "$version" "$hash"
		separator=","
	done
	printf '\n]\n'
} >artifacts/nix-packages.json
mv artifacts/nix-packages.json nix/packages.json
rm -rf ./artifacts/nix-packages
echo "Wrote nix/packages.json"
