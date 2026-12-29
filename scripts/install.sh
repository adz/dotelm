#!/usr/bin/env bash
# Makes the package from this repository and unpacks it for the current user: the folder ~/.local/share/dotelm, and the
# command in ~/.local/bin. Run it again to update. Give another folder than ~/.local as the first argument.
set -euo pipefail

prefix="$(realpath -m "${1:-$HOME/.local}")"
cd "$(dirname "$0")/.."
scripts/package.sh
case "$(uname -m)" in
aarch64) package="$PWD/artifacts/dotelm-linux-arm64.tar.gz" ;;
*) package="$PWD/artifacts/dotelm-linux-x64.tar.gz" ;;
esac

mkdir -p "$prefix/share/dotelm.new" "$prefix/bin"
tar -xzf "$package" -C "$prefix/share/dotelm.new"
cd "$prefix/share"
# Only ever these names, in the folder made above. The old one is there until the new one is complete.
rm -rf ./dotelm.old
if [ -d ./dotelm ]; then mv ./dotelm ./dotelm.old; fi
mv ./dotelm.new/dotelm ./dotelm
rmdir ./dotelm.new
rm -rf ./dotelm.old
ln -sf ../share/dotelm/dotelm "$prefix/bin/dotelm"

echo "Installed $prefix/bin/dotelm. Try: dotelm new shop"
case ":$PATH:" in
*":$prefix/bin:"*) ;;
*) echo "Put $prefix/bin on your PATH to use it as dotelm." ;;
esac
