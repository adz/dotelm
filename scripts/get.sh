#!/usr/bin/env bash
# Installs the newest release of dotelm for this user, without this repository:
#   curl -fsSL https://raw.githubusercontent.com/adz/dotelm/main/scripts/get.sh | bash
# With a package as its argument it installs that one. DOTELM_PREFIX names another folder than ~/.local.
set -euo pipefail

prefix="${DOTELM_PREFIX:-$HOME/.local}"
stop() {
	echo "$1" >&2
	exit 1
}
case "$(uname -sm)" in
"Linux x86_64") name="dotelm-linux-x64.tar.gz" ;;
"Linux aarch64") name="dotelm-linux-arm64.tar.gz" ;;
*) stop "There is no package of dotelm for $(uname -sm). It is for Linux on x64 and arm64, and for Windows." ;;
esac

mkdir -p "$prefix/share/dotelm.new" "$prefix/bin"
package="${1:-}"
if [ -z "$package" ]; then
	told="$(curl -fsSL https://api.github.com/repos/adz/dotelm/releases/latest)" ||
		stop "There is no release of dotelm to download, or no connection."
	# Each file of a release has its name, then its checksum, then its address.
	file="$(tr -d '\n' <<<"$told" | grep -oE "\"name\": *\"$name\".*" || true)"
	checksum="$(grep -oE '"digest": *"sha256:[0-9a-f]{64}"' <<<"$file" | head -n 1 | grep -oE '[0-9a-f]{64}' || true)"
	address="$(grep -oE "https://[^\"]*/$name" <<<"$file" | head -n 1 || true)"
	if [ -z "$checksum" ] || [ -z "$address" ]; then stop "The newest release has no $name with a checksum."; fi
	package="$prefix/share/dotelm.new/$name"
	curl -fsSL --retry 3 -o "$package" "$address"
	echo "$checksum  $package" | sha256sum -c - >/dev/null || stop "The download is damaged. Nothing was installed."
fi
tar -xzf "$package" -C "$prefix/share/dotelm.new"
"$prefix/share/dotelm.new/dotelm/dotelm" --version || stop "Nothing was installed."

cd "$prefix/share"
# Only ever these names, in the folder made above. The old one is there until the new one is complete.
rm -rf ./dotelm.old
if [ -d ./dotelm ]; then mv ./dotelm ./dotelm.old; fi
mv ./dotelm.new/dotelm ./dotelm
rm -rf ./dotelm.new ./dotelm.old
ln -sf ../share/dotelm/dotelm "$prefix/bin/dotelm"

echo "Installed $prefix/bin/dotelm. Try: dotelm new shop"
case ":$PATH:" in
*":$prefix/bin:"*) ;;
*) echo "Put $prefix/bin on your PATH to use it as dotelm." ;;
esac
