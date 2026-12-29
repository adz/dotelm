#!/usr/bin/env bash
# Downloads the pinned z3 program beside the tool, out of git (tools/z3/ is ignored). With `windows`
# that is the one for a package that runs there.
# The checksum pins the exact release; a mismatch means the file was corrupted or tampered with.
set -euo pipefail

version="4.16.0"
case "${1:-}" in
"")
	name="z3-${version}-x64-glibc-2.39"
	program="z3"
	sha256="7288c49a5bd6dbafd7b0b0d1f65956b91672da24b08f09242919af159be3418e"
	;;
windows)
	name="z3-${version}-x64-win"
	program="z3.exe"
	sha256="de4d813e47202394a093547dbdb5699ee076529aa853463e007539775cd7e836"
	;;
*)
	echo "usage: scripts/restore-z3.sh [windows]" >&2
	exit 2
	;;
esac
url="https://github.com/Z3Prover/z3/releases/download/z3-${version}/${name}.zip"

cd "$(dirname "$0")/.."
mkdir -p tools/z3/.restore

curl -fsSL --retry 3 -o "tools/z3/.restore/${name}.zip" "$url"
echo "${sha256}  tools/z3/.restore/${name}.zip" | sha256sum -c - >/dev/null
unzip -q -o "tools/z3/.restore/${name}.zip" "${name}/bin/${program}" -d tools/z3/.restore
cp "tools/z3/.restore/${name}/bin/${program}" "tools/z3/${program}"
chmod +x "tools/z3/${program}"

# The path is fixed and literal on purpose: a variable in an rm command is forbidden here.
rm -rf tools/z3/.restore
echo "z3 ${version} restored to tools/z3/${program}"
