#!/usr/bin/env bash
# Downloads the pinned z3 program beside the tool, out of git (tools/z3/ is ignored). With `windows`
# that is the one for a package that runs there.
# The checksum pins the exact release; a mismatch means the file was corrupted or tampered with.
set -euo pipefail

version="4.16.0"
# For Linux it comes from z3's package for Python, which is made for older systems than the program by itself.
case "${1:-$(uname -m)}" in
x86_64)
	name="z3_solver-${version}.0-py3-none-manylinux_2_27_x86_64.whl"
	inside="z3_solver-${version}.0.data/data/bin/z3"
	sha256="afae2551f795670f0522cfce82132d129c408a2694adff71eb01ba0f2ece44f9"
	;;
aarch64)
	name="z3_solver-${version}.0-py3-none-manylinux_2_38_aarch64.whl"
	inside="z3_solver-${version}.0.data/data/bin/z3"
	sha256="358648c3b5ef82b9ec9a25711cf4fc498c7881f03a9f4a2ea6ffa9304ca65d94"
	;;
windows)
	name="z3-${version}-x64-win.zip"
	inside="z3-${version}-x64-win/bin/z3.exe"
	sha256="de4d813e47202394a093547dbdb5699ee076529aa853463e007539775cd7e836"
	;;
*)
	echo "usage: scripts/restore-z3.sh [windows], on Linux on x64 or arm64" >&2
	exit 2
	;;
esac
url="https://github.com/Z3Prover/z3/releases/download/z3-${version}/${name}"
program="$(basename "$inside")"

cd "$(dirname "$0")/.."
mkdir -p tools/z3/.restore

curl -fsSL --retry 3 -o "tools/z3/.restore/${name}" "$url"
echo "${sha256}  tools/z3/.restore/${name}" | sha256sum -c - >/dev/null
unzip -q -o "tools/z3/.restore/${name}" "${inside}" -d tools/z3/.restore
cp "tools/z3/.restore/${inside}" "tools/z3/${program}"
chmod +x "tools/z3/${program}"

# The path is fixed and literal on purpose: a variable in an rm command is forbidden here.
rm -rf tools/z3/.restore
echo "z3 ${version} restored to tools/z3/${program}"
