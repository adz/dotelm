#!/usr/bin/env bash
# Downloads the pinned z3 program beside the tool, out of git (tools/z3/ is ignored).
# The checksum pins the exact release; a mismatch means the file was corrupted or tampered with.
set -euo pipefail

version="4.16.0"
archive="z3-${version}-x64-glibc-2.39.zip"
url="https://github.com/Z3Prover/z3/releases/download/z3-${version}/${archive}"
sha256="7288c49a5bd6dbafd7b0b0d1f65956b91672da24b08f09242919af159be3418e"

cd "$(dirname "$0")/.."
mkdir -p tools/z3/.restore

curl -fsSL --retry 3 -o "tools/z3/.restore/${archive}" "$url"
echo "${sha256}  tools/z3/.restore/${archive}" | sha256sum -c - >/dev/null
unzip -q -o "tools/z3/.restore/${archive}" "z3-${version}-x64-glibc-2.39/bin/z3" -d tools/z3/.restore
cp "tools/z3/.restore/z3-${version}-x64-glibc-2.39/bin/z3" tools/z3/z3
chmod +x tools/z3/z3

# The path is fixed and literal on purpose: a variable in an rm command is forbidden here.
rm -rf tools/z3/.restore
echo "z3 ${version} restored to tools/z3/z3"
