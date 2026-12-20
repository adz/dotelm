#!/usr/bin/env bash
# Downloads the pinned elm-format program beside the tool, out of git (tools/elm-format/ is ignored).
# The checksum pins the exact release; a mismatch means the file was corrupted or tampered with.
set -euo pipefail

version="0.8.8"
archive="elm-format-${version}-linux-x64.tgz"
url="https://github.com/avh4/elm-format/releases/download/${version}/${archive}"
sha256="ee749898a07871e5dcbe7adf77a6c3d95de2fcde2e15de30e4fa7457faf05a71"

cd "$(dirname "$0")/.."
mkdir -p tools/elm-format/.restore

curl -fsSL --retry 3 -o "tools/elm-format/.restore/${archive}" "$url"
echo "${sha256}  tools/elm-format/.restore/${archive}" | sha256sum -c - >/dev/null
tar -xzf "tools/elm-format/.restore/${archive}" --no-same-owner -C tools/elm-format/.restore elm-format
cp tools/elm-format/.restore/elm-format tools/elm-format/elm-format
chmod +x tools/elm-format/elm-format

# The path is fixed and literal on purpose: a variable in an rm command is forbidden here.
rm -rf tools/elm-format/.restore
echo "elm-format ${version} restored to tools/elm-format/elm-format"
