#!/bin/sh
# Tests that skip files they saw before look at everything again: before a release, and once a day.
set -eu
seen=$(git rev-parse --path-format=absolute --git-common-dir)/seen-by-tests
mkdir -p "$seen"
for name in grammar formatter-repository formatter-corpus; do : > "$seen/$name"; done
