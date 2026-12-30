#!/usr/bin/env bash
# The filter for `dotnet test` of one part of the tests. The classes of a part are in the variable with its name, and
# `rest` has all tests of no other part, so that none is left out. The workflow of a release has the variables.
set -euo pipefail

named() { # named CLASSES BEFORE BETWEEN
  local filter="" name
  for name in $1; do filter="$filter${filter:+$3}FullyQualifiedName$2.$name."; done
  echo "$filter"
}

if [ "$1" = rest ]; then
  named "$first $second $third $native" '!~' '&'
else
  named "${!1}" '~' '|'
fi
