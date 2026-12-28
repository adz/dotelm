#!/bin/sh
# How many test classes run side by side: one for every two threads of the processor, as each starts compilers and
# solvers of its own, and never fewer than in xunit.runner.json.
set -eu
half=$(($(nproc) / 2))
if [ "$half" -gt 6 ]; then echo "$half"; else echo 6; fi
