#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "${BASH_SOURCE[0]}")"
export DOTNET_TieredCompilation=0
export DOTNET_CLI_TELEMETRY_OPTOUT=1
mkdir -p results
# Only this experiment's disposable assemblies; no other worktree is touched.
rm -rf artifacts
mkdir artifacts
: > results/commands.log
lscpu > results/machine.txt
uname -srmo >> results/machine.txt
dotnet --version >> results/machine.txt
dotnet build Trial.fsproj -c Release -v q -m:1 -nr:false -p:UseSharedCompilation=false
verifier=.tools/.store/dotnet-ilverify/10.0.0/dotnet-ilverify/10.0.0/tools/net10.0/any/ILVerify.dll
if [[ ! -f "$verifier" ]]; then
    dotnet tool install dotnet-ilverify --version 10.0.0 --tool-path .tools --verbosity quiet
fi
dotnet bin/Release/net10.0/Trial.dll --test
printf 'kind,backend,program,run,ms,bytes\n' > results/cold.csv
# Each observation starts a new process; each generator is the first generator used.
# Never launch another dotnet while one is running: the PATH wrapper owns the lock.
for run in $(seq 0 19); do
    for size in 1000 10000; do
        for offset in 0 1; do
            backend=$(((run + offset) % 2))
            dotnet bin/Release/net10.0/Trial.dll --cold "$backend" "$size" "$run" >> results/cold.csv 2>> results/commands.log
        done
    done
done
dotnet bin/Release/net10.0/Trial.dll
runtime=$(dotnet --list-runtimes | awk '$1 == "Microsoft.NETCore.App" {gsub(/\[|\]/,"",$3); print $3 "/" $2}' | tail -1)
# All IL emission paths save by content hash, outside measurement intervals. Identical
# bytes need verifying only once, including the 200 repeated reloads and cold processes.
dotnet "$verifier" 'artifacts/IL-*.dll' -s System.Private.CoreLib -r "$runtime/*.dll" --statistics > results/ilverify.txt
python3 report.py
# Rebuildable output is not part of the result; conserve disk in this worktree.
rm -rf artifacts bin obj reference/bin reference/obj .tools
printf 'Results: experiments/backend/RESULTS.md\n'
