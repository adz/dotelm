#!/usr/bin/env bash
# Installs into a folder of its own and uses the installed command on a new project, without dotnet on the PATH.
set -euo pipefail
cd "$(dirname "$0")/.."

mkdir -p tools/install-test/home
chmod -R u+w tools/install-test/home
rm -rf tools/install-test/home tools/install-test/work
scripts/install.sh tools/install-test/home >/dev/null
# As in a folder for all users, such as /opt.
chmod -R a-w tools/install-test/home/share/dotelm
mkdir tools/install-test/work
cd tools/install-test/work

# The PATH of this computer, where a folder with dotnet in it is replaced by links to everything else in it.
path=""
IFS=: read -ra folders <<<"$PATH"
for number in "${!folders[@]}"; do
	folder="${folders[$number]}"
	if [ -e "$folder/dotnet" ]; then
		mkdir -p "$PWD/without-dotnet/$number"
		find -L "$folder" -maxdepth 1 -type f ! -name dotnet -exec ln -s -t "$PWD/without-dotnet/$number" {} +
		folder="$PWD/without-dotnet/$number"
	fi
	path="$path${path:+:}$folder"
done
if (PATH="$path" && command -v dotnet) >/dev/null; then
	echo "dotnet is still on the PATH of this test" >&2
	exit 1
fi

sdk="$(dirname "$(dotnet --list-sdks | tail -1 | sed 's/.*\[\(.*\)\]/\1/')")"
# The command finds .NET where it usually is. That of Nix is in no such place, so there it is told, as its message asks.
told=()
case "$sdk" in /nix/*) told=(DOTNET_ROOT="$sdk") ;; esac
dotelm() { env -i HOME="$HOME" PATH="$path" "${told[@]}" ../home/bin/dotelm "$@"; }
dotelm new shop >/dev/null
answer="$(dotelm run --project shop -- 4200)"
[ "$answer" = "With delivery: 4700 cents" ] || {
	echo "The installed dotelm answered: $answer" >&2
	exit 1
}
# Whoever made a project can change it, also when nobody can change dotelm.
echo >>shop/src/Order.elm
# The quick compiler made it.
dotelm build --project shop --main Main.main --out shop.dll --timings 2>&1 | grep -q "the compiler in Elm" || {
	echo "The installed dotelm has no quick compiler" >&2
	exit 1
}
# A control project has .NET code of its own, which only an SDK can build.
dotelm new tank --template control_example >/dev/null
env -i HOME="$HOME" PATH="$path" DOTNET_ROOT="$sdk" ../home/bin/dotelm effects --project tank | grep -q IPlant
dotelm check --project shop

# What it leaves would be read by the tools that look through the whole repository.
cd ../../..
chmod -R u+w tools/install-test/home
rm -rf tools/install-test/home tools/install-test/work
