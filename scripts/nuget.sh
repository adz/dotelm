#!/usr/bin/env bash
# Makes dotelm as a .NET tool for this computer, in artifacts/nuget, and publishes nothing. With the folder of a project
# it installs the tool there: its dotnet-tools.json names the version, and `dotnet dotelm` runs it.
set -euo pipefail

project=""
if [ -n "${1:-}" ]; then project="$(realpath "$1")"; fi
cd "$(dirname "$0")/.."
case "$(uname -m)" in
aarch64) system="linux-arm64" ;;
*) system="linux-x64" ;;
esac
[ -n "${DOTELM_KEEP_PACKAGE:-}" ] || scripts/package.sh

# NuGet keeps every version it has seen, so each has another one.
version="$(sed -n 's:.*<Version>\(.*\)</Version>.*:\1:p' Directory.Build.props)-local.$(date -u +%Y%m%d%H%M%S)"
rm -rf artifacts/nuget-made
mkdir -p "artifacts/nuget-made/tools/net10.0" artifacts/nuget-made/any artifacts/nuget
tar -xzf "artifacts/dotelm-$system.tar.gz" -C artifacts/nuget-made/tools/net10.0
mv artifacts/nuget-made/tools/net10.0/dotelm "artifacts/nuget-made/tools/net10.0/$system"

cat >"artifacts/nuget-made/tools/net10.0/$system/DotnetToolSettings.xml" <<END
<DotNetCliTool Version="2">
  <Commands><Command Name="dotelm" EntryPoint="dotelm" Runner="executable" /></Commands>
</DotNetCliTool>
END
cat >artifacts/nuget-made/any/DotnetToolSettings.xml <<END
<DotNetCliTool Version="2">
  <Commands><Command Name="dotelm" /></Commands>
  <RuntimeIdentifierPackages>
    <RuntimeIdentifierPackage RuntimeIdentifier="$system" Id="dotelm.$system" />
  </RuntimeIdentifierPackages>
</DotNetCliTool>
END
cat >artifacts/nuget-made/empty.csproj <<END
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <EnableDefaultItems>false</EnableDefaultItems>
    <IncludeBuildOutput>false</IncludeBuildOutput>
    <NoBuild>true</NoBuild>
    <NoDefaultExcludes>true</NoDefaultExcludes>
    <RestorePackagesWithLockFile>false</RestorePackagesWithLockFile>
    <NoWarn>NU5128;NU5100</NoWarn>
  </PropertyGroup>
</Project>
END
describe() { # the name, its kind, and the files with their place
	cat >"artifacts/nuget-made/$1.nuspec" <<END
<package>
  <metadata>
    <id>$1</id>
    <version>$version</version>
    <authors>dotelm</authors>
    <description>A compiler for Elm that makes .NET assemblies, with a prover.</description>
    <license type="expression">Apache-2.0</license>
    <packageTypes><packageType name="$2" /></packageTypes>
  </metadata>
  <files><file src="$3" target="$4" /></files>
</package>
END
	# Only through a project does NuGet take files such as .gitignore, which new projects get.
	dotnet pack artifacts/nuget-made/empty.csproj -o artifacts/nuget -v quiet -nologo -p:NuspecFile="$1.nuspec"
}
describe "dotelm.$system" DotnetToolRidPackage 'tools/**' tools
describe dotelm DotnetTool any/DotnetToolSettings.xml tools/any/any
rm -rf artifacts/nuget-made
echo "Made version $version in artifacts/nuget"

if [ -n "$project" ]; then
	feed="$PWD/artifacts/nuget"
	cd "$project"
	[ -f .config/dotnet-tools.json ] || [ -f dotnet-tools.json ] || dotnet new tool-manifest >/dev/null
	# An older one that the project names is replaced.
	dotnet tool update dotelm --local --version "$version" --allow-downgrade --add-source "$feed"
	dotnet dotelm --version
fi
