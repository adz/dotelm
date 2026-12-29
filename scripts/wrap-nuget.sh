#!/usr/bin/env bash
# Makes the .NET tool in artifacts/nuget from packages that are in artifacts already, for these systems, such as
# `scripts/wrap-nuget.sh linux-x64 win-x64`. What it holds is the folder of each, unchanged. The last line is the
# version.
set -euo pipefail
cd "$(dirname "$0")/.."

if [ $# = 0 ]; then
	echo "usage: scripts/wrap-nuget.sh SYSTEM..., of linux-x64, linux-arm64 and win-x64" >&2
	exit 2
fi
# NuGet keeps every version it has seen, so each has another one.
version="$(sed -n 's:.*<Version>\(.*\)</Version>.*:\1:p' Directory.Build.props)-local.$(date -u +%Y%m%d%H%M%S)"
rm -rf artifacts/nuget-made
mkdir -p artifacts/nuget-made/tools/net10.0 artifacts/nuget-made/any artifacts/nuget
for each in "$@"; do
	if [ "$each" = "win-x64" ]; then
		unzip -q artifacts/dotelm-win-x64.zip -d artifacts/nuget-made/tools/net10.0
	else
		tar -xzf "artifacts/dotelm-$each.tar.gz" -C artifacts/nuget-made/tools/net10.0
	fi
	mv artifacts/nuget-made/tools/net10.0/dotelm "artifacts/nuget-made/tools/net10.0/$each"
done
packages=""
for each in "$@"; do
	program="dotelm"
	if [ "$each" = "win-x64" ]; then program="dotelm.exe"; fi
	cat >"artifacts/nuget-made/tools/net10.0/$each/DotnetToolSettings.xml" <<END
<DotNetCliTool Version="2">
  <Commands><Command Name="dotelm" EntryPoint="$program" Runner="executable" /></Commands>
</DotNetCliTool>
END
	packages="$packages<RuntimeIdentifierPackage RuntimeIdentifier=\"$each\" Id=\"dotelm.$each\" />"
done

cat >artifacts/nuget-made/any/DotnetToolSettings.xml <<END
<DotNetCliTool Version="2">
  <Commands><Command Name="dotelm" /></Commands>
  <RuntimeIdentifierPackages>$packages</RuntimeIdentifierPackages>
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
for each in "$@"; do
	describe "dotelm.$each" DotnetToolRidPackage "tools/net10.0/$each/**" "tools/net10.0/$each"
done
describe dotelm DotnetTool any/DotnetToolSettings.xml tools/any/any
rm -rf artifacts/nuget-made
echo "Made in artifacts/nuget:"
echo "$version"
