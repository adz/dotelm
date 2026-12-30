# dotelm from its source, without a network. What it downloads otherwise is in nix/packages.json, which
# scripts/nix-packages.sh writes.
{
  pkgs,
  tools,
  revision,
}:

let
  inherit (pkgs) lib;

  # As they are on nuget.org: the lock files refuse those that Nix has put together again.
  packages = pkgs.linkFarm "dotelm-nuget-packages" (
    map (
      {
        id,
        version,
        hash,
      }:
      {
        name = "${id}.${version}.nupkg";
        path = pkgs.fetchurl {
          name = "${id}.${version}.nupkg";
          url = "https://api.nuget.org/v3-flatcontainer/${id}/${version}/${id}.${version}.nupkg";
          inherit hash;
        };
      }
    ) (lib.importJSON ./packages.json)
  );
in
pkgs.stdenv.mkDerivation {
  pname = "dotelm";
  version = lib.head (
    builtins.match ".*<Version>([^<]*)</Version>.*" (builtins.readFile ../Directory.Build.props)
  );

  # Only what goes into the program, so that a change to a test makes nothing new.
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../Directory.Build.props
      ../Directory.Packages.props
      ../LICENSE
      ../THIRD_PARTY_NOTICES.md
      ../build
      ../docs
      ../global.json
      ../library-signatures
      ../packages
      ../scripts/package.sh
      ../src
      ../templates
      ../test-packages
      ../vendor
      ../verification-signatures
      ../verification-support
    ];
  };

  nativeBuildInputs = [
    pkgs.autoPatchelfHook
    pkgs.makeWrapper
    tools.dotnet
    tools.ftlc
  ];
  buildInputs = [
    pkgs.stdenv.cc.cc.lib
    pkgs.zlib
  ];

  env = {
    DOTNET_CLI_TELEMETRY_OPTOUT = "1";
    DOTNET_NOLOGO = "1";
    DOTNET_NUGET_SIGNATURE_VERIFICATION = "false";
    # What is known to be unsafe is asked on the network, which there is none of.
    NuGetAudit = "false";
    SourceRevisionId = revision;
  };

  configurePhase = ''
    runHook preConfigure
    patchShebangs scripts
    export HOME="$TMPDIR/home" NUGET_PACKAGES="$TMPDIR/packages"
    mkdir -p "$HOME" tools/z3
    ln -s ${tools.z3}/bin/z3 tools/z3/z3
    cat > nuget.config <<END
    <configuration><packageSources><clear /><add key="here" value="${packages}" /></packageSources></configuration>
    END
    # The same two as in scripts/package.sh, which then finds everything in place.
    dotnet restore src/DotElm.Cli --runtime linux-x64 -p:PublishReadyToRun=true \
      -p:NuGetLockFilePath=obj/install.lock.json -p:RestoreLockedMode=false
    dotnet restore src/DotElm.Cli.Client -p:RuntimeIdentifier=linux-x64 \
      -p:NuGetLockFilePath=obj/linux-x64.lock.json -p:RestoreLockedMode=false
    # Two of the packages have compilers in them, made for other systems than NixOS.
    addAutoPatchelfSearchPath "$NUGET_PACKAGES"
    autoPatchelf "$NUGET_PACKAGES"/microsoft.netcore.app.crossgen2.linux-x64 \
      "$NUGET_PACKAGES"/runtime.linux-x64.microsoft.dotnet.ilcompiler/*/tools
    runHook postConfigure
  '';

  buildPhase = ''
    runHook preBuild
    # The compilers in the packages look for these two themselves, and stop without them.
    LD_LIBRARY_PATH=${
      lib.makeLibraryPath [
        tools.icu
        pkgs.openssl
      ]
    } scripts/package.sh
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/share" "$out/bin"
    tar -xzf artifacts/dotelm-linux-x64.tar.gz -C "$out/share"
    # A C compiler of the project's own comes first.
    makeWrapper "$out/share/dotelm/dotelm" "$out/bin/dotelm" \
      --set-default DOTNET_ROOT ${tools.dotnetRuntime}/share/dotnet \
      --suffix PATH : ${lib.makeBinPath [ pkgs.gcc ]}
    runHook postInstall
  '';

  dontStrip = true;

  meta = {
    description = "Elm for .NET and for programs through C, with a prover";
    homepage = "https://github.com/adz/dotelm";
    mainProgram = "dotelm";
    platforms = [ "x86_64-linux" ];
  };
}
