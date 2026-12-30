# The programs that this repository needs in one version and no other. devenv.nix and flake.nix take them from here.
{ pkgs, nixpkgs-dotnet }:

rec {
  # Another z3 proves other things, so this is the very release that scripts/restore-z3.sh downloads.
  z3 = pkgs.stdenv.mkDerivation rec {
    pname = "z3";
    version = "5.5.0";
    src = pkgs.fetchurl {
      url = "https://github.com/Z3Prover/z3/releases/download/z3-${version}/z3_solver-${version}.0-py3-none-manylinux_2_27_x86_64.whl";
      sha256 = "fd14a8733748c4e5a6f8aa458ab592753436c97ee0900a17bcfd6f618bc7d060";
    };
    nativeBuildInputs = [
      pkgs.autoPatchelfHook
      pkgs.unzip
    ];
    buildInputs = [ pkgs.stdenv.cc.cc.lib ];
    unpackPhase = "unzip -q $src";
    installPhase = "install -D z3_solver-${version}.0.data/data/bin/z3 $out/bin/z3";
  };

  # Another ruff can format in another way, so this is the version of mise.toml.
  ruff = pkgs.stdenvNoCC.mkDerivation rec {
    pname = "ruff";
    version = "0.17.8";
    src = pkgs.fetchurl {
      url = "https://github.com/astral-sh/ruff/releases/download/${version}/ruff-x86_64-unknown-linux-musl.tar.gz";
      sha256 = "fdd7fac9ac7658db5c045c6683438e08e3f524f9bad68ed7e898b96e3915b96e";
    };
    installPhase = "install -D ruff $out/bin/ruff";
  };

  # Makes the compiler's own program, in a second where gcc takes most of a minute.
  ftlc = pkgs.stdenvNoCC.mkDerivation rec {
    pname = "ftlc";
    version = "0.4.28";
    src = pkgs.fetchurl {
      url = "https://github.com/rysana-os/ftlc/releases/download/${version}/ftlc-x64-linux";
      sha256 = "aa745a5c199ed656c109e4dc41fb6d251168a2a8b29cbc4eab0aae382271665c";
    };
    dontUnpack = true;
    dontFixup = true;
    installPhase = "install -D -m 755 $src $out/bin/ftlc";
  };

  # The very SDK of global.json, as Microsoft built it. .NET takes capital and small letters from ICU, and
  # letters.h has those of Unicode 16. ICU 78 has Unicode 17, so a native program would answer differently.
  icu = nixpkgs-dotnet.legacyPackages.${pkgs.stdenv.system}.icu77;
  dotnetPackages =
    let
      older = nixpkgs-dotnet.legacyPackages.${pkgs.stdenv.system};
    in
    older.callPackage "${nixpkgs-dotnet}/pkgs/development/compilers/dotnet" {
      newScope = extra: older.newScope ({ inherit icu; } // extra);
    };
  dotnet = dotnetPackages.sdk_10_0-bin;
  dotnetRuntime = dotnetPackages.aspnetcore_10_0-bin;
}
