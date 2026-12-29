{ inputs, pkgs, ... }:

let
  # Another z3 proves other things, so this is the very release that scripts/restore-z3.sh downloads.
  z3 = pkgs.stdenv.mkDerivation rec {
    pname = "z3";
    version = "5.5.0";
    src = pkgs.fetchurl {
      url = "https://github.com/Z3Prover/z3/releases/download/z3-${version}/z3_solver-${version}.0-py3-none-manylinux_2_27_x86_64.whl";
      sha256 = "fd14a8733748c4e5a6f8aa458ab592753436c97ee0900a17bcfd6f618bc7d060";
    };
    nativeBuildInputs = [ pkgs.autoPatchelfHook pkgs.unzip ];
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
  dotnet =
    let
      older = inputs.nixpkgs-dotnet.legacyPackages.${pkgs.stdenv.system};
    in
    (older.callPackage "${inputs.nixpkgs-dotnet}/pkgs/development/compilers/dotnet" {
      newScope = extra: older.newScope ({ icu = older.icu77; } // extra);
    }).sdk_10_0-bin;
in
{
  packages = [
    pkgs.curl
    pkgs.gcc
    pkgs.git
    pkgs.python3
    pkgs.shfmt
    pkgs.unzip
    pkgs.zig
    ftlc
    ruff
  ];

  languages.dotnet = {
    enable = true;
    package = dotnet;
    lsp.enable = false;
  };

  # The same names as the tasks in mise.toml, and the same scripts.
  scripts = {
    check.exec = ''exec "$DEVENV_ROOT/scripts/check.sh"'';
    affected.exec = ''exec "$DEVENV_ROOT/scripts/affected.sh" "$@"'';
    format.exec = ''exec "$DEVENV_ROOT/scripts/format.sh" "$@"'';
  };

  # The tool looks for these two in tools/. The programs that the restore scripts download do not start on NixOS.
  enterShell = ''
    # Nix gives 60 MB, and then a call without end meets the memory limit of a test before the end of the stack.
    ulimit -S -s 8192

    # .NET packages for this repository alone. Other .NETs from Nix put packages of the same name and version, but
    # built by Nix, in the folder that all projects share, and the lock files refuse those.
    export NUGET_PACKAGES="''${XDG_CACHE_HOME:-$HOME/.cache}/dotelm/nuget"
    mkdir -p "$DEVENV_ROOT/tools/z3" "$DEVENV_ROOT/tools/elm-format"
    ln -sfn ${z3}/bin/z3 "$DEVENV_ROOT/tools/z3/z3"
    ln -sfn ${pkgs.elmPackages.elm-format}/bin/elm-format "$DEVENV_ROOT/tools/elm-format/elm-format"
  '';

  # `devenv test`: every tool starts, in the version that the repository names.
  enterTest = ''
    cd "$DEVENV_ROOT"
    same() { [ "$2" = "$3" ] || { echo "$1 is $2 here, and the repository names $3" >&2; exit 1; }; }
    pinned() { sed -n "s/^$1 = \"\(.*\)\"$/\1/p" mise.toml; }
    restored() { sed -n 's/^version="\(.*\)"$/\1/p' "scripts/restore-$1.sh"; }
    same ruff "$(ruff --version | cut -d' ' -f2)" "$(pinned ruff)"
    same shfmt "$(shfmt --version | tr -d v)" "$(pinned shfmt)"
    same zig "$(zig version)" "$(pinned zig)"
    same z3 "$(tools/z3/z3 --version | cut -d' ' -f3)" "$(restored z3)"
    same elm-format "$(tools/elm-format/elm-format --help | sed -n 's/^elm-format \([0-9.]*\).*/\1/p')" "$(restored elm-format)"
    same dotnet "$(dotnet --version)" "$(pinned dotnet)"
    gcc --version | head -1
    python3 --version
  '';
}
