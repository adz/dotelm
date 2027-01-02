{ inputs, pkgs, ... }:

let
  tools = import ./nix/tools.nix {
    inherit pkgs;
    inherit (inputs) nixpkgs-dotnet;
  };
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
    tools.ftlc
    tools.ruff
  ];

  languages.dotnet = {
    enable = true;
    package = tools.dotnet;
    lsp.enable = false;
  };

  # The same names as the tasks in mise.toml, and the same scripts.
  scripts = {
    check.exec = ''exec "$DEVENV_ROOT/scripts/check.sh"'';
    affected.exec = ''exec "$DEVENV_ROOT/scripts/affected.sh" "$@"'';
    format.exec = ''exec "$DEVENV_ROOT/scripts/format.sh" "$@"'';
    elm-suite.exec = ''exec "$DEVENV_ROOT/scripts/elm-suite.sh" "$@"'';
  };

  # The tool looks for these two in tools/. The programs that the restore scripts download do not start on NixOS.
  enterShell = ''
    # Nix gives 60 MB, and then a call without end meets the memory limit of a test before the end of the stack.
    ulimit -S -s 8192

    # .NET packages for this repository alone. Other .NETs from Nix put packages of the same name and version, but
    # built by Nix, in the folder that all projects share, and the lock files refuse those.
    export NUGET_PACKAGES="''${XDG_CACHE_HOME:-$HOME/.cache}/dotelm/nuget"
    mkdir -p "$DEVENV_ROOT/tools/z3" "$DEVENV_ROOT/tools/elm-format"
    ln -sfn ${tools.z3}/bin/z3 "$DEVENV_ROOT/tools/z3/z3"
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
