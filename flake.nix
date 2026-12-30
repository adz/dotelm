{
  description = "Elm for .NET and for programs through C, with a prover";

  # The same two as in devenv.yaml, which says why there are two.
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/5845f98838c97f955775009bea141c8e442b692c";
    nixpkgs-dotnet.url = "github:NixOS/nixpkgs/2a165e101bbd61073867efe797480d830b943f1c";
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-dotnet,
    }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      dotelm = import ./nix/package.nix {
        inherit pkgs;
        tools = import ./nix/tools.nix { inherit pkgs nixpkgs-dotnet; };
        revision = self.rev or self.dirtyRev or "";
      };
    in
    {
      packages.${system} = {
        inherit dotelm;
        default = dotelm;
      };

      overlays.default = final: previous: {
        dotelm = self.packages.${final.stdenv.hostPlatform.system}.dotelm;
      };

      formatter.${system} = pkgs.nixfmt;

      # A new project is checked and tested, and runs on .NET and through C.
      checks.${system}.new-project =
        pkgs.runCommand "dotelm-new-project" { nativeBuildInputs = [ dotelm ]; }
          ''
            export HOME="$TMPDIR"
            dotelm new shop
            cd shop
            dotelm check --project .
            dotelm test --project .
            dotelm build --project . --target c --out shop
            diff <(echo | dotelm run --project .) <(echo | ./shop)
            touch "$out"
          '';
    };
}
