{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
  };
  outputs = { self, nixpkgs }:
    let
      forAllSystems = f: nixpkgs.lib.genAttrs
        nixpkgs.lib.systems.flakeExposed
        (system: f nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = [
            (pkgs.haskell-language-server.override { supportedGhcVersions = [ "914" ]; })
            pkgs.haskell.compiler.ghc914
            pkgs.cabal-install
            pkgs.ormolu
          ];
          shellHook = ''
            alias fmt-code='ormolu --mode inplace $(find './exe' -name '*.hs' -print)'
          '';
        };
      });

      formatter = forAllSystems (pkgs: pkgs.nixpkgs-fmt);
    };
}
