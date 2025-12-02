{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };
  outputs =
    { nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        pkg =
          {
            dev ? false,
          }:
          pkgs.haskellPackages.developPackage {
            root = ./.;
            returnShellEnv = dev;
            withHoogle = dev;
            modifier =
              drv:
              pkgs.haskell.lib.addBuildTools drv (
                with pkgs.haskellPackages;
                [
                  cabal-install
                  fourmolu
                  ghcid
                  haskell-language-server
                  hpack
                  tasty-discover
                ]
              );
          };
      in
      {
        packages.default = pkg { };
        devShells.default = pkg { dev = true; };
      }
    );
}
