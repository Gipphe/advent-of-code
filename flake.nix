{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
  };
  outputs =
    inputs@{ nixpkgs, flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = nixpkgs.lib.systems.flakeExposed;
      perSystem =
        { pkgs, ... }:
        let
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
        };
    };
}
