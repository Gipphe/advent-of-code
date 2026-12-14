{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    tricorder.url = "github:tweag/tricorder";
    hix.url = "github:tek/hix";
  };
  outputs =
    inputs@{ nixpkgs, flake-parts, ... }:
    let
      common = import ./nix/common.nix;
      flake = inputs.hix {
        cabal = {
          inherit (common)
            license
            dependencies
            language
            default-extensions
            ghc-options
            author
            ;
          copyrightYear = "2026";
          meta = {
            inherit (common)
              github
              maintainer
              ;
          };
        };
        envs.dev = {
          haskellTools =
            ghc:
            builtins.attrValues {
              inherit (ghc)
                fourmolu
                tasty-discover
                ;
            };
          hls.enable = true;
          hoogle = true;
        };
        overrides = { notest, ... }: {
          y2020 = notest;
          y2021 = notest;
          y2022 = notest;
          y2023 = notest;
          y2025 = notest;
          y2026 = notest;
        };
        compiler = "ghc912";
        compat.enable = false;
        packages = {
          aoc-lib = {
            src = ./packages/aoc-lib;
            library.enable = true;
          };
          y2020 = {
            src = ./packages/y2020;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
          y2021 = {
            src = ./packages/y2021;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
          y2022 = {
            src = ./packages/y2022;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
          y2023 = {
            src = ./packages/y2023;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
          y2025 = {
            src = ./packages/y2025;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
          y2026 = {
            src = ./packages/y2026;
            library = {
              enable = true;
              dependencies = [ "aoc-lib" ];
            };
            test = {
              enable = true;
              dependencies = common.test-suite.dependencies;
              ghc-options = [ "-Wno-prepositive-qualified-module" ];
            };
          };
        };
      };
    in
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" ];
      inherit flake;
    };
  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://tweag-tricorder.cachix.org"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "tweag-tricorder.cachix.org-1:PbwYPJ9gF8Wns14ai0sHK3iblqFd5YUrj0zEzGsJ/wg="
    ];
    allow-import-from-derivation = true;
  };
}
