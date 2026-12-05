{
  description = "bevel";
  nixConfig = {
    extra-substituters = "https://bevel.cachix.org";
    extra-trusted-public-keys = "bevel.cachix.org-1:LaYFysrJKkFZDRCWRsa95GC21eijfHh+IevNeZTqL00=";
  };
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    home-manager.url = "github:nix-community/home-manager?ref=release-26.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    weeder-nix.url = "github:NorfairKing/weeder-nix";
    weeder-nix.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf";
    opt-env-conf.flake = false;
    autodocodec.url = "github:NorfairKing/autodocodec";
    autodocodec.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text";
    safe-coloured-text.flake = false;
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    fast-myers-diff.url = "github:NorfairKing/fast-myers-diff";
    fast-myers-diff.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    prometheus-wai.url = "github:NorfairKing/prometheus-wai";
    prometheus-wai.flake = false;
    prometheus-ghc-stats.url = "github:NorfairKing/prometheus-ghc-stats";
    prometheus-ghc-stats.flake = false;
    looper.url = "github:NorfairKing/looper";
    looper.flake = false;
    appendful.url = "github:NorfairKing/appendful";
    appendful.flake = false;
    dekking.url = "github:NorfairKing/dekking";
    dekking.flake = false;
    hopinion.url = "github:NorfairKing/hopinion";
    hopinion.flake = false;
  };

  outputs =
    { self
    , nixpkgs
    , home-manager
    , pre-commit-hooks
    , weeder-nix
    , opt-env-conf
    , autodocodec
    , safe-coloured-text
    , validity
    , fast-myers-diff
    , sydtest
    , prometheus-wai
    , prometheus-ghc-stats
    , looper
    , appendful
    , dekking
    , hopinion
    }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        config.allowUnfree = true;
        overlays = [
          self.overlays.${system}
          (import (opt-env-conf + "/nix/overlay.nix"))
          (import (autodocodec + "/nix/overlay.nix"))
          (import (safe-coloured-text + "/nix/overlay.nix"))
          (import (validity + "/nix/overlay.nix"))
          (import (fast-myers-diff + "/nix/overlay.nix"))
          (import (sydtest + "/nix/overlay.nix"))
          (import (looper + "/nix/overlay.nix"))
          (import (appendful + "/nix/overlay.nix"))
          (import (prometheus-wai + "/nix/overlay.nix"))
          (import (prometheus-ghc-stats + "/nix/overlay.nix"))
          (import (dekking + "/nix/overlay.nix"))
          (import (hopinion + "/nix/overlay.nix"))
          (import (weeder-nix + "/nix/overlay.nix"))
        ];
      };
      bevel-nixos-module-factory = import ./nix/nixos-module.nix {
        inherit (pkgs.bevelReleasePackages) bevel-api-server;
        inherit (pkgs.haskellPackages) opt-env-conf;
      };
      bevel-home-manager-module = import ./nix/home-manager-module.nix {
        inherit (pkgs.bevelReleasePackages)
          bevel-cli
          bevel-gather
          bevel-harness
          bevel-select;
        inherit (pkgs.haskellPackages) opt-env-conf;
      };
    in
    {
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system}.default = pkgs.bevelRelease;
      checks.${system} = {
        release = self.packages.${system}.default;
        shell = self.devShells.${system}.default;
        nixos-module-test = import ./nix/nixos-module-test.nix {
          inherit (pkgs.testers) runNixOSTest;
          home-manager = home-manager.nixosModules.home-manager;
          inherit bevel-nixos-module-factory bevel-home-manager-module;
        };
        coverage-report = pkgs.dekking.makeCoverageReport {
          name = "test-coverage-report";
          packages = [
            "bevel-api"
            "bevel-api-server"
            "bevel-client"
            "bevel-client-data"
            "bevel-data"
            "bevel-api-gen"
            "bevel-api-server-data"
            "bevel-cli"
            "bevel-api-server-data-gen"
            "bevel-api-server-gen"
            "bevel-client-data-gen"
            "bevel-data-gen"
          ];
          # Not haskell packages:
          # "bevel-gather"
          # "bevel-harness"
          # "bevel-select"
        };
        hopinion-check = pkgs.hopinion.makeHopinionCheck {
          src = ./.;
          packages = builtins.attrNames pkgs.haskellPackages.bevelPackages;
        };
        weeder-check = pkgs.weeder-nix.makeWeederCheck {
          weederToml = ./weeder.toml;
          # The -gen packages only serve the tests, which weeder does not see.
          packages = builtins.filter (name: !(pkgs.lib.hasSuffix "-gen" name)) (builtins.attrNames pkgs.haskellPackages.bevelPackages);
        };
        pre-commit = pre-commit-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            hlint.enable = true;
            hpack.enable = true;
            ormolu.enable = true;
            nixpkgs-fmt.enable = true;
            nixpkgs-fmt.excludes = [
              ".*/default.nix"
              ".*/options.nix"
            ];
            deadnix.enable = true;
            deadnix.excludes = [
              ".*/default.nix"
              ".*/options.nix"
            ];
            cabal2nix.enable = true;
          };
        };
      };
      devShells.${system}.default = pkgs.haskellPackages.shellFor {
        name = "bevel-shell";
        packages = p: builtins.attrValues p.bevelPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          cabal-install
          cargo
          clippy
          pkg-config
          rust-analyzer
          rustc
          rustfmt
          zlib
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
      nixosModules.${system}.default = bevel-nixos-module-factory { envname = "production"; };
      nixosModuleFactories.${system}.default = bevel-nixos-module-factory;
      homeManagerModules.${system}.default = bevel-home-manager-module;
    };
}
