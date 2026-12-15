{
  description = "plutarch";
  nixConfig.allow-import-from-derivation = "true";
  nixConfig.bash-prompt = "\\[\\e[0m\\][\\[\\e[0;2m\\]nix \\[\\e[0;1m\\]plutarch \\[\\e[0;93m\\]\\w\\[\\e[0m\\]]\\[\\e[0m\\]$ \\[\\e[0m\\]";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
    haskell-nix.url = "github:input-output-hk/haskell.nix";
    iohk-nix.url = "github:input-output-hk/iohk-nix";
    iohk-nix.inputs.nixpkgs.follows = "haskell-nix/nixpkgs";
    CHaP = {
      url = "github:intersectmbo/cardano-haskell-packages?ref=repo";
      flake = false;
    };
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    hercules-ci-effects.url = "github:hercules-ci/hercules-ci-effects";
  };
  outputs = inputs@{ flake-parts, haskell-nix, iohk-nix, CHaP, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-darwin" "x86_64-darwin" "aarch64-linux" ];
      imports = [
        ./nix/pre-commit.nix
        ./nix/hercules-ci.nix
      ];
      perSystem = { config, pkgs, system, ... }:
        let
          project = pkgs.haskell-nix.cabalProject' {
            src = pkgs.lib.cleanSourceWith {
              src = pkgs.lib.cleanSource ./.;
              filter = path: _:
                let
                  baseName = baseNameOf path;
                  relPath = pkgs.lib.removePrefix (toString ./. + "/") (toString path);
                in
                # Keep the source directories needed by the Cabal components.
                  # Missing entries remove sources before Cabal runs; for example,
                  # excluding orphanage makes its declared Orphanage module unavailable.
                pkgs.lib.any (p: relPath == p || pkgs.lib.hasPrefix (p + "/") relPath) [ "src" "app" "test" "golden" "optics-plated" "orphanage" "bench" "examples" ]
                || builtins.elem baseName [ "plutarch.cabal" "cabal.project" "CHANGELOG.md" "README.md" "LICENSE" ];
            };
            compiler-nix-name = "ghc984";
            index-state = "2026-11-15T23:39:56Z";
            inputMap = {
              "https://chap.intersectmbo.org/" = CHaP;
            };
            modules = [
              {
                packages.plutarch.components.tests.tests.testFlags = [ "--no-create" ];
              }
            ];
            shell = {
              withHoogle = true;
              withHaddock = true;
              exactDeps = false;
              shellHook = config.pre-commit.installationScript;
              nativeBuildInputs = [ config.pre-commit.settings.package ];
              tools = {
                cabal = { };
                haskell-language-server = { };
                hlint = { };
                ormolu = { };
              };
            };
          };
          flake = project.flake { };
        in
        {
          _module.args.pkgs =
            import haskell-nix.inputs.nixpkgs {
              inherit system;
              overlays = [
                haskell-nix.overlay
                iohk-nix.overlays.crypto
                iohk-nix.overlays.haskell-nix-crypto
              ];
              config = haskell-nix.config // {
                # The Plutus dependency declares license: NONE.
                allowUnfreePackages = [
                  "prettyprinter-configurable-lib-prettyprinter-configurable"
                ];
              };
            };
          inherit (flake) packages checks devShells;
        };
    };
}
