{
  description = "safe-coloured-text";
  nixConfig = {
    extra-substituters = "https://safe-coloured-text.cachix.org";
    extra-trusted-public-keys = "safe-coloured-text.cachix.org-1:BriaRVzOr8kxni3hMCw/BRhKx85SkltChBw6PVdt884=";
  };
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    nixpkgs-26_05.url = "github:NixOS/nixpkgs?ref=nixos-26.05";
    nixpkgs-25_11.url = "github:NixOS/nixpkgs?ref=nixos-25.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    autodocodec.url = "github:NorfairKing/autodocodec";
    autodocodec.flake = false;
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    fast-myers-diff.url = "github:NorfairKing/fast-myers-diff";
    fast-myers-diff.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf";
    opt-env-conf.flake = false;
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-26_05
    , nixpkgs-25_11
    , pre-commit-hooks
    , autodocodec
    , validity
    , fast-myers-diff
    , sydtest
    , opt-env-conf
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      nixpkgsFor = nixpkgs: import nixpkgs { inherit system; config.allowUnfree = true; };
      pkgs = nixpkgsFor nixpkgs;
      haskellPackagesFor = nixpkgs: (nixpkgsFor nixpkgs).haskellPackages.extend (
        pkgs.lib.composeManyExtensions [
          (pkgs.callPackage (fast-myers-diff + "/nix/overrides.nix") { })
          (pkgs.callPackage (autodocodec + "/nix/overrides.nix") { })
          (pkgs.callPackage (sydtest + "/nix/overrides.nix") { })
          (pkgs.callPackage (opt-env-conf + "/nix/overrides.nix") { })
          (pkgs.callPackage (validity + "/nix/overrides.nix") { })
          self.overrides.${system}
        ]
      );
      haskellPackages = haskellPackagesFor nixpkgs;
    in
    {
      overrides.${system} = pkgs.callPackage ./nix/overrides.nix { };
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system} = {
        default = haskellPackages.safeColouredTextRelease;
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = haskellPackages.safeColouredTextPackages;
        };
      };
      checks.${system} =
        let
          backwardCompatibilityCheckFor = nixpkgs: (haskellPackagesFor nixpkgs).safeColouredTextRelease;
          allNixpkgs = {
            inherit
              nixpkgs-26_05
              nixpkgs-25_11;
          };
          backwardCompatibilityChecks = pkgs.lib.mapAttrs (_: nixpkgs: backwardCompatibilityCheckFor nixpkgs) allNixpkgs;
        in
        backwardCompatibilityChecks // {
          release = haskellPackages.safeColouredTextRelease;
          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              hlint.enable = true;
              hpack.enable = true;
              ormolu.enable = true;
              nixpkgs-fmt.enable = true;
              nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true;
            };
          };
        };
      devShells.${system}.default = haskellPackages.shellFor {
        name = "safe-coloured-text-shell";
        packages = p: builtins.attrValues p.safeColouredTextPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          zlib
          cabal-install
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
