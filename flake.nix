{
  description = "hopinion";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/80bdc1e5ce51f56b19791b52b2901187931f5353";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix/f799ae951fde0627157f40aec28dec27b22076d0";
    weeder-nix.url = "github:NorfairKing/weeder-nix/e0f0c0532babecb3e5726a1fbc1f89c1472c4cd4";
    weeder-nix.flake = false;
    validity.url = "github:NorfairKing/validity/456dfd9e4ef7906d33ce70f3f5fdf204a12cce8e";
    validity.flake = false;
    autodocodec.url = "github:NorfairKing/autodocodec/29b57dc2d425d732ce75143ecf3fc6411df0347b";
    autodocodec.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text/5d1187b7873a8a1e397245c7c0c6d9ab88765d67";
    safe-coloured-text.flake = false;
    fast-myers-diff.url = "github:NorfairKing/fast-myers-diff/78ac171911bac6a9aafc2c9a642012c5a0e731f0";
    fast-myers-diff.flake = false;
    sydtest.url = "github:NorfairKing/sydtest/ee46d43f37b5faca4518fdcf7b2cb3e91d72de8d";
    sydtest.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf/de7ac850e960c28e5182810515a87fbe1d6daede";
    opt-env-conf.flake = false;
  };

  outputs =
    { self
    , nixpkgs
    , pre-commit-hooks
    , weeder-nix
    , validity
    , autodocodec
    , safe-coloured-text
    , fast-myers-diff
    , sydtest
    , opt-env-conf
    }:
    let
      system = "x86_64-linux";
      # The fixture tree holds deliberately broken and deliberately unformatted
      # miniature repositories, so no hook that formats or generates may see it.
      fixtures = [ "^hopinion-gen/test/fixtures/" ];
      pkgs = import nixpkgs {
        inherit system;
        overlays = [
          self.overlays.default
          (import (validity + "/nix/overlay.nix"))
          (import (autodocodec + "/nix/overlay.nix"))
          (import (safe-coloured-text + "/nix/overlay.nix"))
          (import (fast-myers-diff + "/nix/overlay.nix"))
          (import (sydtest + "/nix/overlay.nix"))
          (import (opt-env-conf + "/nix/overlay.nix"))
          (import (weeder-nix + "/nix/overlay.nix"))
        ];
      };
    in
    {
      overlays.default = import ./nix/overlay.nix;
      packages.${system} = {
        default = pkgs.hopinionRelease;
      };
      # The reusable check builders, so another repository can run hopinion over
      # itself without depending on anything but this flake.
      lib.${system} = import ./nix/checks.nix {
        inherit pkgs;
        hopinion = self.packages.${system}.default;
      };
      checks.${system} = {
        release = self.packages.${system}.default;
        shell = self.devShells.${system}.default;
        weeder-check = pkgs.weeder-nix.makeWeederCheck {
          weederToml = ./weeder.toml;
          packages = builtins.attrNames pkgs.haskellPackages.hopinionPackages;
        };
        hlint-check =
          let
            src = pkgs.lib.cleanSourceWith {
              src = ./.;
              filter = path: type:
                (type == "directory" || pkgs.lib.hasSuffix ".hs" (baseNameOf path))
                  && !(pkgs.lib.hasInfix "test/fixtures" (toString path));
            };
          in
          pkgs.runCommand "hlint-check" { nativeBuildInputs = [ pkgs.haskellPackages.hlint ]; } ''
            hlint --hint=${./.hlint.yaml} ${src}
            touch $out
          '';
        # The plan is a deliverable too, so its feedback loop lives in the same
        # command as everything else.
        plan = pkgs.runCommand "check-plan"
          {
            nativeBuildInputs = [ pkgs.bash pkgs.ripgrep pkgs.gawk pkgs.coreutils pkgs.findutils ];
          } ''
          cp -r ${./.}/. work
          chmod -R +w work
          cd work
          bash plan/scripts/check-plan.sh
          touch $out
        '';
        pre-commit = pre-commit-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            hpack.enable = true;
            hpack.excludes = fixtures;
            ormolu.enable = true;
            # Test fixtures encode exact layouts, which is the whole point of
            # them, so no formatter may touch them.
            ormolu.excludes = fixtures;
            nixpkgs-fmt.enable = true;
            nixpkgs-fmt.excludes = [ ".*/default.nix" ];
            cabal2nix.enable = true;
            cabal2nix.excludes = fixtures;
          };
        };
      }
      // self.lib.${system}.checksFor {
        src = ./.;
        # Named rather than discovered, because the example projects the end to
        # end tests use are packages too and are deliberately not this one's.
        packages = [ "hopinion" "hopinion-gen" ];
      }
      // import ./nix/e2e.nix {
        inherit pkgs;
        hopinion = self.packages.${system}.default;
        builders = self.lib.${system};
        # The same example projects the Haskell tests use, driven through the
        # derivations instead. One set of examples, exercised two ways.
        examples = {
          clean = ./hopinion-gen/test/fixtures/annotation;
          dirty = ./hopinion-gen/test/fixtures/TestGenValidSpecPerGenValid/bad;
        };
      };
      devShells.${system}.default = pkgs.haskellPackages.shellFor {
        name = "hopinion-shell";
        packages = p: builtins.attrValues p.hopinionPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          cabal-install
          git
          haskellPackages.weeder
          ormolu
          zlib
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
