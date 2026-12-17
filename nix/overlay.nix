final: prev:
with final.lib;
with final.haskell.lib;
let
  hopinionExe = justStaticExecutables final.haskellPackages.hopinion-rules;

  # The builders, against this nixpkgs and this hopinion. Attached to the
  # executable below rather than exported from a flake, so that a consuming
  # repository needs the overlay and nothing else: `pkgs.hopinion` is both the
  # tool and everything that runs it.
  builders = import ./checks.nix {
    pkgs = final;
    hopinion = hopinionExe;
  };
in
{
  hopinion = hopinionExe.overrideAttrs (old: {
    passthru = (old.passthru or { }) // builders;
  });

  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: super:
      let
        # Its upper bound on text predates GHC 9.10's, which is the only thing
        # marking it broken. Nothing else about it minds.
        diagnose = doJailbreak (dontCheck (unmarkBroken super.diagnose));

        # Its test suite runs against MySQL through mysql-simple, which needs
        # pcre-light, which is broken because nixpkgs dropped pcre.
        # The library itself does not need any of that.
        esqueleto = dontCheck super.esqueleto;

        hopinionPkg = name:
          buildStrictly (overrideCabal
            (self.callPackage (../${name}) { })
            (_: {
              doHaddock = false;
              doCoverage = false;
              doHoogle = false;
            }));

        hopinionPackages = {
          hopinion = hopinionPkg "hopinion";
          hopinion-rules = hopinionPkg "hopinion-rules";
          hopinion-hie = hopinionPkg "hopinion-hie";
          # The rule resources are compiled by a plain ghc during the tests, so
          # what they import comes from this package's test dependencies
          # rather than from anything the test suite itself imports.
          # A package only a resource imports is added here, because listing
          # it in package.yaml would trip -Wunused-packages.
          hopinion-gen = overrideCabal (hopinionPkg "hopinion-gen") (old: {
            testHaskellDepends = (old.testHaskellDepends or [ ]) ++ [
              self.genvalidity-sydtest-hashable
            ];
            # [check:tag OrmoluFromNix] The tests run ormolu, and it comes from
            # here rather than as a build tool in package.yaml, which cabal
            # would build from Hackage at whatever version it resolves.
            # The dev shell gets it from here as well, through shellFor, so
            # cabal test and the nix build run the same ormolu.
            # The pre-commit hook is handed the same one, so what it formats
            # is what the tests expect.
            # Two versions format differently, so a test that round-trips
            # through ormolu could otherwise pass under one and fail under the
            # other.
            testToolDepends = (old.testToolDepends or [ ]) ++ [
              final.ormolu
            ];
          });
        };
      in
      {
        inherit hopinionPackages diagnose esqueleto;
      } // hopinionPackages
    );
  });
}
