final: prev:
with final.lib;
with final.haskell.lib;
{
  hopinionRelease = justStaticExecutables final.haskellPackages.hopinion;

  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: super:
      let
        # Its upper bound on text predates GHC 9.10's, which is the only thing
        # marking it broken. Nothing else about it minds.
        diagnose = doJailbreak (dontCheck (unmarkBroken super.diagnose));

        hopinionPkg = name:
          buildStrictly (overrideCabal
            (self.callPackage (../${name}) { })
            (o: {
              configureFlags = (o.configureFlags or [ ]) ++ [
                "--ghc-options=-Wincomplete-uni-patterns"
                "--ghc-options=-Wincomplete-record-updates"
                "--ghc-options=-Wpartial-fields"
                "--ghc-options=-Widentities"
                "--ghc-options=-Wredundant-constraints"
                "--ghc-options=-Wcpp-undef"
                "--ghc-options=-Wunused-packages"
              ];
              doBenchmark = false;
              doHaddock = false;
              doCoverage = false;
              doHoogle = false;
            }));

        hopinionPackages = {
          hopinion = hopinionPkg "hopinion";
          hopinion-hie = hopinionPkg "hopinion-hie";
          hopinion-gen = hopinionPkg "hopinion-gen";
        };
      in
      {
        inherit hopinionPackages diagnose;
      } // hopinionPackages
    );
  });
}
