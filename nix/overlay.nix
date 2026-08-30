final: prev:
with final.lib;
with final.haskell.lib;
{
  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: super:
      let
        # Its upper bound on text predates GHC 9.10's, which is the only thing
        # marking it broken. Nothing else about it minds.
        diagnose = doJailbreak (dontCheck (unmarkBroken super.diagnose));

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
