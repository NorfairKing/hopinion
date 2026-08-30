final: prev:
with final.lib;
with final.haskell.lib;
{

  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: super:
      let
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
        };
      in
      {
        inherit hopinionPackages;
      } // hopinionPackages
    );
  });
}
