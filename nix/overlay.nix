final: prev:
with final.lib;
with final.haskell.lib;
{
  hopinionRelease = justStaticExecutables final.haskellPackages.hopinion;

  haskellPackages = prev.haskellPackages.override (old: {
    overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (self: _:
      let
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
          hopinion-gen = hopinionPkg "hopinion-gen";
        };
      in
      {
        inherit hopinionPackages;
      } // hopinionPackages
    );
  });
}
