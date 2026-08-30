{ mkDerivation, base, directory, filepath, genvalidity
, genvalidity-aeson, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, hopinion, lib, ormolu, path, path-io, QuickCheck, sydtest
, sydtest-discover, text
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-aeson genvalidity-containers
    genvalidity-path genvalidity-text hopinion QuickCheck text
  ];
  testHaskellDepends = [
    base directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion path path-io sydtest text
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = "unknown";
}
