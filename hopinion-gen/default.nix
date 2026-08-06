{ mkDerivation, base, containers, directory, filepath, genvalidity
, genvalidity-containers, genvalidity-sydtest
, genvalidity-sydtest-aeson, genvalidity-text, hopinion, lib
, QuickCheck, sydtest, sydtest-discover, text
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base containers genvalidity genvalidity-containers genvalidity-text
    hopinion text
  ];
  testHaskellDepends = [
    base containers directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion QuickCheck sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  license = "unknown";
}
