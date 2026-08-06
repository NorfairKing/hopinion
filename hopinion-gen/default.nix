{ mkDerivation, base, bytestring, containers, directory, filepath
, genvalidity, genvalidity-containers, genvalidity-sydtest
, genvalidity-sydtest-aeson, genvalidity-text, hopinion, lib
, ormolu, process, QuickCheck, sydtest, sydtest-discover, temporary
, text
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
    base bytestring containers directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion process QuickCheck sydtest
    temporary text
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = "unknown";
}
