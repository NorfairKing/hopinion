{ mkDerivation, aeson, base, bytestring, directory, filepath
, genvalidity, genvalidity-containers, genvalidity-sydtest
, genvalidity-sydtest-aeson, genvalidity-text, hopinion, lib
, ormolu, process, sydtest, sydtest-aeson, sydtest-discover
, temporary, text
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-containers genvalidity-text hopinion
    text
  ];
  testHaskellDepends = [
    aeson base bytestring directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion process sydtest sydtest-aeson
    temporary text
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = "unknown";
}
