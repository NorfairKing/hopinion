{ mkDerivation, base, bytestring, directory, filepath, genvalidity
, genvalidity-aeson, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, hopinion, lib, ormolu, path, path-io, process, sydtest
, sydtest-aeson, sydtest-discover, temporary, text
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-aeson genvalidity-containers
    genvalidity-path genvalidity-text hopinion text
  ];
  testHaskellDepends = [
    base bytestring directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion path path-io process sydtest
    sydtest-aeson temporary text
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = "unknown";
}
