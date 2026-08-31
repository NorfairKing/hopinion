{ mkDerivation, base, containers, directory, filepath, genvalidity
, genvalidity-aeson, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, hopinion, lib, path, path-io, QuickCheck, safe-coloured-text
, sydtest, sydtest-discover, text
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
    base containers directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion path path-io safe-coloured-text
    sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  license = "unknown";
}
