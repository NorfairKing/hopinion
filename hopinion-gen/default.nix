{ mkDerivation, autodocodec-yaml, base, containers, filepath
, genvalidity, genvalidity-aeson, genvalidity-containers
, genvalidity-path, genvalidity-sydtest, genvalidity-sydtest-aeson
, genvalidity-text, hopinion, lib, ormolu, path, path-io
, persistent, process, QuickCheck, safe-coloured-text, sydtest
, sydtest-aeson, sydtest-discover, text, yaml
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
    autodocodec-yaml base containers filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion path path-io persistent process
    safe-coloured-text sydtest sydtest-aeson text yaml
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = "unknown";
}
