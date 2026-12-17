{ mkDerivation, autodocodec-yaml, base, bytestring, containers
, filepath, genvalidity, genvalidity-aeson, genvalidity-containers
, genvalidity-path, genvalidity-sydtest, genvalidity-sydtest-aeson
, genvalidity-sydtest-persistent, genvalidity-text, ghc-lib-parser
, hopinion, hopinion-hie, hopinion-rules, lib, opt-env-conf-test
, path, path-io, persistent, process, QuickCheck
, safe-coloured-text, syb, sydtest, sydtest-aeson, sydtest-discover
, text, unix, yaml
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base genvalidity genvalidity-aeson genvalidity-containers
    genvalidity-path genvalidity-text ghc-lib-parser hopinion
    hopinion-rules path QuickCheck text
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    autodocodec-yaml base bytestring containers filepath
    genvalidity-sydtest genvalidity-sydtest-aeson
    genvalidity-sydtest-persistent ghc-lib-parser hopinion hopinion-hie
    hopinion-rules opt-env-conf-test path path-io persistent process
    safe-coloured-text syb sydtest sydtest-aeson text unix yaml
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "hopinion-example";
}
