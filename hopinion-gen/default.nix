{ mkDerivation, base, containers, directory, filepath, genvalidity
, genvalidity-aeson, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, hopinion, hopinion-hie, lib, ormolu, path, path-io, persistent
, process, QuickCheck, sydtest, sydtest-aeson, sydtest-discover
, text
}:
mkDerivation {
  pname = "hopinion-gen";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base genvalidity genvalidity-aeson genvalidity-containers
    genvalidity-path genvalidity-text hopinion QuickCheck text
  ];
  executableHaskellDepends = [ base hopinion ];
  testHaskellDepends = [
    base containers directory filepath genvalidity-sydtest
    genvalidity-sydtest-aeson hopinion hopinion-hie path path-io
    persistent process sydtest sydtest-aeson text
  ];
  testToolDepends = [ ormolu sydtest-discover ];
  license = lib.licensesSpdx."AGPL-3.0-or-later";
  mainProgram = "hopinion-example";
}
