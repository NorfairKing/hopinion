{ mkDerivation, aeson, async, autodocodec, base, bytestring
, Cabal-syntax, containers, diagnose, filepath, ghc-lib-parser
, ghc-lib-parser-ex, http-api-data, lib, opt-env-conf, path
, path-io, path-pieces, persistent, prettyprinter, text
, unordered-containers, validity, validity-aeson
, validity-containers, validity-path, validity-text
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson async autodocodec base bytestring Cabal-syntax containers
    diagnose filepath ghc-lib-parser ghc-lib-parser-ex http-api-data
    opt-env-conf path path-io path-pieces persistent prettyprinter text
    unordered-containers validity validity-aeson validity-containers
    validity-path validity-text
  ];
  executableHaskellDepends = [ base ];
  license = "unknown";
  mainProgram = "hopinion";
}
