{ mkDerivation, aeson, autodocodec, base, bytestring, Cabal-syntax
, containers, directory, filepath, ghc-lib-parser
, ghc-lib-parser-ex, lib, opt-env-conf, text, validity
, validity-containers, validity-text
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec base bytestring Cabal-syntax containers directory
    filepath ghc-lib-parser ghc-lib-parser-ex opt-env-conf text
    validity validity-containers validity-text
  ];
  executableHaskellDepends = [ base ];
  license = "unknown";
  mainProgram = "hopinion";
}
