{ mkDerivation, aeson, autodocodec, base, bytestring, Cabal-syntax
, containers, diagnose, filepath, ghc-lib-parser, ghc-lib-parser-ex
, lib, opt-env-conf, path, path-io, prettyprinter
, prettyprinter-ansi-terminal, safe-coloured-text
, safe-coloured-text-terminfo, text, unliftio, unordered-containers
, validity, validity-containers, validity-path, validity-text
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec base bytestring Cabal-syntax containers diagnose
    filepath ghc-lib-parser ghc-lib-parser-ex opt-env-conf path path-io
    prettyprinter prettyprinter-ansi-terminal safe-coloured-text
    safe-coloured-text-terminfo text unliftio unordered-containers
    validity validity-containers validity-path validity-text
  ];
  executableHaskellDepends = [ base ];
  license = "unknown";
  mainProgram = "hopinion";
}
