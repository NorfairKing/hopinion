{ mkDerivation, aeson, autodocodec, autodocodec-schema, base
, bytestring, Cabal-syntax, containers, diagnose, filepath
, ghc-lib-parser, ghc-lib-parser-ex, lib, opt-env-conf, path
, path-io, prettyprinter, prettyprinter-ansi-terminal
, safe-coloured-text, safe-coloured-text-terminfo, text, unliftio
, validity, validity-aeson, validity-containers, validity-path
, validity-text, yaml
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec autodocodec-schema base bytestring Cabal-syntax
    containers diagnose filepath ghc-lib-parser ghc-lib-parser-ex
    opt-env-conf path path-io prettyprinter prettyprinter-ansi-terminal
    safe-coloured-text safe-coloured-text-terminfo text unliftio
    validity validity-aeson validity-containers validity-path
    validity-text yaml
  ];
  executableHaskellDepends = [ base ];
  license = "unknown";
  mainProgram = "hopinion";
}
