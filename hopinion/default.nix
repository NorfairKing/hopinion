{ mkDerivation, aeson, autodocodec, autodocodec-schema, base
, bytestring, Cabal, Cabal-syntax, conduit, containers, diagnose
, esqueleto, file-embed, ghc-lib-parser, ghc-lib-parser-ex
, hopinion-hie, http-api-data, lib, monad-logger, mtl, opt-env-conf
, path, path-io, path-pieces, persistent, persistent-sqlite
, prettyprinter, prettyprinter-ansi-terminal, resourcet
, safe-coloured-text, safe-coloured-text-terminfo, template-haskell
, text, unix, unliftio, unordered-containers, validity
, validity-containers, validity-path, validity-text, yaml
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson autodocodec autodocodec-schema base bytestring Cabal
    Cabal-syntax conduit containers diagnose esqueleto file-embed
    ghc-lib-parser ghc-lib-parser-ex hopinion-hie http-api-data
    monad-logger mtl opt-env-conf path path-io path-pieces persistent
    persistent-sqlite prettyprinter prettyprinter-ansi-terminal
    resourcet safe-coloured-text safe-coloured-text-terminfo
    template-haskell text unix unliftio unordered-containers validity
    validity-containers validity-path validity-text yaml
  ];
  license = lib.licenses.mit;
}
